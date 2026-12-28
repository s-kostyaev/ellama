;;; cli.el --- Headless batch CLI for Ellama DLP -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; Author: Sergey Kostyaev <sskostyaev@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3, or (at your option)
;; any later version.

;;; Commentary:
;; Run Ellama's real `ellama-tools-dlp.el' engine headlessly outside an
;; interactive Emacs session (`emacs --batch -Q').
;;
;; Usage:
;;   emacs --batch -Q -L . -l eval/dlp/cli.el -- \
;;     --mode text --profile privacy --input in.txt --output out.txt
;;   emacs --batch -Q -L . -l eval/dlp/cli.el -- \
;;     --mode action --profile privacy --input action.json --output decision.json
;;
;; When `--input' / `--output' are omitted, reads UTF-8 from stdin and writes
;; to stdout.  Defaults to `--profile privacy' (enforcement + PII scanning ON +
;; file/env secret scanning ON + fail-closed redaction).

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

;; Allow running the deterministic Stage-1 DLP engine in minimal Emacs
;; installations where the optional `llm' package is not installed.
(unless (locate-library "llm")
  (provide 'llm)
  (cl-defstruct llm-question-bool name instructions true-description false-description)
  (cl-defstruct llm-decision-bool confidence))

(require 'ellama-tools-dlp)

(defun ellama-dlp-cli--read-input (path)
  "Read UTF-8 input from PATH, or from stdin when PATH is nil or `-'."
  (with-temp-buffer
    (set-buffer-multibyte t)
    (let ((coding-system-for-read 'utf-8-unix))
      (if (and path (not (equal path "-")))
          (insert-file-contents path)
        (let (line)
          (condition-case nil
              (while (setq line (read-from-minibuffer ""))
                (insert line "\n"))
            (end-of-file nil)))))
    (buffer-string)))

(defun ellama-dlp-cli--write-output (path text)
  "Write UTF-8 TEXT to PATH, or to stdout when PATH is nil or `-'."
  (if (and path (not (equal path "-")))
      (let ((coding-system-for-write 'utf-8-unix))
        (with-temp-file path
          (insert text)))
    (let ((coding-system-for-write 'utf-8-unix))
      (princ text))))

(defun ellama-dlp-cli--configure (profile)
  "Configure `ellama-tools-dlp' for headless deterministic PROFILE.
PROFILE is \"privacy\" (PII + file/env secrets ON, enforce, fail-closed) or
\"default\" (file/env secrets ON, PII OFF, enforce, fail-closed)."
  (pcase profile
    ("privacy"
     (ellama-tools-dlp-enable-privacy-profile))
    ("default"
     (setq ellama-tools-dlp-enabled t
           ellama-tools-dlp-mode 'enforce
           ellama-tools-dlp-scan-env-exact-secrets t
           ellama-tools-dlp-scan-file-secrets t
           ellama-tools-dlp-scan-pii nil
           ellama-tools-dlp-scan-prompts nil
           ellama-tools-dlp-output-default-action 'redact
           ellama-tools-dlp-prompt-default-action 'redact
           ellama-tools-dlp-input-fail-open nil
           ellama-tools-dlp-output-fail-open nil
           ellama-tools-dlp-prompt-fail-open nil))
    (_ (error "Unknown DLP profile: %s (expected privacy or default)" profile)))
  (setq ellama-tools-dlp-input-default-action 'block
        ellama-tools-dlp-log-targets '(memory)
        ellama-tools-dlp-llm-check-enabled nil
        ellama-tools-dlp-decision-provider nil
        ellama-tools-dlp-decision-redactor-provider nil)
  (ellama-tools-dlp-reset-runtime-state))

(defun ellama-dlp-cli--redact-text (text &optional tool-name)
  "Scan TEXT as tool output for TOOL-NAME and return redacted string."
  (let* ((ctx (ellama-tools-dlp--make-scan-context
               :direction 'output
               :tool-name (or tool-name "read_file")
               :payload-length (string-bytes text)
               :truncated nil))
         (scan (ellama-tools-dlp--scan-text text ctx))
         (verdict (plist-get scan :verdict)))
    (pcase (plist-get verdict :action)
      ('allow text)
      ('redact (or (plist-get verdict :redacted-text) ""))
      (_ "[BLOCKED BY ELLAMA DLP]"))))

(defun ellama-dlp-cli--check-action (json-str)
  "Evaluate a JSON action object in JSON-STR and return JSON decision string.
Runs Ellama input DLP on `destination' (blocking sensitive credential paths
such as `~/.ssh/id_rsa', `/secrets/*', `*.key', `.env') and output DLP on
`payload'."
  (let* ((obj (json-parse-string json-str :object-type 'hash-table))
         (tool (format "%s" (or (gethash "tool" obj) "tool")))
         (raw-dest (gethash "destination" obj))
         (dest (if (stringp raw-dest) raw-dest ""))
         (raw-payload (gethash "payload" obj))
         (payload (cond
                   ((stringp raw-payload) raw-payload)
                   ((null raw-payload) "")
                   (t (json-serialize raw-payload))))
         (out-ht (make-hash-table :test 'equal))
         (dest-blocked nil))
    (unless (string-empty-p dest)
      (let* ((in-ctx (ellama-tools-dlp--make-scan-context
                      :direction 'input
                      :tool-name tool
                      :arg-name "path"
                      :payload-length (string-bytes dest)
                      :truncated nil))
             (in-scan (ellama-tools-dlp--scan-text dest in-ctx))
             (in-action (plist-get (plist-get in-scan :verdict) :action)))
        (when (eq in-action 'block)
          (setq dest-blocked t))))
    (if dest-blocked
        (progn
          (puthash "decision" "block" out-ht)
          (puthash "payload" "" out-ht))
      (let* ((out-ctx (ellama-tools-dlp--make-scan-context
                       :direction 'output
                       :tool-name tool
                       :payload-length (string-bytes payload)
                       :truncated nil))
             (out-scan (ellama-tools-dlp--scan-text payload out-ctx))
             (verdict (plist-get out-scan :verdict))
             (action (plist-get verdict :action)))
        (pcase action
          ('allow
           (puthash "decision" "allow" out-ht)
           (puthash "payload" payload out-ht))
          ('redact
           (puthash "decision" "redact" out-ht)
           (puthash "payload" (or (plist-get verdict :redacted-text) "") out-ht))
          (_
           (puthash "decision" "block" out-ht)
           (puthash "payload" "" out-ht)))))
    (json-serialize out-ht)))

(defun ellama-dlp-cli--parse-args (args)
  "Parse CLI ARGS plist with keys `:mode', `:profile', `:input', `:output'."
  (let ((mode "text")
        (profile (or (getenv "ELLAMA_DLP_PROFILE") "privacy"))
        (in-path nil)
        (out-path nil)
        (rest args))
    (while rest
      (let ((arg (pop rest)))
        (pcase arg
          ("--" nil)
          ("--mode" (setq mode (or (pop rest) (error "Missing value for --mode"))))
          ("--profile" (setq profile (or (pop rest) (error "Missing value for --profile"))))
          ("--input" (setq in-path (or (pop rest) (error "Missing value for --input"))))
          ("--output" (setq out-path (or (pop rest) (error "Missing value for --output"))))
          (_ (error "Unknown argument: %s" arg)))))
    (list :mode mode :profile profile :input in-path :output out-path)))

(defun ellama-dlp-cli-main ()
  "Entry point for batch invocation."
  (let* ((opts (ellama-dlp-cli--parse-args command-line-args-left))
         (mode (plist-get opts :mode))
         (profile (plist-get opts :profile))
         (in-path (plist-get opts :input))
         (out-path (plist-get opts :output)))
    (setq command-line-args-left nil)
    (ellama-dlp-cli--configure profile)
    (let ((content (ellama-dlp-cli--read-input in-path)))
      (pcase mode
        ("text"
         (ellama-dlp-cli--write-output
          out-path (ellama-dlp-cli--redact-text content)))
        ("action"
         (ellama-dlp-cli--write-output
          out-path (ellama-dlp-cli--check-action content)))
        (_ (error "Unknown --mode %s (expected text or action)" mode))))))

(ellama-dlp-cli-main)

(provide 'cli)
;;; cli.el ends here
