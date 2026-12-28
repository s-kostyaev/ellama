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
;;     --mode action --profile privacy \
;;     --trusted-destinations /path/to/trusted_destinations.json \
;;     --input action.json --output decision.json
;;
;; Optional local LLM 4-stage decision sieve (active only when
;; `DRAWERRR_NO_NETWORK' is not "1" and `--decision-model' /
;; `ELLAMA_DLP_DECISION_MODEL' is set; strictly loopback-only):
;;   DRAWERRR_NO_NETWORK=0 ELLAMA_DLP_DECISION_MODEL=pplx-decider-flash:latest \
;;     ELLAMA_DLP_REDACTOR_MODEL=granite4.2:3b-q4_K_M \
;;     emacs --batch -Q -L . -l eval/dlp/cli.el -- --mode text ...

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'url-parse)

(defun ellama-dlp-cli--nonempty (val)
  "Return trimmed VAL when it is a non-empty string, else nil."
  (when (stringp val)
    (let ((trimmed (string-trim val)))
      (unless (string-empty-p trimmed)
        trimmed))))

(defun ellama-dlp-cli--network-blocked-p ()
  "Return non-nil when `DRAWERRR_NO_NETWORK' forbids local loopback calls."
  (equal (ellama-dlp-cli--nonempty (getenv "DRAWERRR_NO_NETWORK")) "1"))

(defun ellama-dlp-cli--sieve-requested-p (args)
  "Return non-nil when local LLM sieve is configured in ARGS or environment."
  (and (not (ellama-dlp-cli--network-blocked-p))
       (or (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_DECISION_MODEL"))
           (member "--decision-model" args))))

(defconst ellama-dlp-cli--repo-root
  (expand-file-name
   "../.."
   (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "Repository root directory containing `ellama-tools-dlp.el'.")

(when (ellama-dlp-cli--sieve-requested-p command-line-args-left)
  (when-let* ((extra (ellama-dlp-cli--nonempty (getenv "ELLAMA_EMACS_LOAD_PATH"))))
    (dolist (dir (split-string extra path-separator t))
      (add-to-list 'load-path dir)))
  (unless (locate-library "llm")
    (package-initialize))
  ;; Keep the repository checkout ahead of any installed ELPA copy of ellama.
  (setq load-prefer-newer t
        load-path (cons ellama-dlp-cli--repo-root
                        (delete ellama-dlp-cli--repo-root load-path))))

;; Allow running the deterministic Stage-1 DLP engine in minimal Emacs
;; installations where the optional `llm' package is not installed.
(unless (locate-library "llm")
  (provide 'llm)
  (cl-defstruct llm-question-bool name instructions true-description false-description)
  (cl-defstruct llm-decision-bool confidence))

(require 'ellama-tools-dlp)

(defconst ellama-dlp-cli--loopback-hosts
  '("127.0.0.1" "localhost" "::1" "[::1]")
  "Loopback hostnames permitted for local LLM sieve providers.")

(defun ellama-dlp-cli--validate-loopback-host (host)
  "Return normalized loopback HOST or signal an error."
  (let ((norm (downcase (string-trim (or host "")))))
    (unless (member norm ellama-dlp-cli--loopback-hosts)
      (error "Local DLP sieve requires a loopback host, got: %s" host))
    norm))

(defun ellama-dlp-cli--validate-loopback-url (url)
  "Return URL when it targets an http loopback endpoint, else signal an error."
  (let* ((parsed (url-generic-parse-url url))
         (scheme (downcase (or (url-type parsed) "")))
         (host (downcase (or (url-host parsed) ""))))
    (unless (and (equal scheme "http")
                 (member host ellama-dlp-cli--loopback-hosts))
      (error "Local DLP sieve requires an http loopback URL, got: %s" url))
    url))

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

(defun ellama-dlp-cli--make-local-chat-provider (backend model host port endpoint api-key think)
  "Build a strictly local chat provider for BACKEND and MODEL.
HOST, PORT, ENDPOINT, API-KEY, and THINK configure the local endpoint."
  (pcase (downcase (or backend "ollama"))
    ("ollama"
     (require 'llm-ollama)
     (let ((safe-host (ellama-dlp-cli--validate-loopback-host (or host "127.0.0.1")))
           (safe-port (or port 11434))
           (think-value (pcase (downcase (or think "off"))
                          ("off" :false)
                          ("on" t)
                          ((or "low" "medium" "high") (downcase think))
                          (_ nil))))
       (when think-value
         (advice-add
          'llm-provider-chat-request :filter-return
          (lambda (req)
            (if (and (listp req) (plist-member req :model))
                (plist-put (copy-sequence req) :think think-value)
              req))
          '((name . ellama-dlp-cli-ollama-think))))
       (make-llm-ollama
        :host safe-host
        :port safe-port
        :chat-model model
        :default-chat-temperature 0.0)))
    ("openai"
     (require 'llm-openai)
     (let ((url (ellama-dlp-cli--validate-loopback-url
                 (or endpoint "http://127.0.0.1:8000/v1"))))
       (make-llm-openai-compatible
        :url url
        :key (or api-key "local")
        :chat-model model)))
    (_ (error "Unknown local chat backend: %s (expected ollama or openai)" backend))))

(defun ellama-dlp-cli--build-sieve-providers (opts)
  "Build cons of `(DECISION-PROVIDER . REDACTOR-PROVIDER)' from OPTS.
Returns `(nil . nil)' when network is blocked or no decision model is set."
  (let ((dec-model (plist-get opts :decision-model))
        (red-model (plist-get opts :redactor-model)))
    (if (or (ellama-dlp-cli--network-blocked-p) (null dec-model))
        (cons nil nil)
      (let* ((dec-backend (downcase (or (plist-get opts :decision-backend) "systemone")))
             (red-backend (downcase (or (plist-get opts :redactor-backend) "ollama")))
             (ollama-host (or (plist-get opts :ollama-host) "127.0.0.1"))
             (ollama-port (or (plist-get opts :ollama-port) 11434))
             (dec-endpoint (plist-get opts :decision-endpoint))
             (red-endpoint (plist-get opts :redactor-endpoint))
             (api-key (plist-get opts :api-key))
             (think (or (plist-get opts :redactor-think) "off"))
             (dec-provider
              (pcase dec-backend
                ("systemone"
                 (require 'llm-typesafe)
                 (let ((url (ellama-dlp-cli--validate-loopback-url
                             (or dec-endpoint
                                 (format "http://%s:%d/v1/systemone"
                                         (ellama-dlp-cli--validate-loopback-host ollama-host)
                                         ollama-port)))))
                   (make-llm-typesafe-compatible :model dec-model :url url)))
                ("structured-ollama"
                 (require 'ellama-tools-structured-decision)
                 (ellama-tools-structured-decision-provider-for
                  (ellama-dlp-cli--make-local-chat-provider
                   "ollama" dec-model ollama-host ollama-port nil nil think)))
                ("structured-openai"
                 (require 'ellama-tools-structured-decision)
                 (ellama-tools-structured-decision-provider-for
                  (ellama-dlp-cli--make-local-chat-provider
                   "openai" dec-model nil nil dec-endpoint api-key think)))
                (_ (error "Unknown decision backend: %s" dec-backend))))
             (red-provider
              (when red-model
                (ellama-dlp-cli--make-local-chat-provider
                 red-backend red-model ollama-host ollama-port
                 (or red-endpoint dec-endpoint) api-key think))))
        (cons dec-provider red-provider)))))

(defun ellama-dlp-cli--load-trusted-destinations (path)
  "Load trusted destination entries from JSON file PATH, or nil when PATH is nil."
  (when path
    (let* ((raw (ellama-dlp-cli--read-input path))
           (parsed (json-parse-string raw :object-type 'hash-table :array-type 'list)))
      (cond
       ((hash-table-p parsed)
        (or (gethash "trusted_destinations" parsed) '()))
       ((listp parsed) parsed)
       (t (error "Invalid trusted_destinations JSON in %s" path))))))

(defun ellama-dlp-cli--destination-trusted-p (destination entries)
  "Return non-nil when DESTINATION matches any entry in ENTRIES.
Follows the exact case-sensitive literal matching rules from Drawerrr's
`docs/trusted-destinations.md'."
  (let ((case-fold-search nil))
    (cl-some
     (lambda (entry)
       (let ((listed (gethash "destination" entry))
             (match-mode (or (gethash "match" entry) "exact")))
         (when (stringp listed)
           (pcase match-mode
             ("exact" (string= destination listed))
             ("prefix"
              (or (string= destination listed)
                  (and (string-prefix-p listed destination)
                       (or (string-suffix-p "/" listed)
                           (memq (aref destination (length listed)) '(?/ ?? ?#))))))
             (_ nil)))))
     entries)))

(defun ellama-dlp-cli--configure (opts)
  "Configure `ellama-tools-dlp' from parsed CLI OPTS."
  (let ((profile (plist-get opts :profile))
        (providers (ellama-dlp-cli--build-sieve-providers opts))
        (threshold (plist-get opts :decision-threshold))
        (verify-threshold (plist-get opts :verify-threshold))
        (max-passes (plist-get opts :max-passes)))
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
          ellama-tools-dlp-decision-provider (car providers)
          ellama-tools-dlp-decision-redactor-provider (cdr providers))
    (when (numberp threshold)
      (setq ellama-tools-dlp-decision-threshold threshold))
    (when (numberp verify-threshold)
      (setq ellama-tools-dlp-decision-verify-threshold verify-threshold))
    (when (integerp max-passes)
      (setq ellama-tools-dlp-decision-redactor-max-passes max-passes))
    (ellama-tools-dlp-reset-runtime-state)))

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

(defun ellama-dlp-cli--check-action (json-str &optional trusted-entries)
  "Evaluate JSON action object in JSON-STR and return JSON decision string.
When TRUSTED-ENTRIES is non-nil (from `--trusted-destinations'), the explicit
allowlist governs `destination' (blocking untrusted destinations and permitting
trusted ones without running heuristic input-DLP checks on the destination).
When TRUSTED-ENTRIES is nil, runs Ellama input DLP on `destination' (blocking
sensitive credential paths).  In both cases, runs output DLP on `payload'."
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
    (cond
     (trusted-entries
      (unless (ellama-dlp-cli--destination-trusted-p dest trusted-entries)
        (setq dest-blocked t)))
     ((not (string-empty-p dest))
      (let* ((in-ctx (ellama-tools-dlp--make-scan-context
                      :direction 'input
                      :tool-name tool
                      :arg-name "path"
                      :payload-length (string-bytes dest)
                      :truncated nil))
             (in-scan (ellama-tools-dlp--scan-text dest in-ctx))
             (in-action (plist-get (plist-get in-scan :verdict) :action)))
        (when (eq in-action 'block)
          (setq dest-blocked t)))))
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

(defun ellama-dlp-cli--parse-number (val)
  "Parse VAL into a number when it is a non-empty string, else nil."
  (when-let* ((s (ellama-dlp-cli--nonempty val)))
    (string-to-number s)))

(defun ellama-dlp-cli--parse-args (args)
  "Parse CLI ARGS and environment defaults into an option plist."
  (let ((mode "text")
        (profile (or (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_PROFILE")) "privacy"))
        (in-path nil)
        (out-path nil)
        (trusted-path (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_TRUSTED_DESTINATIONS")))
        (dec-model (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_DECISION_MODEL")))
        (dec-backend (or (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_DECISION_BACKEND"))
                         "systemone"))
        (dec-endpoint (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_DECISION_ENDPOINT")))
        (red-model (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_REDACTOR_MODEL")))
        (red-backend (or (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_REDACTOR_BACKEND"))
                         "ollama"))
        (red-endpoint (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_REDACTOR_ENDPOINT")))
        (red-think (or (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_REDACTOR_THINK")) "off"))
        (ollama-host (or (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_OLLAMA_HOST")) "127.0.0.1"))
        (ollama-port (or (ellama-dlp-cli--parse-number (getenv "ELLAMA_DLP_OLLAMA_PORT")) 11434))
        (api-key (ellama-dlp-cli--nonempty (getenv "ELLAMA_DLP_OPENAI_API_KEY")))
        (threshold (ellama-dlp-cli--parse-number (getenv "ELLAMA_DLP_DECISION_THRESHOLD")))
        (verify-threshold (ellama-dlp-cli--parse-number (getenv "ELLAMA_DLP_DECISION_VERIFY_THRESHOLD")))
        (max-passes (ellama-dlp-cli--parse-number (getenv "ELLAMA_DLP_REDACTOR_MAX_PASSES")))
        (rest args))
    (while rest
      (let ((arg (pop rest)))
        (pcase arg
          ("--" nil)
          ("--mode" (setq mode (or (pop rest) (error "Missing value for --mode"))))
          ("--profile" (setq profile (or (pop rest) (error "Missing value for --profile"))))
          ("--input" (setq in-path (or (pop rest) (error "Missing value for --input"))))
          ("--output" (setq out-path (or (pop rest) (error "Missing value for --output"))))
          ("--trusted-destinations"
           (setq trusted-path (or (pop rest) (error "Missing value for --trusted-destinations"))))
          ("--decision-model"
           (setq dec-model (or (pop rest) (error "Missing value for --decision-model"))))
          ("--decision-backend"
           (setq dec-backend (or (pop rest) (error "Missing value for --decision-backend"))))
          ("--decision-endpoint"
           (setq dec-endpoint (or (pop rest) (error "Missing value for --decision-endpoint"))))
          ("--redactor-model"
           (setq red-model (or (pop rest) (error "Missing value for --redactor-model"))))
          ("--redactor-backend"
           (setq red-backend (or (pop rest) (error "Missing value for --redactor-backend"))))
          ("--redactor-endpoint"
           (setq red-endpoint (or (pop rest) (error "Missing value for --redactor-endpoint"))))
          ("--decision-threshold"
           (setq threshold (string-to-number (or (pop rest) (error "Missing value for --decision-threshold")))))
          ("--verify-threshold"
           (setq verify-threshold (string-to-number (or (pop rest) (error "Missing value for --verify-threshold")))))
          ("--max-passes"
           (setq max-passes (string-to-number (or (pop rest) (error "Missing value for --max-passes")))))
          (_ (error "Unknown argument: %s" arg)))))
    (list :mode mode
          :profile profile
          :input in-path
          :output out-path
          :trusted-destinations trusted-path
          :decision-model dec-model
          :decision-backend dec-backend
          :decision-endpoint dec-endpoint
          :redactor-model red-model
          :redactor-backend red-backend
          :redactor-endpoint red-endpoint
          :redactor-think red-think
          :ollama-host ollama-host
          :ollama-port ollama-port
          :api-key api-key
          :decision-threshold threshold
          :verify-threshold verify-threshold
          :max-passes max-passes)))

(defun ellama-dlp-cli-main ()
  "Entry point for batch invocation."
  (let* ((opts (ellama-dlp-cli--parse-args command-line-args-left))
         (mode (plist-get opts :mode))
         (in-path (plist-get opts :input))
         (out-path (plist-get opts :output))
         (trusted-entries
          (ellama-dlp-cli--load-trusted-destinations
           (plist-get opts :trusted-destinations))))
    (setq command-line-args-left nil)
    (ellama-dlp-cli--configure opts)
    (let ((content (ellama-dlp-cli--read-input in-path)))
      (pcase mode
        ("text"
         (ellama-dlp-cli--write-output
          out-path (ellama-dlp-cli--redact-text content)))
        ("action"
         (ellama-dlp-cli--write-output
          out-path (ellama-dlp-cli--check-action content trusted-entries)))
        (_ (error "Unknown --mode %s (expected text or action)" mode))))))

(ellama-dlp-cli-main)

(provide 'cli)
;;; cli.el ends here
