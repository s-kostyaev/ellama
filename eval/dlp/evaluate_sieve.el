;;; evaluate_sieve.el --- Live decision-model DLP sieve evaluator -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3, or (at your option)
;; any later version.

;;; Commentary:
;; Run Ellama's Stage 1 (deterministic) + Stage 2 (System One `llm-decide'
;; sieve) on synthetic JSONL cases and record per-case verdicts and timings.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ellama-tools-dlp)

(defun ellama-eval-dlp-sieve--build-provider ()
  "Build System One `llm-decide' provider from environment, or nil for Stage 1."
  (let ((model (getenv "ELLAMA_SIEVE_MODEL"))
        (endpoint (or (getenv "ELLAMA_SIEVE_ENDPOINT")
                      "http://127.0.0.1:11434/v1/systemone")))
    (when (and model (not (string-empty-p model)))
      (require 'llm-typesafe)
      (make-llm-typesafe-compatible :model model :url endpoint))))

(defun ellama-eval-dlp-sieve--build-redactor-provider ()
  "Build optional local Ollama chat provider for Stage-3 sieve redaction."
  (let ((model (getenv "ELLAMA_SIEVE_REDACTOR_MODEL"))
        (host (or (getenv "ELLAMA_SIEVE_OLLAMA_HOST") "127.0.0.1"))
        (port (string-to-number (or (getenv "ELLAMA_SIEVE_OLLAMA_PORT") "11434")))
        (think (or (getenv "ELLAMA_SIEVE_REDACTOR_THINK") "off")))
    (when (and model (not (string-empty-p model)))
      (require 'llm-ollama)
      (let ((think-value (pcase (downcase think)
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
           '((name . ellama-eval-sieve-ollama-think)))))
      (make-llm-ollama
       :host host
       :port port
       :chat-model model
       :default-chat-temperature 0.0))))

(defun ellama-eval-dlp-sieve--json-safe (value)
  "Convert Lisp VALUE into a JSON-encodable structure."
  (cond
   ((null value) nil)
   ((eq value t) t)
   ((stringp value) value)
   ((numberp value) value)
   ((symbolp value) (symbol-name value))
   ((vectorp value)
    (vconcat (mapcar #'ellama-eval-dlp-sieve--json-safe value)))
   ((and (listp value) (keywordp (car value)))
    (let ((ht (make-hash-table :test 'equal))
          (tail value))
      (while (and (consp tail) (consp (cdr tail)))
        (let ((k (car tail))
              (v (cadr tail)))
          (puthash (if (keywordp k)
                       (substring (symbol-name k) 1)
                     (format "%s" k))
                   (ellama-eval-dlp-sieve--json-safe v)
                   ht))
        (setq tail (cddr tail)))
      ht))
   ((listp value)
    (vconcat (mapcar #'ellama-eval-dlp-sieve--json-safe value)))
   (t (format "%s" value))))

(defun ellama-eval-dlp-sieve--run-case (case provider redactor-provider threshold max-passes)
  "Evaluate a single sieve CASE with PROVIDER, REDACTOR-PROVIDER, THRESHOLD, and MAX-PASSES."
  (let* ((id (gethash "id" case))
         (direction (intern (or (gethash "direction" case) "output")))
         (tool-name (or (gethash "tool" case)
                        (if (eq direction 'prompt) "prompt-context" "read_file")))
         (raw-arg (gethash "arg" case))
         (arg-name (and (stringp raw-arg) raw-arg))
         (text (or (gethash "text" case) ""))
         (ellama-tools-dlp-enabled t)
         (ellama-tools-dlp-mode 'enforce)
         (ellama-tools-dlp-scan-env-exact-secrets nil)
         (ellama-tools-dlp-scan-file-secrets t)
         (ellama-tools-dlp-scan-pii t)
         (ellama-tools-dlp-scan-prompts t)
         (ellama-tools-dlp-input-default-action 'block)
         (ellama-tools-dlp-output-default-action 'redact)
         (ellama-tools-dlp-prompt-default-action 'redact)
         (ellama-tools-dlp-input-fail-open nil)
         (ellama-tools-dlp-output-fail-open nil)
         (ellama-tools-dlp-prompt-fail-open nil)
         (ellama-tools-dlp-log-targets '(memory))
         (ellama-tools-dlp-regex-rules nil)
         (ellama-tools-dlp-policy-overrides nil)
         (ellama-tools-dlp-llm-check-enabled nil)
         (ellama-tools-dlp-decision-provider provider)
         (ellama-tools-dlp-decision-redactor-provider redactor-provider)
         (ellama-tools-dlp-decision-redactor-max-passes max-passes)
         (ellama-tools-dlp-decision-threshold threshold)
         (ellama-tools-dlp-decision-directions '(input output prompt)))
    (ellama-tools-dlp-reset-runtime-state)
    (let ((t0 (float-time)))
      (condition-case err
          (let* ((context (ellama-tools-dlp--make-scan-context
                           :direction direction
                           :tool-name tool-name
                           :arg-name arg-name
                           :payload-length (string-bytes text)
                           :truncated nil))
                 (scan (ellama-tools-dlp--scan-text text context))
                 (elapsed-ms (* 1000.0 (- (float-time) t0)))
                 (verdict (plist-get scan :verdict))
                 (action (plist-get verdict :action))
                 (incidents (ellama-tools-dlp-recent-incidents))
                 (scan-inc (cl-find-if (lambda (i) (eq (plist-get i :type) 'scan-decision))
                                       incidents))
                 (out (make-hash-table :test 'equal)))
            (puthash "id" id out)
            (puthash "action" (symbol-name action) out)
            (puthash "policy_source" (format "%s" (plist-get verdict :policy-source)) out)
            (puthash "output_text"
                     (pcase action
                       ('allow text)
                       ('redact (or (plist-get verdict :redacted-text) ""))
                       (_ (or (plist-get verdict :message) "")))
                     out)
            (puthash "latency_ms" (/ (round (* elapsed-ms 10.0)) 10.0) out)
            (puthash "decision_status"
                     (let ((v (plist-get scan-inc :decision-status)))
                       (cond ((stringp v) v)
                             ((and v (symbolp v)) (symbol-name v))
                             (t :null)))
                     out)
            (puthash "decision_probability"
                     (or (plist-get scan-inc :decision-probability) :null)
                     out)
            (puthash "decision_error"
                     (let ((v (plist-get scan-inc :decision-error-type)))
                       (cond ((stringp v) v)
                             ((and v (symbolp v)) (symbol-name v))
                             (t :null)))
                     out)
            (puthash "sieve_redaction_status"
                     (or (plist-get scan-inc :sieve-redaction-status) :null)
                     out)
            (puthash "sieve_redaction_passes"
                     (or (plist-get scan-inc :sieve-redaction-passes) 0)
                     out)
            (puthash "rule_ids"
                     (vconcat (or (plist-get scan-inc :rule-ids) nil))
                     out)
            (puthash "audit_log" (ellama-eval-dlp-sieve--json-safe incidents) out)
            out)
        (error
         (let ((out (make-hash-table :test 'equal)))
           (puthash "id" id out)
           (puthash "error" (error-message-string err) out)
           (puthash "latency_ms" (/ (round (* (* 1000.0 (- (float-time) t0)) 10.0)) 10.0) out)
           out))))))

(defun ellama-eval-dlp-sieve-main ()
  "Run sieve evaluation on `ELLAMA_EVAL_FIXTURES'."
  (let* ((path (getenv "ELLAMA_EVAL_FIXTURES"))
         (out-path (getenv "ELLAMA_EVAL_OUTPUT"))
         (thresh-str (or (getenv "ELLAMA_SIEVE_THRESHOLD") "0.5"))
         (threshold (string-to-number thresh-str))
         (max-passes (string-to-number (or (getenv "ELLAMA_SIEVE_MAX_PASSES") "1")))
         (provider (ellama-eval-dlp-sieve--build-provider))
         (redactor-provider (and provider
                                 (ellama-eval-dlp-sieve--build-redactor-provider)))
         (coding-system-for-read 'utf-8)
         (coding-system-for-write 'utf-8-unix)
         (lines nil))
    (unless (and path (file-exists-p path))
      (error "ELLAMA_EVAL_FIXTURES must point to an existing JSONL file"))
    (with-temp-buffer
      (insert-file-contents path)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (string-trim
                     (buffer-substring-no-properties
                      (line-beginning-position)
                      (line-end-position)))))
          (unless (string-empty-p line)
            (let* ((case (json-parse-string line :object-type 'hash-table))
                   (result (ellama-eval-dlp-sieve--run-case
                            case provider redactor-provider threshold max-passes)))
              (push (json-serialize result) lines))))
        (forward-line 1)))
    (let ((payload (concat (mapconcat #'identity (nreverse lines) "\n") "\n")))
      (if (and out-path (not (string-empty-p out-path)))
          (with-temp-file out-path
            (insert payload))
        (princ payload)))))

(ellama-eval-dlp-sieve-main)

(provide 'evaluate_sieve)
;;; evaluate_sieve.el ends here
