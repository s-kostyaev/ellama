;;; evaluate_live.el --- Live local-model DLP evaluator -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3, or (at your option)
;; any later version.

;;; Commentary:
;; Run Ellama's real `ellama-tools-dlp--scan-text' with a live local LLM
;; classifier (Ollama or OpenAI-compatible/oMLX) on synthetic JSONL cases.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)
(require 'ellama-tools-dlp)

(defun ellama-eval-dlp-live--build-provider ()
  "Build live LLM provider from environment variables."
  (let* ((backend (or (getenv "ELLAMA_LIVE_BACKEND") "ollama"))
         (model (or (getenv "ELLAMA_LIVE_MODEL") "granite4.2:8b-q4_K_M"))
         (host (or (getenv "ELLAMA_LIVE_HOST") "http://127.0.0.1:11434"))
         (think (or (getenv "ELLAMA_LIVE_THINK") "off"))
         (api-key (getenv "ELLAMA_LIVE_API_KEY")))
    (pcase backend
      ("ollama"
       (require 'llm-ollama)
       (let* ((url (url-generic-parse-url host))
              (h (or (url-host url) "127.0.0.1"))
              (p (or (url-port url) 11434))
              (scheme (or (url-type url) "http"))
              (think-val (pcase think
                           ("off" :false)
                           ("low" "low")
                           ("on" t)
                           (_ :unset))))
         (unless (eq think-val :unset)
           (advice-add
            'llm-provider-chat-request :filter-return
            (lambda (req)
              (if (listp req)
                  (plist-put (copy-sequence req) :think think-val)
                req))
            '((name . ellama-eval-dlp-live-think))))
         (make-llm-ollama
          :scheme scheme
          :host h
          :port p
          :chat-model model
          :default-chat-temperature 0.0)))
      ("openai-compatible"
       (require 'llm-openai)
       (make-llm-openai-compatible
        :url (if (string-suffix-p "/" host) host (concat host "/"))
        :chat-model model
        :key (or api-key "")
        :default-chat-temperature 0.0))
      (_
       (error "Unsupported ELLAMA_LIVE_BACKEND: %s" backend)))))

(defun ellama-eval-dlp-live--json-safe (value)
  "Convert Lisp VALUE into a JSON-encodable structure."
  (cond
   ((null value) nil)
   ((eq value t) t)
   ((stringp value) value)
   ((numberp value) value)
   ((symbolp value) (symbol-name value))
   ((vectorp value)
    (vconcat (mapcar #'ellama-eval-dlp-live--json-safe value)))
   ((and (listp value) (keywordp (car value)))
    (let ((ht (make-hash-table :test 'equal))
          (tail value))
      (while (and (consp tail) (consp (cdr tail)))
        (let ((k (car tail))
              (v (cadr tail)))
          (puthash (if (keywordp k)
                       (substring (symbol-name k) 1)
                     (format "%s" k))
                   (ellama-eval-dlp-live--json-safe v)
                   ht))
        (setq tail (cddr tail)))
      ht))
   ((listp value)
    (vconcat (mapcar #'ellama-eval-dlp-live--json-safe value)))
   (t (format "%s" value))))

(defun ellama-eval-dlp-live--run-case (case provider template-override)
  "Evaluate a single live CASE with PROVIDER and optional TEMPLATE-OVERRIDE."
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
         (ellama-tools-dlp-llm-check-enabled t)
         (ellama-tools-dlp-llm-provider provider)
         (ellama-tools-dlp-llm-directions '(input output prompt))
         (ellama-tools-dlp-llm-run-policy 'clean-only)
         (ellama-tools-dlp-llm-template
          (or template-override ellama-tools-dlp-llm-template)))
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
                 (llm-run (cl-find-if (lambda (i) (eq (plist-get i :type) 'llm-check-run))
                                      incidents))
                 (llm-err (cl-find-if (lambda (i) (eq (plist-get i :type) 'llm-check-error))
                                      incidents))
                 (out (make-hash-table :test 'equal)))
            (puthash "id" id out)
            (puthash "action" (symbol-name action) out)
            (puthash "latency_ms" (/ (round (* elapsed-ms 10.0)) 10.0) out)
            (puthash "llm_ran" (if (plist-get scan-inc :llm-ran) t :false) out)
            (puthash "llm_unsafe" (if (plist-get scan-inc :llm-unsafe) t :false) out)
            (puthash "llm_category" (or (plist-get scan-inc :llm-category) :null) out)
            (puthash "llm_risk" (or (and llm-run (plist-get llm-run :risk)) :null) out)
            (puthash "llm_error"
                     (or (and llm-err
                              (format "%s" (plist-get llm-err :error-type)))
                         :null)
                     out)
            (puthash "deterministic_findings"
                     (vconcat (mapcar (lambda (f) (format "%s" (plist-get f :rule-id)))
                                      (plist-get scan :findings)))
                     out)
            (puthash "audit_log" (ellama-eval-dlp-live--json-safe incidents) out)
            out)
        (error
         (let ((out (make-hash-table :test 'equal)))
           (puthash "id" id out)
           (puthash "error" (error-message-string err) out)
           (puthash "latency_ms" (/ (round (* (* 1000.0 (- (float-time) t0)) 10.0)) 10.0) out)
           out))))))

(defun ellama-eval-dlp-live-main ()
  "Run live model DLP eval on `ELLAMA_EVAL_FIXTURES'."
  (let* ((path (getenv "ELLAMA_EVAL_FIXTURES"))
         (out-path (getenv "ELLAMA_EVAL_OUTPUT"))
         (tmpl-file (getenv "ELLAMA_LIVE_TEMPLATE_FILE"))
         (template-override
          (when (and tmpl-file (not (string-empty-p tmpl-file))
                     (file-exists-p tmpl-file))
            (with-temp-buffer
              (insert-file-contents tmpl-file)
              (buffer-string))))
         (provider (ellama-eval-dlp-live--build-provider))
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
                   (result (ellama-eval-dlp-live--run-case
                            case provider template-override)))
              (push (json-serialize result) lines))))
        (forward-line 1)))
    (let ((payload (concat (mapconcat #'identity (nreverse lines) "\n") "\n")))
      (if (and out-path (not (string-empty-p out-path)))
          (with-temp-file out-path
            (insert payload))
        (princ payload)))))

(ellama-eval-dlp-live-main)

(provide 'evaluate_live)
;;; evaluate_live.el ends here
