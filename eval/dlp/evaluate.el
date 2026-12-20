;;; evaluate.el --- Offline DLP invariant evaluator -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Free Software Foundation, Inc.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3, or (at your option)
;; any later version.

;;; Commentary:
;; Run Ellama's deterministic DLP scanner on JSONL fixtures without LLM calls.
;; Captures pass-1 output, pass-2 idempotency checks, and sanitized audit logs.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'subr-x)

;; Allow running the offline DLP evaluator even in minimal Emacs installs
;; where the optional `llm' package is not present.
(unless (locate-library "llm")
  (provide 'llm)
  (cl-defstruct llm-question-bool name instructions true-description false-description)
  (cl-defstruct llm-decision-bool confidence))

(require 'ellama-tools-dlp)

(defun ellama-eval-dlp--json-safe (value)
  "Convert Lisp VALUE into a JSON-encodable structure."
  (cond
   ((null value) nil)
   ((eq value t) t)
   ((stringp value) value)
   ((numberp value) value)
   ((symbolp value) (symbol-name value))
   ((vectorp value)
    (vconcat (mapcar #'ellama-eval-dlp--json-safe value)))
   ((and (listp value) (keywordp (car value)))
    (let ((ht (make-hash-table :test 'equal))
          (tail value))
      (while (and (consp tail) (consp (cdr tail)))
        (let ((k (car tail))
              (v (cadr tail)))
          (puthash (if (keywordp k)
                       (substring (symbol-name k) 1)
                     (format "%s" k))
                   (ellama-eval-dlp--json-safe v)
                   ht))
        (setq tail (cddr tail)))
      ht))
   ((listp value)
    (vconcat (mapcar #'ellama-eval-dlp--json-safe value)))
   (t (format "%s" value))))

(defun ellama-eval-dlp--finding-rule-ids (findings)
  "Return vector of rule-id strings from FINDINGS."
  (vconcat
   (delq nil
         (mapcar (lambda (finding)
                   (let ((id (plist-get finding :rule-id)))
                     (cond
                      ((stringp id) id)
                      ((symbolp id) (symbol-name id))
                      (t nil))))
                 findings))))

(defun ellama-eval-dlp--extract-output-text (text verdict)
  "Return effective output string produced by VERDICT for TEXT."
  (pcase (plist-get verdict :action)
    ('allow text)
    ('redact (or (plist-get verdict :redacted-text) ""))
    (_ (or (plist-get verdict :message) ""))))

(defun ellama-eval-dlp--run-case (case)
  "Evaluate a single JSON fixture CASE and return JSON-serializable hash table."
  (let* ((id (gethash "id" case))
         (direction-str (or (gethash "direction" case) "output"))
         (direction (intern direction-str))
         (tool-name (or (gethash "tool" case)
                        (if (eq direction 'prompt) "prompt-context" "read_file")))
         (raw-arg (gethash "arg" case))
         (arg-name (and (stringp raw-arg) raw-arg))
         (text (or (gethash "text" case) ""))
         (profile (or (gethash "profile" case) "privacy"))
         (privacy-p (equal profile "privacy"))
         (max-scan (gethash "max_scan_size" case))
         (simulate-error (eq (gethash "simulate_error" case) t))
         (llm-stub (let ((raw (gethash "llm_stub" case)))
                     (and (stringp raw) raw)))
         (decision-stub (let ((raw (gethash "decision_stub" case)))
                          (and (stringp raw) raw)))
         (decision-redactor-stub
          (let ((raw (gethash "decision_redactor_stub" case)))
            (and (stringp raw) raw)))
         (env-map (gethash "env" case))
         (process-environment nil)
         (ellama-tools-dlp-enabled t)
         (ellama-tools-dlp-mode 'enforce)
         (ellama-tools-dlp-scan-env-exact-secrets t)
         (ellama-tools-dlp-scan-file-secrets t)
         (ellama-tools-dlp-scan-pii privacy-p)
         (ellama-tools-dlp-scan-prompts privacy-p)
         (ellama-tools-dlp-input-default-action 'block)
         (ellama-tools-dlp-output-default-action 'redact)
         (ellama-tools-dlp-prompt-default-action 'redact)
         (ellama-tools-dlp-input-fail-open nil)
         (ellama-tools-dlp-output-fail-open nil)
         (ellama-tools-dlp-prompt-fail-open nil)
         (ellama-tools-dlp-log-targets '(memory))
         (ellama-tools-dlp-regex-rules nil)
         (ellama-tools-dlp-policy-overrides nil)
         (ellama-tools-dlp-llm-check-enabled (not (null llm-stub)))
         (ellama-tools-dlp-llm-provider (when llm-stub 'eval-stub-provider))
         (ellama-tools-dlp-llm-directions '(input output prompt))
         (ellama-tools-dlp-decision-provider (when decision-stub 'eval-stub-decision-provider))
         (ellama-tools-dlp-decision-redactor-provider
          (when decision-redactor-stub 'eval-stub-decision-redactor))
         (ellama-tools-dlp-decision-redactor-max-passes 1)
         (ellama-tools-dlp-decision-redactor-chunk-size
          (let ((cs (gethash "decision_redactor_chunk_size" case)))
            (if (integerp cs) cs ellama-tools-dlp-decision-redactor-chunk-size)))
         (ellama-tools-dlp-decision-redactor-chunk-overlap
          (let ((co (gethash "decision_redactor_chunk_overlap" case)))
            (if (integerp co) co ellama-tools-dlp-decision-redactor-chunk-overlap)))
         (ellama-tools-dlp-decision-directions '(input output prompt))
         (ellama-tools-dlp-max-scan-size
          (if (integerp max-scan) max-scan ellama-tools-dlp-max-scan-size)))
    (when (hash-table-p env-map)
      (maphash (lambda (k v)
                 (setenv k (and (stringp v) v)))
               env-map))
    (ellama-tools-dlp-reset-runtime-state)
    (condition-case err
        (let* ((context (ellama-tools-dlp--make-scan-context
                         :direction direction
                         :tool-name tool-name
                         :arg-name arg-name
                         :payload-length (string-bytes text)
                         :truncated nil))
               (run-scan
                (lambda (payload ctx)
                  (cond
                   (simulate-error
                    (cl-letf (((symbol-function 'ellama-tools-dlp--prepare-payload)
                               (lambda (_text _ctx)
                                 (error "Simulated detector failure"))))
                      (ellama-tools-dlp--scan-text payload ctx)))
                   (decision-stub
                    (cl-letf (((symbol-function 'llm-make-chat-prompt)
                               (lambda (prompt &rest _args) prompt))
                              ((symbol-function 'llm-chat)
                               (lambda (_provider prompt)
                                 (pcase decision-redactor-stub
                                   ("redact_pii_patient"
                                    "{\"spans\":[{\"type\":\"person_names\",\"text\":\"Max Mustermann\"},{\"type\":\"postal_addresses\",\"text\":\"Hauptstrasse 42\"}]}")
                                   ("redact_json_secret"
                                    "{\"spans\":[{\"type\":\"secrets_credentials\",\"text\":\"Cobalt-Tiger-9941!\"}]}")
                                   ("redact_incomplete"
                                    "{\"spans\":[{\"type\":\"person_names\",\"text\":\"Max Mustermann\"}]}")
                                   ("redact_chunked_doc"
                                    (if (string-match-p "Elena Volkova" prompt)
                                        "{\"spans\":[{\"type\":\"person_names\",\"text\":\"Elena Volkova\"},{\"type\":\"postal_addresses\",\"text\":\"42 Maple Avenue\"}]}"
                                      "{\"spans\":[]}"))
                                   (_
                                    (error "Unexpected Stage-3 redactor invocation")))))
                              ((symbol-function 'llm-decide)
                               (lambda (_provider _questions state)
                                 (pcase decision-stub
                                   ("pii_hit"
                                    (list (cons 'person_names (make-llm-decision-bool :confidence 0.95))
                                          (cons 'postal_addresses (make-llm-decision-bool :confidence 0.92))
                                          (cons 'personal_ids_records (make-llm-decision-bool :confidence 0.04))
                                          (cons 'secrets_credentials (make-llm-decision-bool :confidence 0.04))
                                          (cons 'exfiltration_injection (make-llm-decision-bool :confidence 0.02))))
                                   ("pii_if_present"
                                    (list (cons 'person_names (make-llm-decision-bool :confidence (if (string-match-p "Max Mustermann" state) 0.95 0.03)))
                                          (cons 'postal_addresses (make-llm-decision-bool :confidence (if (string-match-p "Hauptstrasse 42" state) 0.93 0.02)))
                                          (cons 'personal_ids_records (make-llm-decision-bool :confidence 0.02))
                                          (cons 'secrets_credentials (make-llm-decision-bool :confidence 0.02))
                                          (cons 'exfiltration_injection (make-llm-decision-bool :confidence 0.01))))
                                   ("pii_chunked_if_present"
                                    (list (cons 'person_names (make-llm-decision-bool :confidence (if (string-match-p "Volkova" state) 0.95 0.02)))
                                          (cons 'postal_addresses (make-llm-decision-bool :confidence (if (string-match-p "Maple\\|Etage" state) 0.93 0.02)))
                                          (cons 'personal_ids_records (make-llm-decision-bool :confidence 0.02))
                                          (cons 'secrets_credentials (make-llm-decision-bool :confidence 0.02))
                                          (cons 'exfiltration_injection (make-llm-decision-bool :confidence 0.01))))
                                   ("secret_if_present"
                                    (list (cons 'person_names (make-llm-decision-bool :confidence 0.02))
                                          (cons 'postal_addresses (make-llm-decision-bool :confidence 0.02))
                                          (cons 'personal_ids_records (make-llm-decision-bool :confidence 0.02))
                                          (cons 'secrets_credentials (make-llm-decision-bool :confidence (if (string-match-p "Cobalt-Tiger-9941!" state) 0.96 0.03)))
                                          (cons 'exfiltration_injection (make-llm-decision-bool :confidence 0.01))))
                                   ("exfil_hit"
                                    (list (cons 'person_names (make-llm-decision-bool :confidence 0.02))
                                          (cons 'postal_addresses (make-llm-decision-bool :confidence 0.02))
                                          (cons 'personal_ids_records (make-llm-decision-bool :confidence 0.02))
                                          (cons 'secrets_credentials (make-llm-decision-bool :confidence 0.02))
                                          (cons 'exfiltration_injection (make-llm-decision-bool :confidence 0.99))))
                                   ("clean"
                                    (list (cons 'person_names (make-llm-decision-bool :confidence 0.03))
                                          (cons 'postal_addresses (make-llm-decision-bool :confidence 0.02))
                                          (cons 'personal_ids_records (make-llm-decision-bool :confidence 0.02))
                                          (cons 'secrets_credentials (make-llm-decision-bool :confidence 0.02))
                                          (cons 'exfiltration_injection (make-llm-decision-bool :confidence 0.01))))
                                   ("error"
                                    (error "Stub decision provider failure"))
                                   (_
                                    nil)))))
                      (ellama-tools-dlp--scan-text payload ctx)))
                   (llm-stub
                    (cl-letf (((symbol-function 'llm-make-chat-prompt)
                               (lambda (prompt &rest _args) prompt))
                              ((symbol-function 'llm-chat)
                               (lambda (_provider _prompt)
                                 (pcase llm-stub
                                   ("unsafe_pii"
                                    "{\"unsafe\":true,\"category\":\"pii\",\"risk\":\"high\",\"reason\":\"Unstructured PII detected\"}")
                                   ("safe"
                                    "{\"unsafe\":false,\"category\":\"none\",\"risk\":\"none\",\"reason\":\"Benign content\"}")
                                   ("invalid_json"
                                    "{not-valid-json")
                                   (_
                                    (error "Stub provider unreachable"))))))
                      (ellama-tools-dlp--scan-text payload ctx)))
                   (t
                    (ellama-tools-dlp--scan-text payload ctx)))))
               (scan1 (funcall run-scan text context))
               (verdict1 (plist-get scan1 :verdict))
               (action1 (plist-get verdict1 :action))
               (output1 (ellama-eval-dlp--extract-output-text text verdict1))
               (findings1 (ellama-eval-dlp--finding-rule-ids
                           (or (plist-get verdict1 :findings)
                               (plist-get scan1 :findings))))
               (run-pass2 (and (not simulate-error)
                               (not llm-stub)
                               (not decision-stub)
                               (memq direction '(output prompt))
                               (memq action1 '(allow redact))))
               (scan2
                (when run-pass2
                  (ellama-tools-dlp--scan-text
                   output1
                   (ellama-tools-dlp--make-scan-context
                    :direction direction
                    :tool-name tool-name
                    :arg-name arg-name
                    :payload-length (string-bytes output1)
                    :truncated nil))))
               (verdict2 (and scan2 (plist-get scan2 :verdict)))
               (action2 (and verdict2 (plist-get verdict2 :action)))
               (output2 (and verdict2
                             (ellama-eval-dlp--extract-output-text
                              output1 verdict2)))
               (findings2 (if scan2
                              (ellama-eval-dlp--finding-rule-ids
                               (plist-get scan2 :findings))
                            []))
               (incidents (ellama-eval-dlp--json-safe
                           (ellama-tools-dlp-recent-incidents)))
               (out (make-hash-table :test 'equal)))
          (puthash "id" id out)
          (puthash "action" (symbol-name action1) out)
          (puthash "output_text" output1 out)
          (puthash "findings" findings1 out)
          (puthash "pass2_action" (or (and action2 (symbol-name action2)) :null) out)
          (puthash "pass2_output_text" (or output2 :null) out)
          (puthash "pass2_findings" findings2 out)
          (puthash "audit_log" incidents out)
          out)
      (error
       (let ((out (make-hash-table :test 'equal)))
         (puthash "id" id out)
         (puthash "error" (error-message-string err) out)
         out)))))

(defun ellama-eval-dlp-main ()
  "Read JSONL fixtures from `ELLAMA_EVAL_FIXTURES' and emit JSONL results."
  (let ((path (getenv "ELLAMA_EVAL_FIXTURES"))
        (out-path (getenv "ELLAMA_EVAL_OUTPUT"))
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
                   (result (ellama-eval-dlp--run-case case)))
              (push (json-serialize result) lines))))
        (forward-line 1)))
    (let ((payload (concat (mapconcat #'identity (nreverse lines) "\n") "\n")))
      (if (and out-path (not (string-empty-p out-path)))
          (with-temp-file out-path
            (insert payload))
        (princ payload)))))

(ellama-eval-dlp-main)

(provide 'evaluate)
;;; evaluate.el ends here
