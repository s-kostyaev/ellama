;;; ellama-tools.el --- Working with tools -*- lexical-binding: t; package-lint-main-file: "ellama.el"; -*-

;; Copyright (C) 2023-2026  Free Software Foundation, Inc.

;; Author: Sergey Kostyaev <sskostyaev@gmail.com>
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with GNU Emacs.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:
;;
;; Ellama is a tool for interacting with large language models from Emacs.
;; It allows you to ask questions and receive responses from the
;; LLMs.  Ellama can perform various tasks such as translation, code
;; review, summarization, enhancing grammar/spelling or wording and
;; more through the Emacs interface.  Ellama natively supports streaming
;; output, making it effortless to use with your preferred text editor.
;;

;;; Code:
(require 'ansi-color)
(require 'cl-lib)
(require 'project)
(require 'json)
(require 'llm)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'vc-git)
(require 'ellama-tools-dlp)

(declare-function llm-standard-provider-p "llm-provider-utils" (provider))
(declare-function ellama-new-session "ellama"
                  (provider prompt &optional ephemeral))
(declare-function ellama-session-p "ellama" (session))
(declare-function ellama-session-extra "ellama" (session))
(declare-function ellama-session-prompt "ellama" (session))
(declare-function ellama-session-id "ellama" (session))
(declare-function ellama--session-uid "ellama" (session))
(declare-function ellama--active-session-by-id "ellama" (id))
(declare-function ellama--active-session-by-uid "ellama" (uid))
(declare-function ellama--session-request-active-p
                  "ellama" (session &optional buffer))
(declare-function ellama--cancel-current-request
                  "ellama" (&optional append-user-header))
(declare-function ellama-session-provider "ellama" (session))
(declare-function ellama--resolve-provider-spec "ellama" (spec))
(declare-function ellama-get-session-buffer "ellama" (id))
(declare-function ellama-get-nick-prefix-for-mode "ellama" ())
(declare-function ellama--fill-long-lines "ellama" (string))
(declare-function ellama--scroll "ellama" (&optional buffer point))
(declare-function ellama--window-following-p "ellama" (buffer pos))
(declare-function ellama-image-file-p "ellama" (file-name))
(declare-function ellama--image-mime-type "ellama" (file-name))
(declare-function ellama-audio-file-p "ellama" (file-name))
(declare-function ellama--audio-mime-type "ellama" (file-name))
(declare-function ellama--file-size "ellama" (file-name))
(declare-function ellama--provider-supports-image-input-p "ellama" (provider))
(declare-function ellama--provider-supports-audio-input-p "ellama" (provider))
(declare-function ellama--session-add-pending-tool-media
                  "ellama" (session file-name))
(declare-function ellama-stream "ellama" (prompt &rest args))
(declare-function auto-revert-mode "autorevert" (&optional arg))

(defvar ellama-provider)
(defvar ellama-coding-provider)
(defvar ellama-assistant-nick)
(defvar ellama-user-nick)
(defvar ellama--current-session)
(defvar ellama--current-session-id)
(defvar ellama--current-session-uid)
(defvar ellama--active-session-states)
(defvar auto-revert-mode)
(defvar ellama-tools--processes)

(defvar ellama-tools-available nil
  "Alist containing all registered tools.")

(defvar ellama-tools-enabled nil
  "List of tools that have been enabled.")
(defcustom ellama-tools-read-before-write-enabled t
  "Require a session-local read before overwriting existing files.
When non-nil, full-file mutating tools refuse their first attempt to change an
existing file that has not been read in the current Ellama tool session.  The
next attempt is allowed so deliberate overwrites remain possible."
  :type 'boolean
  :group 'ellama)

(defvar ellama-tools--current-session nil
  "Current Ellama session used while executing tools.")

(defvar ellama-tools--confirmed-rm-git-evidence nil
  "Git commit cited during confirmation of the current shell tool call.")

(defvar ellama-tools--shell-deletion-recovery nil
  "Internal Git proof behind the current command's provider observation.")

(defvar ellama-tools--overwrite-evidence nil
  "Local evidence used to classify the current overwrite as recoverable.")

(defvar ellama-tools--write-session nil
  "Session that initiated the file write currently being applied.")

(defvar ellama-tools--session-file-writes (make-hash-table :test 'eq :weakness 'key)
  "Fingerprint tables for file writes attributed to live Ellama sessions.")

(defvar ellama-tools--session-file-backups (make-hash-table :test 'eq :weakness 'key)
  "Last verified backup per original file in each live Ellama session.")

(defvar-local ellama-tools--session-file-snapshot nil
  "Temporary file containing the materialized current session transcript.")

(defun ellama-tools--delete-session-file-snapshot ()
  "Delete the current buffer's materialized session transcript, if any."
  (when (and ellama-tools--session-file-snapshot
             (file-exists-p ellama-tools--session-file-snapshot))
    (delete-file ellama-tools--session-file-snapshot))
  (setq ellama-tools--session-file-snapshot nil))

(defun ellama-tools--set-session-extra (session extra)
  "Set SESSION EXTRA."
  (let ((offset (cl-struct-slot-offset 'ellama-session 'extra)))
    (aset session offset extra)))

(defun ellama-tools--session-extra-with (session &rest pairs)
  "Return SESSION extra plist with PAIRS applied.
PAIRS is a flat plist of keys and values."
  (let ((extra (if (plistp (ellama-session-extra session))
                   (copy-sequence (ellama-session-extra session))
                 nil)))
    (while pairs
      (setq extra (plist-put extra (pop pairs) (pop pairs))))
    extra))

(defun ellama-tools--active-session ()
  "Return the active Ellama session for tool bookkeeping."
  (when (fboundp 'ellama-session-p)
    (cond
     ((and (boundp 'ellama--current-session)
           (ellama-session-p ellama--current-session))
      ellama--current-session)
     ((ellama-session-p ellama-tools--current-session)
      ellama-tools--current-session))))

(defun ellama-tools--existing-file-key (file-name)
  "Return canonical key for existing FILE-NAME."
  (when (and (file-exists-p file-name)
             (not (file-directory-p file-name)))
    (file-truename file-name)))

(defun ellama-tools--session-list-extra (session key)
  "Return list value for SESSION extra KEY."
  (let ((value (and (ellama-session-p session)
                    (plist-get (ellama-session-extra session) key))))
    (and (listp value) value)))

(defun ellama-tools--session-note-list-extra (session key value)
  "Add VALUE to SESSION extra list KEY."
  (when (and (ellama-session-p session)
             value
             (not (member value (ellama-tools--session-list-extra
                                 session key))))
    (ellama-tools--set-session-extra
     session
     (ellama-tools--session-extra-with
      session key
      (cons value (ellama-tools--session-list-extra session key))))))

(defun ellama-tools--mark-file-read (file-name)
  "Mark existing FILE-NAME as read in the active tool session."
  (when-let* ((session (ellama-tools--active-session))
              (file-key (ellama-tools--existing-file-key file-name)))
    (ellama-tools--session-note-list-extra
     session :read-before-write-read-files file-key)))

(defun ellama-tools--file-read-p (file-name)
  "Return non-nil when FILE-NAME was read in the active tool session."
  (when-let* ((session (ellama-tools--active-session))
              (file-key (ellama-tools--existing-file-key file-name)))
    (member file-key
            (ellama-tools--session-list-extra
             session :read-before-write-read-files))))

(defun ellama-tools--read-before-write-warning-recorded-p (file-name)
  "Return non-nil when FILE-NAME already triggered read-before-write guard."
  (when-let* ((session (ellama-tools--active-session))
              (file-key (ellama-tools--existing-file-key file-name)))
    (member file-key
            (ellama-tools--session-list-extra
             session :read-before-write-warned-files))))

(defun ellama-tools--record-read-before-write-warning (file-name)
  "Record that FILE-NAME triggered read-before-write guard."
  (when-let* ((session (ellama-tools--active-session))
              (file-key (ellama-tools--existing-file-key file-name)))
    (ellama-tools--session-note-list-extra
     session :read-before-write-warned-files file-key)))

(defun ellama-tools--read-before-write-check (operation file-name)
  "Return a read-before-write refusal for OPERATION on FILE-NAME, or nil."
  (when (and ellama-tools-read-before-write-enabled
             (ellama-tools--active-session)
             (ellama-tools--existing-file-key file-name)
             (not (ellama-tools--file-read-p file-name))
             (not (ellama-tools--read-before-write-warning-recorded-p
                   file-name)))
    (ellama-tools--record-read-before-write-warning file-name)
    (format
     (concat
      "%s refused: existing file %s has not been read in this Ellama "
      "tool session. Use `read_file` or `lines_range` to inspect it, "
      "then retry. A second attempt is allowed if this overwrite is "
      "intentional.")
     operation file-name)))

(defcustom ellama-tools-allow-all nil
  "Allow `ellama' using all the tools without user confirmation.
Dangerous.  Use at your own risk."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-allowed nil
  "List of allowed `ellama' tools.
Tools from this list will work without user confirmation."
  :type '(repeat function)
  :group 'ellama)

(defcustom ellama-tools-argument-max-length 50
  "Max length of function argument in the confirmation prompt."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-read-file-default-mode 'auto
  "Default mode for the `read_file' tool.
Use `auto' to read text files as text and supported media files as media.
Use `text' to force text reading.
Use `image' to force image handling.
Use `audio' to force audio handling."
  :type '(choice (const auto)
                 (const text)
                 (const image)
                 (const audio))
  :group 'ellama)

(defcustom ellama-tools-dlp-safe-read-file-regexps
  (let* ((base-file (or load-file-name buffer-file-name default-directory))
         (base-dir (file-name-directory (expand-file-name base-file)))
         (safe-dir (condition-case nil
                       (file-truename base-dir)
                     (file-error base-dir))))
    (list (concat "\\`"
                  (regexp-quote safe-dir)
                  "ellama\\(?:-[[:alnum:]-]+\\)?\\.el\\'")))
  "Regexps matching file names whose read outputs skip DLP scans.
Only output scans from file-reading tools are skipped.  Input scans and
outputs from all other tools still use DLP."
  :type '(repeat regexp)
  :group 'ellama-tools-dlp)

(defcustom ellama-tools-shell-command-default-timeout 5
  "Default timeout in seconds for the `shell_command' tool."
  :type 'number
  :group 'ellama)

(defcustom ellama-tools-shell-command-timeout-action 'background
  "Action taken when `shell_command' exceeds its timeout.
When set to `background' (the default), the running process is promoted
to a managed background process that can be inspected, fed input, or
stopped with `shell_process'.  When set to `kill', the timed-out process
is terminated."
  :type '(choice (const :tag "Keep running in background" background)
                 (const :tag "Kill process" kill))
  :group 'ellama)

(defcustom ellama-tools-process-max-output-bytes 524288
  "Maximum number of bytes retained per managed background process buffer.
When output exceeds this limit, the oldest portion of the buffer is
trimmed."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-process-max-finished 20
  "Maximum number of exited managed background processes kept in memory.
Older finished entries beyond this limit are evicted from the process
registry and their raw output buffers are killed."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-process-list-display-function #'pop-to-buffer
  "Function used to display the `*Ellama Processes*' buffer.
It may be a one-argument buffer-display function such as `pop-to-buffer'
\(default: other window, selected), `switch-to-buffer' (same window), or
`display-buffer' (other window without selecting), or a two-argument
`display-buffer' action function such as `display-buffer-same-window'."
  :type '(choice (function-item :tag "Other window, selected (pop-to-buffer)" pop-to-buffer)
                 (function-item :tag "Same window (switch-to-buffer)" switch-to-buffer)
                 (function-item :tag "Other window, unselected (display-buffer)" display-buffer)
                 (function-item :tag "Same window action (display-buffer-same-window)" display-buffer-same-window)
                 (function :tag "Custom function"))
  :group 'ellama)

(defcustom ellama-tools-grep-backend 'auto
  "Search backend used by the `grep' and `grep_in_file' tools.
When set to `auto', use ripgrep (`rg') when available on the variable
`exec-path' and fall back to `grep'.  Set to `rg' or `grep' to force a
specific backend."
  :type '(choice (const :tag "Auto (rg if available, else grep)" auto)
                 (const :tag "ripgrep (rg)" rg)
                 (const :tag "grep" grep))
  :group 'ellama)

(defcustom ellama-tools-directory-tree-ignore-dirs
  '("node_modules" "_build" "target" "__pycache__" "dist" ".git" ".venv" "venv")
  "Directory names skipped by `directory_tree' during recursive traversal."
  :type '(repeat string)
  :group 'ellama)

(defcustom ellama-tools-confirm-timeout nil
  "Optional timeout in seconds for tool and DLP confirmation prompts.
When set to a positive number, unanswered tool and input DLP confirmation
prompts automatically select the safe default (deny), and unanswered output
or outbound-prompt DLP warning prompts automatically select `redact', after
that many seconds so unattended sessions do not block indefinitely."
  :type '(choice (const :tag "No timeout" nil)
                 (number :tag "Seconds"))
  :group 'ellama)

(defcustom ellama-tools-mandatory-confirm-default-timeout 30
  "Default timeout in seconds for mandatory user confirmation prompts.
Mandatory prompts cannot be bypassed by `ellama-tools-allow-all' or
per-session approval caches, and always select the safe default (deny)
when this timeout expires."
  :type 'number
  :group 'ellama)

(defcustom ellama-tools-allow-unsandboxed-commands t
  "Allow `shell_command' to request unsandboxed execution with user approval.
When non-nil and `ellama-tools-use-srt' is enabled, an agent may pass
`no_sandbox' to `shell_command' to run a single command directly on the
host outside `srt' (for example, to run host-only tools or open an
unsandboxed `ixtty' session via `ixtty open --unsandboxed').  Every
request requires explicit mandatory user approval with a fail-closed
timeout and never disables `srt' for other commands or running
background processes.  When nil, all `no_sandbox' requests are rejected
without prompting."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-unsandboxed-confirm-timeout 30
  "Fail-closed timeout in seconds for unsandboxed `shell_command' approvals.
When this timeout expires without an explicit `y' from the user, the
unsandboxed command is automatically denied.  Falls back to
`ellama-tools-mandatory-confirm-default-timeout' (or 30 seconds) if nil
or non-positive."
  :type '(choice (const :tag "Use mandatory default timeout" nil)
                 (number :tag "Seconds"))
  :group 'ellama)

(defun ellama-tools--default-trash-command ()
  "Return the standard trash backend for this operating system."
  (pcase system-type
    ('darwin "trash")
    ('gnu/linux (if (executable-find "gio") '("gio" "trash") 'emacs))
    ('windows-nt "recycle.exe")
    (_ 'emacs)))

(defcustom ellama-tools-trash-command (ellama-tools--default-trash-command)
  "Command used by the `trash_files' tool to move paths to the trash.
Use `emacs' for built-in `move-file-to-trash', an executable name or path,
or a list containing the executable followed by fixed arguments, for
example (\"gio\" \"trash\").
File names are appended as separate absolute-path arguments.  Shell aliases,
pipelines and shell expansion are not supported.  Nil disables this tool.
The default depends on `system-type'.  External commands must be in the
variable `exec-path'.  Built-in trash cannot run inside SRT; configure an
external command when sandboxing is enabled.  Built-in trash is also
disabled on Windows, where Emacs' API cannot guarantee recycling.  Ellama
never falls back to permanent deletion."
  :type '(choice (const :tag "Disabled" nil)
                 (const :tag "Built-in Emacs trash" emacs)
                 (string :tag "Executable")
                 (repeat :tag "Executable and fixed arguments" string))
  :group 'ellama)

(defcustom ellama-tools-balanced-edit-enabled t
  "Validate code syntax before tools write file contents.
When non-nil, mutating file tools reject edits whose resulting buffer has
unbalanced delimiters or invalid syntax in configured major modes."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-balanced-edit-modes '(prog-mode conf-mode)
  "Major modes where mutating file tools validate resulting buffers.
Validation is applied when the visited file buffer derives from one of these
modes.  Keep text-oriented modes out of this list to avoid rejecting ordinary
prose that happens to contain unmatched delimiter characters."
  :type '(repeat symbol)
  :group 'ellama)

(defcustom ellama-tools-edit-before-shell-commands nil
  "Project-local shell commands to run before edit tools mutate files.
Each entry must be a plist with a required `:command' string.  When
`:show-output' is non-nil, successful hook output is returned to the agent.
Failing hooks are always returned to the agent and block the edit."
  :type '(repeat (plist :options ((:command string)
                                  (:show-output boolean)
                                  (:name string))))
  :group 'ellama)

(defcustom ellama-tools-edit-after-shell-commands nil
  "Project-local shell commands to run after edit tools mutate files.
Each entry must be a plist with a required `:command' string.  When
`:show-output' is non-nil, successful hook output is returned to the agent.
Failing hooks are always returned to the agent and do not roll back the edit."
  :type '(repeat (plist :options ((:command string)
                                  (:show-output boolean)
                                  (:name string))))
  :group 'ellama)

(defcustom ellama-tools-use-srt nil
  "Run shell-based tools via `srt'.
When non-nil, `shell_command', `grep' and `grep_in_file' run inside the
configured sandbox runtime.
Non-shell file tools also apply local filesystem checks derived from the same
`srt' settings file (`denyRead', `allowWrite', `denyWrite') to reduce policy
drift.  Missing `srt', missing settings, or malformed settings signal a
`user-error' (fail closed)."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-srt-program "srt"
  "Sandbox runtime executable used when `ellama-tools-use-srt' is non-nil."
  :type 'string
  :group 'ellama)

(defcustom ellama-tools-srt-args nil
  "Extra arguments passed to `srt' before the wrapped command.
`--settings'/`-s' in this list also select the config used by local non-shell
filesystem checks.  If not provided, `~/.srt-settings.json' is used."
  :type '(repeat string)
  :group 'ellama)

(defvar ellama-tools--srt-policy-cache nil
  "Cached parsed `srt' filesystem policy.
Plist with keys `:path', `:mtime' and `:policy'.")

(defcustom ellama-tools-subagent-default-max-steps 30
  "Default maximum number of auto-continue steps for a sub-agent."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-subagent-loop-detection-enabled t
  "Detect repeated identical tool calls in sub-agent sessions.
When non-nil, sub-agent tools return recovery guidance on repeated identical
calls and terminate the subtask if the same consecutive call chain continues."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-subagent-loop-detection-repeated-threshold 2
  "Number of consecutive identical sub-agent tool calls that triggers recovery.
Values below 2 are treated as 2 so the first call is never considered a loop."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-subagent-loop-detection-max-traces 50
  "Maximum recent sub-agent tool calls retained for loop detection."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-agent-default-max-steps 40
  "Default maximum number of auto-continue steps for plan-and-act agents."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-task-template-dirs
  (list (locate-user-emacs-file "ellama/task-templates"))
  "Directories used to resolve relative task template names.
The `task_from_template' tool renders a template before spawning a sub-agent.
When `template_base' is omitted in a direct Lisp call, relative template names
are searched in these directories."
  :type '(repeat directory)
  :group 'ellama)

(defcustom ellama-tools-task-template-allow-absolute-paths nil
  "Allow `task_from_template' template names to be absolute file names.
When nil, absolute template names are rejected.  Relative template names are
always resolved under either the tool call's `template_base' argument or
`ellama-tools-task-template-dirs'."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-output-line-budget-enabled t
  "Enable per-tool output line-budget truncation.
The guard applies before output is sent back to the LLM."
  :type 'boolean
  :group 'ellama)

(defcustom ellama-tools-output-line-budget-max-lines 200
  "Maximum line count allowed per tool-output payload."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-output-line-budget-max-line-length 4000
  "Maximum character count allowed for one output line."
  :type 'integer
  :group 'ellama)

(defcustom ellama-tools-output-line-budget-save-overflow-file t
  "Save full overflowing output to a temp file when source is unknown."
  :type 'boolean
  :group 'ellama)

(defconst ellama-tools--output-sections-property
  'ellama-tools-output-sections
  "Text property storing independently processed output sections.")

(defcustom ellama-tools-subagent-continue-prompt "Task not marked complete. Continue working. If you are done, YOU MUST use the `report_result` tool."
  "Prompt sent to sub-agent to keep the loop going."
  :type 'string
  :group 'ellama)

(defcustom ellama-tools-agent-planning-prompt
  "Create a concise checklist plan for the user's task before acting.
Inspect context with tools if needed. When the plan is ready, either call the
`agent_submit_plan` tool with the full checklist, or include this block exactly
if tool calls are not available:

BEGIN_ELLAMA_AGENT_STATE
phase: acting
plan:
- [ ] First concrete step
- [ ] Second concrete step
END_ELLAMA_AGENT_STATE"
  "Prompt sent while the plan-and-act loop is planning."
  :type 'string
  :group 'ellama)

(defcustom ellama-tools-agent-continue-prompt
  "Continue the plan-and-act loop. Work on the first pending checklist item.
After each meaningful change, call `agent_update_plan` or include an updated
BEGIN_ELLAMA_AGENT_STATE block. When all items are complete, call
`agent_report_result` or set phase: done with a result."
  "Prompt sent to continue a plan-and-act loop."
  :type 'string
  :group 'ellama)

(defcustom ellama-tools-subagent-roles
  '(("general"
     :system "You are a helpful general assistant."
     :tools :all)

    ("explorer"
     :system "Explore, inspect, and report findings. Do not modify files."
     :tools ("session_file" "read_file" "directory_tree" "grep" "grep_in_file"
             "count_lines" "lines_range" "project_root"))

    ("coder"
     :system "You are an expert software developer. Make precise changes."
     :tools ("session_file" "read_file" "write_file" "edit_file" "append_file"
             "prepend_file" "move_file" "backup_file" "grep" "grep_in_file" "project_root"
             "directory_tree" "count_lines" "lines_range" "shell_command"
             "shell_process")
     :provider 'ellama-coding-provider)

    ("bash"
     :system "You are a bash scripting expert."
     :tools ("shell_command" "shell_process")
     :provider 'ellama-coding-provider))

  "Subagent roles with provider, system prompt and allowed tools."
  :type '(alist :key-type string :value-type plist)
  :group 'ellama)

(defcustom ellama-tools-subagent-list-display-function #'pop-to-buffer
  "Function used to display the `*Ellama Subagents*' buffer.
It may be a one-argument buffer-display function such as `pop-to-buffer'
\(default: other window, selected), `switch-to-buffer' (same window), or
`display-buffer' (other window without selecting), or a two-argument
`display-buffer' action function such as `display-buffer-same-window'."
  :type '(choice (function-item :tag "Other window, selected (pop-to-buffer)" pop-to-buffer)
                 (function-item :tag "Same window (switch-to-buffer)" switch-to-buffer)
                 (function-item :tag "Other window, unselected (display-buffer)" display-buffer)
                 (function-item :tag "Same window action (display-buffer-same-window)" display-buffer-same-window)
                 (function :tag "Custom function"))
  :group 'ellama)

(defun ellama-tools--subagent-task-tool-p (tool)
  "Return non-nil when TOOL can spawn or continue a sub-agent."
  (member (llm-tool-name tool) '("task" "task_from_template" "follow_up_task")))

(defun ellama-tools--subagent-disallowed-all-tool-p (tool)
  "Return non-nil when TOOL must not be inherited by `:all' sub-agent roles."
  (or (ellama-tools--subagent-task-tool-p tool)
      (equal (llm-tool-name tool) "ask_user")))

(defun ellama-tools--tool-names-from-list (tools)
  "Return list of tool names extracted from TOOLS."
  (delq nil (mapcar (lambda (tool)
                      (when (llm-tool-p tool)
                        (llm-tool-name tool)))
                    tools)))

(defun ellama-tools--parent-allowed-tool-names ()
  "Return `(RESTRICTED . NAMES)' for active parent tool limits.
When RESTRICTED is non-nil, sub-agents may only use tools in NAMES."
  (let* ((session (ellama-tools--active-session))
         (session-extra (and (ellama-session-p session)
                             (ellama-session-extra session)))
         (has-extra-tools (and (plistp session-extra)
                               (plist-member session-extra :tools)))
         (extra-tools (and has-extra-tools (plist-get session-extra :tools)))
         (prompt (and (ellama-session-p session)
                      (ellama-session-prompt session)))
         (prompt-tools (and (llm-chat-prompt-p prompt)
                            (llm-chat-prompt-tools prompt))))
    (cond
     (has-extra-tools
      (cons t (ellama-tools--tool-names-from-list extra-tools)))
     (prompt-tools
      (cons t (ellama-tools--tool-names-from-list prompt-tools)))
     (ellama-tools-enabled
      (cons t (ellama-tools--tool-names-from-list ellama-tools-enabled)))
     (t
      (cons nil nil)))))

(defun ellama-tools--subagent-role-readonly-p (role)
  "Return non-nil when sub-agent ROLE only exposes read-only built-in tools."
  (when-let* (((stringp role))
              (cfg (cdr (assoc role ellama-tools-subagent-roles)))
              (tools (plist-get cfg :tools))
              ((listp tools)))
    (cl-every (lambda (name)
                (and (stringp name)
                     (eq (cdr (assoc name ellama-tools-dlp--builtin-risk-profile))
                         'read)))
              tools)))

(defun ellama-tools--for-role (role)
  "Resolve tools allowed for ROLE without escalating parent privileges."
  (let* ((cfg (cdr (assoc role ellama-tools-subagent-roles)))
         (tools (plist-get cfg :tools))
         (parent-limit (ellama-tools--parent-allowed-tool-names))
         (parent-restricted (car parent-limit))
         (parent-names (cdr parent-limit))
         (resolved
          (cond
           ((eq tools :all)
            (cl-remove-if #'ellama-tools--subagent-disallowed-all-tool-p
                          ellama-tools-available))
           ((listp tools)
            (cl-remove-if-not
             (lambda (tool) (member (llm-tool-name tool) tools))
             ellama-tools-available))
           (t
            nil))))
    (if parent-restricted
        (cl-remove-if-not
         (lambda (tool) (member (llm-tool-name tool) parent-names))
         resolved)
      resolved)))

(defun ellama-tools--provider-for-role (role)
  "Resolve provider for ROLE."
  (let* ((cfg (cdr (assoc role ellama-tools-subagent-roles)))
         (provider (plist-get cfg :provider))
         (depth 0))
    (while (and provider
                (< depth 8)
                (not (llm-standard-provider-p provider)))
      (let ((next (cond
                   ((symbolp provider)
                    (cond
                     ((boundp provider) (symbol-value provider))
                     ((functionp provider) (funcall provider))
                     (t nil)))
                   ((functionp provider)
                    (funcall provider))
                   ((and (consp provider)
                         (eq (car provider) 'quote)
                         (consp (cdr provider))
                         (null (cddr provider)))
                    (cadr provider))
                   ((fboundp 'ellama--resolve-provider-spec)
                    (ellama--resolve-provider-spec provider))
                   (t nil))))
        (if (eq next provider)
            (setq provider nil)
          (setq provider next)))
      (setq depth (1+ depth)))
    (if (llm-standard-provider-p provider)
        provider
      ellama-provider)))

(defvar-local ellama-tools-confirm-allowed nil
  "Buffer-local hash table of allowed functions.
Key is a function name symbol.  Value is a boolean t.")

(defconst ellama-tools--call-log-buffer-name "*Ellama Tool Call Logs*"
  "Name of the buffer with tool call confirmation logs.")

(defun ellama-tools--log-call (status function-name args)
  "Append tool call log entry with STATUS for FUNCTION-NAME and ARGS."
  (let ((buf (get-buffer-create ellama-tools--call-log-buffer-name))
        (args-display
         (mapcar (lambda (arg) (format "%S" arg))
                 (cl-remove-if (lambda (arg) (functionp arg)) args))))
    (with-current-buffer buf
      (goto-char (point-max))
      (insert (format-time-string "[%Y-%m-%d %H:%M:%S] "))
      (insert (format "%s %s" status function-name))
      (when args-display
        (insert (format " %s" (mapconcat #'identity args-display ", "))))
      (insert "\n"))))

(defun ellama-tools--read-char-choice
    (prompt choices &optional timeout default-char quit-char)
  "Read a character from CHOICES showing PROMPT.
When TIMEOUT is a positive number, automatically return DEFAULT-CHAR
after TIMEOUT seconds without blocking indefinitely.
Optional QUIT-CHAR overrides the character returned on `quit'."
  (let ((timed-out nil)
        (fallback (or default-char ?n))
        (on-quit (or quit-char default-char ?n)))
    (if (and (numberp timeout) (> timeout 0))
        (let* ((full-prompt
                (format "%s [default %c in %gs]: "
                        (string-trim-right prompt "[: ]+")
                        fallback
                        timeout))
               (ans
                (condition-case nil
                    (with-timeout (timeout
                                   (setq timed-out t)
                                   fallback)
                      (read-char-choice full-prompt choices))
                  (quit on-quit)
                  (error fallback))))
          (cons ans timed-out))
      (cons (condition-case nil
                (read-char-choice prompt choices)
              (quit on-quit)
              (error fallback))
            nil))))

(defun ellama-tools--mandatory-effective-timeout (&optional timeout)
  "Return positive fail-closed timeout in seconds for mandatory approval.
Uses TIMEOUT when positive, else `ellama-tools-confirm-timeout', else
`ellama-tools-mandatory-confirm-default-timeout', else 30."
  (cond
   ((and (numberp timeout) (> timeout 0)) timeout)
   ((and (numberp ellama-tools-confirm-timeout)
         (> ellama-tools-confirm-timeout 0))
    ellama-tools-confirm-timeout)
   ((and (numberp ellama-tools-mandatory-confirm-default-timeout)
         (> ellama-tools-mandatory-confirm-default-timeout 0))
    ellama-tools-mandatory-confirm-default-timeout)
   (t 30)))

(defun ellama-tools--confirm-mandatory-detailed (prompt &optional details timeout)
  "Ask a mandatory fail-closed confirmation for PROMPT.
Returns symbol `approved', `rejected', or `timed-out'.
Optional DETAILS are shown when the user selects `(v)iew'.
TIMEOUT overrides the default fail-closed timeout in seconds."
  (let* ((effective-timeout (ellama-tools--mandatory-effective-timeout timeout))
         (choices (if details '(?y ?n ?v) '(?y ?n)))
         (suffix (if details " (y)es, (n)o, (v)iew: " " (y)es, (n)o: "))
         (outcome 'rejected))
    (save-window-excursion
      (while
          (let* ((res (ellama-tools--read-char-choice
                       (concat prompt suffix)
                       choices
                       effective-timeout
                       ?n))
                 (answer (car res))
                 (timed-out (cdr res)))
            (cond
             ((and details (eq answer ?v))
              (let ((buf (get-buffer-create "*Ellama Confirmation*")))
                (with-current-buffer buf
                  (erase-buffer)
                  (insert (propertize "Ellama Mandatory Confirmation\n"
                                      'face '(:weight bold :height 1.2)))
                  (insert "\n" prompt "\n\n" details "\n"))
                (display-buffer buf))
              t)
             ((eq answer ?y)
              (ellama-tools--log-call "mandatory-accepted" prompt nil)
              (setq outcome 'approved)
              nil)
             (t
              (ellama-tools--log-call
               (if timed-out "mandatory-timed-out" "mandatory-rejected")
               prompt nil)
              (setq outcome (if timed-out 'timed-out 'rejected))
              nil)))))
    outcome))

(defun ellama-tools-confirm-mandatory (prompt &optional details timeout)
  "Ask the user a mandatory yes/no confirmation for PROMPT.
Unlike `ellama-tools-confirm', this check is never bypassed by
`ellama-tools-allow-all' or `ellama-tools-confirm-allowed' and never
offers an \"always\" option.  Optional DETAILS are displayed when the
user chooses view (`v').  If the user does not reply within TIMEOUT
seconds (defaulting to `ellama-tools-confirm-timeout' or
`ellama-tools-mandatory-confirm-default-timeout'), return nil (the safe
default)."
  (eq (ellama-tools--confirm-mandatory-detailed prompt details timeout)
      'approved))

(defun ellama-tools--confirm-call (function function-name &rest args)
  "Ask for confirmation before calling FUNCTION named FUNCTION-NAME.
ARGS are passed to FUNCTION.
Generates prompt automatically.  User can approve once (y), approve
for all future calls (a), forbid (n), or view the details in a
buffer (v) before deciding.  Returns the result of FUNCTION if
approved, \"Forbidden by the user\" otherwise.
For async tools (callback as first argument), pass string results to the
callback and return nil."
  (let ((confirmation (and (hash-table-p ellama-tools-confirm-allowed)
                           (gethash function ellama-tools-confirm-allowed nil))))
    (cond
     ;; Unsandboxed shell commands always use their own non-bypassable
     ;; mandatory confirmation inside `ellama-tools-shell-command-tool'
     ;; (no "(a)lways" option, fail-closed timeout).
     ((and (eq function #'ellama-tools-shell-command-tool)
           ellama-tools-use-srt
           (ellama-tools--json-truthy-p (nth 4 args)))
      (apply function args))
     ;; If user has approved all calls, just execute the function
     ((or confirmation
          ellama-tools-allow-all
          (cl-find function ellama-tools-allowed))
      (ellama-tools--log-call "autoaccepted" function-name args)
      (let* ((result (apply function args))
             (result-str (if (stringp result)
                             result
                           (when result
                             (json-encode result))))
             (cb (and args
                      (functionp (car args))
                      (car args))))
        (if cb
            (progn
              (when result-str
                (funcall cb result-str))
              nil)
          (or result-str "done"))))
     ;; Otherwise, ask for confirmation
     (t
      ;; Generate prompt with truncated string arguments
      (save-window-excursion
        (let* ((args-display
                (mapcar (lambda (arg)
                          (cond
                           ((stringp arg)
                            (string-truncate-left
                             arg
                             ellama-tools-argument-max-length))
                           (t
                            (format "%S" arg))))
                        (cl-remove-if (lambda (arg) (functionp arg)) args)))
               (prompt (format "Allow calling %s with arguments: %s?"
                               function-name
                               (mapconcat #'identity args-display ", ")))
               result
               decision)
          (while
              (let* ((res (ellama-tools--read-char-choice
                           (format "%s (y)es, (a)lways, (n)o, (r)eply, (v)iew: "
                                   prompt)
                           '(?y ?a ?n ?r ?v)
                           ellama-tools-confirm-timeout
                           ?n))
                     (answer (car res))
                     (timed-out (cdr res)))
                (cond
                 ;; View - show buffer with full details
                 ((eq answer ?v)
                  (let* ((buf (get-buffer-create "*Ellama Confirmation*"))
                         (args-full
                          (mapcar (lambda (arg)
                                    (cond
                                     ((stringp arg)
                                      arg)
                                     (t
                                      (format "%S" arg))))
                                  (cl-remove-if (lambda (arg) (functionp arg)) args))))
                    (with-current-buffer buf
                      (erase-buffer)
                      (insert (propertize "Ellama Function Call Confirmation\n"
                                          'face '(:weight bold :height 1.2)))
                      (insert "\n")
                      (insert (format "Function: %s\n\n" function-name))
                      (insert "Arguments:\n")
                      (dolist (arg args-full)
                        (insert (format "  - %s\n" arg))))
                    (display-buffer buf))
                  t) ;; Try again.
                 ;; Yes - execute function once
                 ((eq answer ?y)
                  (setq decision "accepted")
                  (setq result (apply function args))
                  nil) ;; Done.
                 ;; Always - remember approval and execute function
                 ((eq answer ?a)
                  (setq decision "accepted")
                  (unless (hash-table-p ellama-tools-confirm-allowed)
                    (setq-local ellama-tools-confirm-allowed (make-hash-table)))
                  (puthash function t ellama-tools-confirm-allowed)
                  (setq result (apply function args))
                  nil) ;; done
                 ;; No or timeout - deny safely
                 ((eq answer ?n)
                  (setq decision (if timed-out "timed-out" "rejected"))
                  (setq result
                        (if timed-out
                            "Timed out waiting for user confirmation; selected safe default (denied)."
                          "Forbidden by the user"))
                  nil) ;; Done.
                 ;; Reply - custom response
                 ((eq answer ?r)
                  (setq decision "rejected")
                  (setq result (read-string "Answer to the agent: "))
                  nil))))
          (when decision
            (ellama-tools--log-call decision function-name args))
          (let ((result-str (if (stringp result)
                                result
                              (when result
                                (json-encode result))))
                (cb (and args
                         (functionp (car args))
                         (car args))))
            (if cb
                (progn
                  (when result-str
                    (funcall cb result-str))
                  nil)
              (or result-str "done")))))))))

(defun ellama-tools-confirm (function &rest args)
  "Ask user for confirmation before calling FUNCTION with ARGS."
  (apply #'ellama-tools--confirm-call
         function
         (if (symbolp function)
             (symbol-name function)
           "anonymous-function")
         args))

(defun ellama-tools-confirm-with-name (function name &rest args)
  "Ask user for confirmation before calling FUNCTION with ARGS.
NAME is fallback label used when FUNCTION has no symbol name."
  (apply #'ellama-tools--confirm-call
         function
         (if (symbolp function)
             (symbol-name function)
           (cond
            ((stringp name) name)
            ((symbolp name) (symbol-name name))
            (t "anonymous-function")))
         args))

(defun ellama-tools--make-confirm-wrapper (func name)
  "Make confirmation wrapper for FUNC.
NAME is fallback label used when FUNC has no symbol name."
  (if (symbolp func)
      (lambda (&rest args)
        (apply #'ellama-tools-confirm func args))
    (lambda (&rest args)
      (apply #'ellama-tools-confirm-with-name func name args))))

(defun ellama-tools--dlp-make-scan-context
    (direction tool-name &optional arg-name tool-metadata)
  "Build DLP scan context for DIRECTION, TOOL-NAME and ARG-NAME.
TOOL-METADATA may include `:tool-origin', `:server-id', `:tool-identity',
`:recoverable-input', `:pem-open-before', and `:source-files' values."
  (let ((context
         (ellama-tools-dlp--make-scan-context
          :direction direction
          :tool-name tool-name
          :arg-name arg-name
          :payload-length 0
          :truncated nil
          :tool-origin (plist-get tool-metadata :tool-origin)
          :server-id (plist-get tool-metadata :server-id)
          :tool-identity (plist-get tool-metadata :tool-identity)
          :recoverable-input (plist-get tool-metadata :recoverable-input)
          :pem-open-before (and (eq direction 'output)
                                (plist-get tool-metadata :pem-open-before))
          :source-files (and (eq direction 'output)
                             (plist-get tool-metadata :source-files)))))
    (when (and (eq direction 'input)
               (or (plist-get tool-metadata :file-editor)
                   (plist-get tool-metadata :readonly-subagent)))
      (setq context (plist-put context :ignore-sql-mutation-rules t)))
    (if-let* (((eq direction 'input))
              ((or (null arg-name) (equal arg-name "cmd")))
              (shape (plist-get tool-metadata :shell-literal-shape)))
        (plist-put context :shell-literal-shape shape)
      context)))

(defun ellama-tools--tool-category-name (tool-plist)
  "Return normalized category name from TOOL-PLIST, or nil."
  (let ((category (plist-get tool-plist :category)))
    (cond
     ((stringp category) category)
     ((symbolp category) (symbol-name category))
     (t nil))))

(defun ellama-tools--tool-scan-metadata (tool-plist)
  "Return DLP scan metadata plist for TOOL-PLIST."
  (let* ((tool-name (plist-get tool-plist :name))
         (category (ellama-tools--tool-category-name tool-plist)))
    (if (and (stringp category)
             (string-prefix-p "mcp-" category))
        (list :tool-origin 'mcp
              :server-id category
              :tool-identity (format "%s/%s" category tool-name))
      (list :tool-origin 'builtin
            :tool-identity tool-name
            :shell-command (eq (plist-get tool-plist :function)
                               #'ellama-tools-shell-command-tool)
            :file-editor (memq (plist-get tool-plist :function)
                               '(ellama-tools-write-file-tool ellama-tools-edit-file-tool
                                                              ellama-tools-append-file-tool ellama-tools-prepend-file-tool))
            :recoverable-input
            (or (eq (plist-get tool-plist :function) #'ellama-tools-backup-file-tool)
                (and (eq (plist-get tool-plist :function) #'ellama-tools-trash-files-tool)
                     (or (eq ellama-tools-trash-command 'emacs)
                         (equal ellama-tools-trash-command
                                (ellama-tools--default-trash-command)))))))))

(defun ellama-tools--tool-call-values (async call-args)
  "Return positional CALL-ARGS, excluding callback when ASYNC."
  (if (and async call-args (functionp (car call-args)))
      (cdr call-args)
    call-args))

(defun ellama-tools--output-source-info (kind path)
  "Return output source info plist for KIND and PATH."
  (when (and (stringp path) (> (length path) 0))
    (list :kind kind
          :path (expand-file-name path))))

(defun ellama-tools--canonical-file-name-for-dlp (file-name)
  "Return canonical FILE-NAME for DLP matching, or nil."
  (when (and (stringp file-name) (not (string-empty-p file-name)))
    (let ((expanded (expand-file-name file-name)))
      (condition-case nil
          (file-truename expanded)
        (file-error expanded)))))

(defun ellama-tools--dlp-safe-read-file-p (file-name)
  "Return non-nil when FILE-NAME is safe for read-output DLP scans."
  (when-let* ((path (ellama-tools--canonical-file-name-for-dlp file-name)))
    (seq-some
     (lambda (regexp)
       (and (stringp regexp)
            (string-match-p regexp path)))
     ellama-tools-dlp-safe-read-file-regexps)))

(defun ellama-tools--tool-output-source-info (tool-name values)
  "Return source info plist for TOOL-NAME using VALUES."
  (pcase tool-name
    ((or "read_file" "lines_range" "count_lines")
     (ellama-tools--output-source-info 'file (car values)))
    ("grep_in_file"
     (ellama-tools--output-source-info 'file (nth 1 values)))
    ((or "grep" "directory_tree")
     (ellama-tools--output-source-info 'directory (car values)))
    (_
     nil)))

(defconst ellama-tools--dlp-pem-open-before-property
  'ellama-tools-dlp-pem-open-before
  "Text property marking output that starts inside an open PEM private key.")

(defun ellama-tools--dlp-eligible-source-file (candidate)
  "Return expanded regular file path for CANDIDATE when eligible for DLP lookup."
  (when (and (stringp candidate)
             (> (length candidate) 0)
             (not (string-match-p "[$`*?\n\r\0]" candidate))
             (not (file-remote-p candidate)))
    (condition-case nil
        (let ((expanded (expand-file-name candidate)))
          (when (and (not (file-remote-p expanded))
                     (file-regular-p expanded)
                     (file-readable-p expanded)
                     (not (ellama-tools--tool-check-file-access expanded 'read))
                     (not (ellama-tools--dlp-safe-read-file-p expanded)))
            (let* ((true (file-truename expanded))
                   (attrs (and (not (file-remote-p true))
                               (file-attributes true)))
                   (size (and attrs (file-attribute-size attrs))))
              (when (and (integerp size)
                         (> size 0)
                         (<= size ellama-tools-dlp--source-file-max-bytes))
                expanded))))
      (error nil))))

(defun ellama-tools--dlp-output-source-files (candidates)
  "Return deduplicated list of eligible DLP source files from CANDIDATES."
  (let ((seen (make-hash-table :test 'equal))
        (result nil)
        (limit ellama-tools-dlp--source-file-max-files))
    (dolist (cand candidates)
      (when (< (length result) limit)
        (when-let* ((path (ellama-tools--dlp-eligible-source-file cand))
                    (key (or (condition-case nil
                                 (file-truename path)
                               (error nil))
                             path)))
          (unless (gethash key seen)
            (puthash key t seen)
            (push path result)))))
    (nreverse result)))

(defun ellama-tools--shell-command-source-files (command)
  "Extract eligible local input file paths referenced in shell COMMAND.
Return nil when COMMAND is invalid or exceeds the DLP scan limit."
  (when (and (stringp command)
             (> (length command) 0)
             (<= (string-bytes command) ellama-tools-dlp-max-scan-size))
    (let ((len (length command))
          (i 0)
          (expect-cmd t)
          (after-input-redir nil)
          (candidates nil))
      (while (< i len)
        (let ((ch (aref command i)))
          (cond
           ((memq ch '(?\s ?\t ?\r))
            (setq i (1+ i)))
           ((memq ch '(?\; ?| ?& ?\( ?\) ?\n))
            (setq expect-cmd t
                  after-input-redir nil
                  i (1+ i)))
           ((eq ch ?<)
            (setq after-input-redir t
                  i (1+ i))
            (when (and (< i len) (eq (aref command i) ?<))
              ;; Ignore heredoc delimiter (`<<EOF`).
              (setq after-input-redir nil
                    i (1+ i))))
           ((eq ch ?>)
            (setq after-input-redir nil
                  i (1+ i))
            (when (and (< i len) (eq (aref command i) ?>))
              (setq i (1+ i))))
           (t
            (let ((start i)
                  (buf nil)
                  (in-single nil)
                  (in-double nil))
              (while (and (< i len)
                          (or in-single in-double
                              (not (memq (aref command i)
                                         '(?\s ?\t ?\r ?\n ?\; ?| ?& ?\( ?\) ?< ?>)))))
                (let ((c (aref command i)))
                  (cond
                   (in-single
                    (if (eq c ?')
                        (setq in-single nil)
                      (push c buf))
                    (setq i (1+ i)))
                   (in-double
                    (cond
                     ((and (eq c ?\\) (< (1+ i) len))
                      (push (aref command (1+ i)) buf)
                      (setq i (+ i 2)))
                     ((eq c ?\")
                      (setq in-double nil
                            i (1+ i)))
                     (t
                      (push c buf)
                      (setq i (1+ i)))))
                   ((eq c ?')
                    (setq in-single t
                          i (1+ i)))
                   ((eq c ?\")
                    (setq in-double t
                          i (1+ i)))
                   ((and (eq c ?\\) (< (1+ i) len))
                    (push (aref command (1+ i)) buf)
                    (setq i (+ i 2)))
                   (t
                    (push c buf)
                    (setq i (1+ i))))))
              (let ((token (concat (nreverse buf))))
                (cond
                 (after-input-redir
                  (setq after-input-redir nil)
                  (push token candidates))
                 (expect-cmd
                  ;; Skip leading VAR=val assignments, stay in command position.
                  (unless (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*=" token)
                    (setq expect-cmd nil)))
                 ((string-match "\\`\\(?:if\\|--file\\)=\\(.+\\)\\'" token)
                  (push (match-string 1 token) candidates))
                 ((not (string-prefix-p "-" token))
                  (push token candidates))))
              (when (= i start)
                (setq i (1+ i))))))))
      (ellama-tools--dlp-output-source-files (nreverse candidates)))))

(defun ellama-tools--file-unclosed-pem-before-line-p (file from)
  "Return non-nil when FILE has an unclosed PEM private key before line FROM."
  (when (and ellama-tools-dlp-enabled
             (stringp file)
             (not (file-remote-p file))
             (numberp from)
             (> (truncate from) 1)
             (fboundp 'ellama-tools-dlp--unclosed-pem-prefix-p))
    (condition-case nil
        (let ((expanded (ellama-tools--resolve-read-file-name file)))
          (when (and (not (file-remote-p expanded))
                     (file-regular-p expanded)
                     (file-readable-p expanded)
                     (not (ellama-tools--tool-check-file-access expanded 'read))
                     (not (ellama-tools--dlp-safe-read-file-p expanded)))
            (let ((true (file-truename expanded)))
              (unless (file-remote-p true)
                (with-temp-buffer
                  (let ((file-name-handler-alist nil))
                    (insert-file-contents
                     true nil 0 (max 65536 ellama-tools-dlp-max-scan-size)))
                  (goto-char (point-min))
                  (forward-line (1- (truncate from)))
                  (let* ((end (point))
                         (start (max (point-min) (- end 32768))))
                    (ellama-tools-dlp--unclosed-pem-prefix-p
                     (buffer-substring-no-properties start end))))))))
      (error nil))))

(defun ellama-tools--tool-output-context (tool-plist call-args)
  "Build output context plist from TOOL-PLIST and CALL-ARGS."
  (let* ((tool-name (plist-get tool-plist :name))
         (async (plist-get tool-plist :async))
         (values (ellama-tools--tool-call-values async call-args))
         (source-info (ellama-tools--tool-output-source-info
                       tool-name values))
         (skip-dlp (and (eq (plist-get source-info :kind) 'file)
                        (ellama-tools--dlp-safe-read-file-p
                         (plist-get source-info :path))))
         (source-files
          (when (and ellama-tools-dlp-enabled (not skip-dlp))
            (pcase tool-name
              ("lines_range"
               (when-let* ((f (car values)))
                 (ellama-tools--dlp-output-source-files
                  (list (ellama-tools--resolve-read-file-name f)))))
              ("grep_in_file"
               (when-let* ((f (nth 1 values)))
                 (ellama-tools--dlp-output-source-files
                  (list (ellama-tools--resolve-read-file-name f)))))
              ("shell_command"
               (ellama-tools--shell-command-source-files (car values)))
              ("shell_process"
               (when (and (stringp (car values))
                          (equal (downcase (string-trim (car values))) "read")
                          (stringp (nth 1 values)))
                 (when-let* ((entry (gethash (nth 1 values)
                                             ellama-tools--processes))
                             ((ellama-tools--process-accessible-p
                               entry (ellama-tools--process-session-key)))
                             (cmd (plist-get entry :cmd)))
                   (let ((default-directory
                          (or (plist-get entry :directory) default-directory)))
                     (ellama-tools--shell-command-source-files cmd)))))
              (_ nil))))
         (pem-open-before
          (and ellama-tools-dlp-enabled
               (not skip-dlp)
               (equal tool-name "lines_range")
               (ellama-tools--file-unclosed-pem-before-line-p
                (car values) (nth 1 values)))))
    (list :source-info source-info
          :skip-dlp-output skip-dlp
          :source-files source-files
          :pem-open-before pem-open-before)))

(defun ellama-tools--parse-json-string-value (text)
  "Return decoded JSON string from TEXT, or nil when decode fails."
  (condition-case nil
      (let ((decoded (json-parse-string
                      text
                      :object-type 'alist
                      :array-type 'list
                      :null-object nil
                      :false-object nil)))
        (when (stringp decoded)
          decoded))
    (error nil)))

(defun ellama-tools--line-budget-truncate
    (text max-lines max-line-length)
  "Return line-budget truncation plist for TEXT.
MAX-LINES limits how many lines are kept.
MAX-LINE-LENGTH limits one line width in characters."
  (let* ((lines (unless (string-empty-p text)
                  (split-string text "\n" nil)))
         (lines (if (and lines (string-suffix-p "\n" text))
                    (butlast lines)
                  lines))
         (total-lines (length lines))
         (kept 0)
         (long-lines 0)
         (truncated-lines nil)
         (kept-lines nil))
    (dolist (line lines)
      (when (< kept max-lines)
        (if (> (length line) max-line-length)
            (let* ((suffix " ...[line truncated]")
                   (available (- max-line-length (length suffix)))
                   (prefix-len (if (> available 0) available 0))
                   (prefix (if (> prefix-len 0)
                               (substring line 0
                                          (min (length line) prefix-len))
                             ""))
                   (line*
                    (if (> max-line-length (length suffix))
                        (concat prefix suffix)
                      (substring suffix 0 max-line-length))))
              (push line* kept-lines)
              (setq long-lines (1+ long-lines))
              (setq truncated-lines t))
          (push line kept-lines))
        (setq kept (1+ kept))))
    (let ((dropped (max 0 (- total-lines kept))))
      (list :text (string-join (nreverse kept-lines) "\n")
            :truncated (or (> dropped 0) truncated-lines)
            :total-lines total-lines
            :dropped-lines dropped
            :long-lines long-lines))))

(defun ellama-tools--save-overflow-output-file (tool-name text)
  "Save overflowing TEXT for TOOL-NAME to a temp file and return its path."
  (let* ((safe-tool (replace-regexp-in-string
                     "[^[:alnum:]_-]" "-"
                     (or tool-name "tool")))
         (path (make-temp-file
                (format "ellama-%s-output-" safe-tool)
                nil
                ".txt")))
    (condition-case nil
        (progn
          (write-region text nil path nil 'silent)
          path)
      (error nil))))

(defun ellama-tools--output-truncation-next-range (truncation)
  "Return next line range plist for TRUNCATION."
  (let* ((total-lines (plist-get truncation :total-lines))
         (max-lines (max 0 ellama-tools-output-line-budget-max-lines))
         (window (max 1 max-lines))
         (from (if (> max-lines 0) (1+ max-lines) 1))
         (to (min total-lines (+ from window -1))))
    (when (<= from total-lines)
      (list :from from :to to))))

(defun ellama-tools--output-truncation-range-hint (path truncation)
  "Return concrete `lines_range' hint for PATH and TRUNCATION."
  (when-let* ((range (ellama-tools--output-truncation-next-range truncation)))
    (format
     "Next suggested tool call: `lines_range` with file_name=%S, from=%d, to=%d.\n"
     path
     (plist-get range :from)
     (plist-get range :to))))

(defun ellama-tools--file-line-count (path)
  "Return number of lines in file at PATH, or nil when unavailable."
  (when (stringp path)
    (condition-case nil
        (when (file-regular-p path)
          (with-temp-buffer
            (insert-file-contents-literally path)
            (count-lines (point-min) (point-max))))
      (file-error nil))))

(defun ellama-tools--output-truncation-notice
    (tool-name truncation source-info saved-path)
  "Return tool output truncation notice string.
TOOL-NAME identifies the tool.
TRUNCATION is a line-budget result plist.
SOURCE-INFO describes source path and kind when known.
SAVED-PATH is optional path to full saved output."
  (let* ((total-lines (plist-get truncation :total-lines))
         (dropped-lines (plist-get truncation :dropped-lines))
         (long-lines (plist-get truncation :long-lines))
         (snippet (plist-get truncation :text))
         (source-kind (plist-get source-info :kind))
         (source-path (plist-get source-info :path))
         (source-lines (and (eq source-kind 'file)
                            (ellama-tools--file-line-count source-path))))
    (concat
     "[ELLAMA OUTPUT TRUNCATED]\n"
     (format "Tool `%s` output exceeded line budget and was truncated.\n"
             tool-name)
     (format "Full output lines: %d.  Kept up to %d lines.\n"
             total-lines
             (max 0 ellama-tools-output-line-budget-max-lines))
     (when (> dropped-lines 0)
       (format "Dropped lines: %d.\n" dropped-lines))
     (when (> long-lines 0)
       (format
        (concat "Truncated long lines: %d (max %d chars per line).\n")
        long-lines
        (max 1 ellama-tools-output-line-budget-max-line-length)))
     (when source-path
       (format "Source %s: %s\n"
               (if (eq source-kind 'directory) "directory" "file")
               source-path))
     (when source-lines
       (format "Source file contains %d lines.\n" source-lines))
     (cond
      (saved-path
       (format
        (concat
         "Full output saved to: %s\n"
         "Saved output file contains %d lines.\n"
         "%s"
         "Use `grep_in_file` with file=%S and a specific search_string "
         "to search the saved output.\n")
        saved-path
        total-lines
        (or (ellama-tools--output-truncation-range-hint
             saved-path truncation)
            "")
        saved-path))
      ((and source-path (eq source-kind 'file))
       (format
        (concat
         "Use `lines_range` with file_name=%S and a range of at most %d lines%s, "
         "or `grep_in_file` with file=%S and a specific search_string.\n")
        source-path
        (max 0 ellama-tools-output-line-budget-max-lines)
        (if source-lines
            (format " within 1..%d" source-lines)
          "")
        source-path))
      ((and source-path (eq source-kind 'directory))
       (format
        (concat
         "Next suggested tool call: `grep` with dir=%S and a specific "
         "search_string, then `read_file` or `lines_range` on the target file.\n")
        source-path))
      (t
       (concat
        "Full output file was not saved.\n"
        "Next suggested action: rerun the tool with narrower arguments "
        "or use `grep` with a specific search_string.\n")))
     "\n--- BEGIN TRUNCATED OUTPUT ---\n"
     snippet
     "\n--- END TRUNCATED OUTPUT ---")))

(defun ellama-tools--apply-output-line-budget
    (tool-name text &optional output-context)
  "Apply per-output line budget for TOOL-NAME TEXT.
OUTPUT-CONTEXT may include source metadata under `:source-info'."
  (if (or (not ellama-tools-output-line-budget-enabled)
          (not (stringp text)))
      text
    (let* ((max-lines (max 0 ellama-tools-output-line-budget-max-lines))
           (max-line-length
            (max 1 ellama-tools-output-line-budget-max-line-length))
           (source-info (plist-get output-context :source-info))
           (text* (or (ellama-tools--parse-json-string-value text) text))
           (truncation (ellama-tools--line-budget-truncate
                        text* max-lines max-line-length)))
      (if (not (plist-get truncation :truncated))
          text
        (let* ((save-p (and ellama-tools-output-line-budget-save-overflow-file
                            (null source-info)))
               (saved-path (and save-p
                                (ellama-tools--save-overflow-output-file
                                 tool-name text*))))
          (when (fboundp 'ellama-tools-dlp--record-incident)
            (ellama-tools-dlp--record-incident
             (list :type 'output-budget-truncation
                   :timestamp (format-time-string "%FT%T%z")
                   :tool-name tool-name
                   :action 'truncate
                   :line-count (plist-get truncation :total-lines)
                   :dropped-lines (plist-get truncation :dropped-lines)
                   :long-lines (plist-get truncation :long-lines)
                   :saved-path saved-path)))
          (ellama-tools--output-truncation-notice
           tool-name truncation source-info saved-path))))))

(defun ellama-tools--dlp-allow-output-from-scan (scan text tool-name)
  "Return safe allowed output for SCAN on TEXT from TOOL-NAME.
When SCAN was truncated in enforce mode, drop the unscanned tail via
`ellama-tools-dlp--safe-truncated-redaction' or fail closed to block."
  (let* ((ctx (plist-get scan :context))
         (truncated (and (plistp ctx) (plist-get ctx :truncated))))
    (if (and truncated (eq ellama-tools-dlp-mode 'enforce))
        (or (ellama-tools-dlp--safe-truncated-redaction
             (or (plist-get scan :prepared-text) text)
             ctx
             nil)
            (plist-get (plist-get scan :verdict) :message)
            (format "DLP blocked output for tool %s (payload exceeded max scan size)"
                    tool-name))
      text)))

(defun ellama-tools--dlp-handle-output-string
    (tool-name text &optional tool-metadata output-context)
  "Scan output TEXT for TOOL-NAME and return filtered result.
TOOL-METADATA may provide identity fields for scan context.
OUTPUT-CONTEXT may provide `:pem-open-before' and `:source-files'."
  (let* ((pem-open
          (or (plist-get output-context :pem-open-before)
              (and (stringp text)
                   (> (length text) 0)
                   (get-text-property 0 ellama-tools--dlp-pem-open-before-property
                                      text))))
         (source-files (plist-get output-context :source-files))
         (effective-metadata
          (if (or pem-open source-files)
              (let ((meta (copy-sequence tool-metadata)))
                (when pem-open
                  (setq meta (plist-put meta :pem-open-before t)))
                (when source-files
                  (setq meta (plist-put meta :source-files source-files)))
                meta)
            tool-metadata))
         (scan (ellama-tools-dlp--scan-text
                text
                (ellama-tools--dlp-make-scan-context
                 'output tool-name nil effective-metadata)))
         (verdict (plist-get scan :verdict))
         (findings (plist-get scan :findings))
         (action (plist-get verdict :action)))
    (pcase action
      ('allow
       text)
      ((or 'warn 'warn-strong)
       (pcase ellama-tools-dlp-output-warn-behavior
         ('allow
          (ellama-tools--dlp-allow-output-from-scan scan text tool-name))
         ('redact
          (ellama-tools--dlp-redact-output-from-scan
           scan text tool-name))
         ('block
          (or (plist-get verdict :message)
              (format "DLP blocked output for tool %s" tool-name)))
         (_
          (pcase (ellama-tools--dlp-output-warn-choice
                  tool-name (plist-get verdict :message) text findings)
            ('allow
             (ellama-tools--dlp-allow-output-from-scan scan text tool-name))
            ('redact
             (ellama-tools--dlp-redact-output-from-scan
              scan text tool-name))
            (_
             (format "DLP warning denied output for tool %s" tool-name))))))
      ('block
       (or (plist-get verdict :message)
           (format "DLP blocked output for tool %s" tool-name)))
      ('redact
       (or (plist-get verdict :redacted-text)
           (plist-get verdict :message)
           (format "DLP blocked output for tool %s" tool-name)))
      (_
       text))))

(defun ellama-tools--skip-output-dlp-p (output-context)
  "Return non-nil when OUTPUT-CONTEXT should disable output DLP."
  (plist-get output-context :skip-dlp-output))

(defun ellama-tools--oversized-output-scan-window
    (text max-lines max-line-length lookahead-bytes lookahead-lines)
  "Extract a normalized scan window with lookahead from oversized TEXT.
Keep up to MAX-LINES lines (each capped to MAX-LINE-LENGTH + LOOKAHEAD-BYTES)
plus up to LOOKAHEAD-LINES / LOOKAHEAD-BYTES trailing lookahead lines so
secrets crossing line-budget boundaries are visible to DLP.
Return plist with `:window', `:total-lines', and `:budget-specs'."
  (let* ((len (length text))
         (pos 0)
         (line-idx 0)
         (max-kept-chars (+ max-line-length lookahead-bytes))
         (extra-bytes 0)
         (extra-lines 0)
         (window-lines nil)
         (budget-specs nil)
         (window-offset 0)
         (total-lines 0))
    (while (< pos len)
      (let* ((nl (string-search "\n" text pos))
             (line-end (or nl len))
             (raw-end (if (and (> line-end pos)
                               (eq (aref text (1- line-end)) ?\r))
                          (1- line-end)
                        line-end))
             (line-len (- raw-end pos)))
        (setq total-lines (1+ total-lines))
        (cond
         ((< line-idx max-lines)
          ;; Normalize up to twice max-kept-chars to absorb zero-width/NFKC
          ;; shrinkage without copying multi-megabyte single lines.
          (let* ((read-limit (* 2 max-kept-chars))
                 (raw-slice (substring text pos
                                       (if (> line-len read-limit)
                                           (+ pos read-limit)
                                         raw-end)))
                 (norm-line (ellama-tools-dlp--normalize-text raw-slice))
                 (norm-len (length norm-line))
                 (was-truncated (or (> line-len read-limit)
                                    (> norm-len max-line-length)))
                 (kept-line (if (> norm-len max-kept-chars)
                                (substring norm-line 0 max-kept-chars)
                              norm-line))
                 (kept-len (length kept-line))
                 (lstart window-offset)
                 (lcap (+ lstart (min kept-len max-line-length))))
            (push kept-line window-lines)
            (push (list :start lstart
                        :end (+ lstart kept-len)
                        :cap lcap
                        :truncated was-truncated)
                  budget-specs)
            (setq window-offset (+ lstart kept-len 1))))
         ((and (< extra-lines lookahead-lines)
               (< extra-bytes lookahead-bytes))
          (let* ((remaining-bytes (- lookahead-bytes extra-bytes))
                 (raw-slice (substring text pos
                                       (min raw-end (+ pos (* 2 remaining-bytes)))))
                 (norm-line (ellama-tools-dlp--normalize-text raw-slice))
                 (bounded (ellama-tools-dlp--string-prefix-bytes
                           norm-line remaining-bytes)))
            (when (> (length bounded) 0)
              (push bounded window-lines)
              (setq extra-bytes (+ extra-bytes (string-bytes bounded) 1)
                    extra-lines (1+ extra-lines))))))
        (setq line-idx (1+ line-idx)
              pos (if nl (1+ nl) len))))
    (list :window (string-join (nreverse window-lines) "\n")
          :total-lines total-lines
          :budget-specs (nreverse budget-specs))))

(defun ellama-tools--cap-budget-line-width (line max-line-length force-truncated)
  "Enforce MAX-LINE-LENGTH on LINE, adding a truncation suffix when needed.
When FORCE-TRUNCATED is non-nil, always append the truncation suffix even if
redaction shrank LINE below MAX-LINE-LENGTH."
  (let ((suffix " ...[line truncated]"))
    (cond
     ((> (length line) max-line-length)
      (let* ((available (- max-line-length (length suffix)))
             (prefix-len (if (> available 0) available 0))
             (prefix (if (> prefix-len 0)
                         (substring line 0 (min (length line) prefix-len))
                       "")))
        (if (> max-line-length (length suffix))
            (concat prefix suffix)
          (substring suffix 0 max-line-length))))
     (force-truncated
      (let ((combined (concat line suffix)))
        (if (<= (length combined) max-line-length)
            combined
          (ellama-tools--cap-budget-line-width combined max-line-length nil))))
     (t line))))

(defun ellama-tools--render-budget-from-scan-window
    (scan-window budget-specs findings max-line-length)
  "Render only the pre-lookahead budget lines from SCAN-WINDOW.
BUDGET-SPECS describe the original lines before lookahead.  FINDINGS are
redacted strictly within each line's pre-lookahead cap (up to
MAX-LINE-LENGTH) so lookahead bytes can never be pulled into the output
even when redaction shrinks text."
  (let* ((merged (when findings
                   (ellama-tools-dlp--merge-redaction-spans
                    findings (length scan-window))))
         (rendered-lines nil)
         (long-lines 0))
    (dolist (spec budget-specs)
      (let* ((lstart (plist-get spec :start))
             (lcap (plist-get spec :cap))
             (orig-truncated (plist-get spec :truncated))
             (fully-interior
              (cl-some (lambda (span)
                         (and (< (plist-get span :start) lstart)
                              (>= (plist-get span :end) lcap)))
                       merged)))
        (unless fully-interior
          (let ((cursor lstart)
                (parts nil))
            (dolist (span merged)
              (let ((s (plist-get span :start))
                    (e (plist-get span :end))
                    (rid (plist-get span :rule-id)))
                (when (and (< s lcap) (> e lstart))
                  (if (< s lstart)
                      (setq cursor (max cursor (min e lcap)))
                    (when (> s cursor)
                      (push (substring scan-window cursor s) parts))
                    (push (ellama-tools-dlp--redaction-placeholder rid) parts)
                    (setq cursor (max cursor (min e lcap)))))))
            (when (< cursor lcap)
              (push (substring scan-window cursor lcap) parts))
            (let* ((line-str (apply #'concat (nreverse parts)))
                   (needs-cap (or orig-truncated
                                  (> (length line-str) max-line-length))))
              (when needs-cap
                (setq long-lines (1+ long-lines)
                      line-str (ellama-tools--cap-budget-line-width
                                line-str max-line-length orig-truncated)))
              (push line-str rendered-lines))))))
    (list :text (string-join (nreverse rendered-lines) "\n")
          :long-lines long-lines)))

(defun ellama-tools--postprocess-oversized-output-with-budget
    (tool-name text output-context tool-metadata)
  "Filter oversized output TEXT for TOOL-NAME using budget window plus lookahead.
Return filtered notice string, or nil to fall back to core DLP truncation when
the scan window itself exceeds `ellama-tools-dlp-max-scan-size'."
  (let* ((max-lines (max 0 ellama-tools-output-line-budget-max-lines))
         (max-line-length
          (max 1 ellama-tools-output-line-budget-max-line-length))
         (lookahead-bytes ellama-tools-dlp--truncation-guard-margin)
         (lookahead-lines 64)
         (pem-open (and (> (length text) 0)
                        (get-text-property 0 ellama-tools--dlp-pem-open-before-property
                                           text)))
         (text* (or (ellama-tools--parse-json-string-value text) text))
         (win-info (ellama-tools--oversized-output-scan-window
                    text* max-lines max-line-length
                    lookahead-bytes lookahead-lines))
         (scan-window (plist-get win-info :window))
         (total-lines (plist-get win-info :total-lines))
         (budget-specs (plist-get win-info :budget-specs)))
    (when (<= (string-bytes scan-window) ellama-tools-dlp-max-scan-size)
      (let* ((effective-ctx
              (if pem-open
                  (plist-put (copy-sequence output-context) :pem-open-before t)
                output-context))
             (source-info (plist-get effective-ctx :source-info))
             (scan-meta
              (let ((meta (copy-sequence tool-metadata)))
                (when (plist-get effective-ctx :pem-open-before)
                  (setq meta (plist-put meta :pem-open-before t)))
                (when (plist-get effective-ctx :source-files)
                  (setq meta (plist-put meta :source-files
                                        (plist-get effective-ctx :source-files))))
                meta))
             (scan (let ((ellama-tools-dlp--disable-json-ast t))
                     (ellama-tools-dlp--scan-text
                      scan-window
                      (ellama-tools--dlp-make-scan-context
                       'output tool-name nil scan-meta))))
             (prepared-window (or (plist-get scan :prepared-text) scan-window))
             (verdict (plist-get scan :verdict))
             (findings (plist-get scan :findings))
             (action (plist-get verdict :action))
             (policy-source (plist-get verdict :policy-source))
             (blocked-msg nil)
             (use-redaction nil))
        (pcase action
          ('allow
           (setq use-redaction nil))
          ('block
           (setq blocked-msg
                 (or (plist-get verdict :message)
                     (format "DLP blocked output for tool %s" tool-name))))
          ('redact
           (if (stringp (plist-get verdict :redacted-text))
               (setq use-redaction t)
             (setq blocked-msg
                   (or (plist-get verdict :message)
                       (format "DLP blocked output for tool %s" tool-name)))))
          ((or 'warn 'warn-strong)
           (pcase ellama-tools-dlp-output-warn-behavior
             ('allow
              (setq use-redaction nil))
             ('redact
              (if findings
                  (setq use-redaction t)
                (setq blocked-msg
                      (or (plist-get verdict :message)
                          (format "DLP blocked output for tool %s" tool-name)))))
             ('block
              (setq blocked-msg
                    (or (plist-get verdict :message)
                        (format "DLP blocked output for tool %s" tool-name))))
             (_
              (pcase (ellama-tools--dlp-output-warn-choice
                      tool-name (plist-get verdict :message)
                      scan-window findings)
                ('allow
                 (setq use-redaction nil))
                ('redact
                 (if findings
                     (setq use-redaction t)
                   (setq blocked-msg
                         (or (plist-get verdict :message)
                             (format "DLP blocked output for tool %s" tool-name)))))
                (_
                 (setq blocked-msg
                       (format "DLP warning denied output for tool %s"
                               tool-name)))))))
          (_
           (setq use-redaction nil)))
        (when (and (not blocked-msg)
                   (/= (length prepared-window) (length scan-window)))
          ;; Fail closed if normalization shifted offsets against budget-specs.
          (setq blocked-msg
                (or (plist-get verdict :message)
                    (format "DLP blocked output for tool %s" tool-name))))
        (if blocked-msg
            blocked-msg
          (let* ((rendered
                  (ellama-tools--render-budget-from-scan-window
                   scan-window budget-specs
                   (when use-redaction findings)
                   max-line-length))
                 (rendered-text (plist-get rendered :text))
                 (long-lines (plist-get rendered :long-lines)))
            ;; When Stage-2 decision sieve rewrote the window, re-verify strictly
            ;; on the lookahead-free budget text so sieve edits cannot pull
            ;; lookahead bytes into the output.
            (when (eq policy-source 'decision-sieve-redact)
              (let* ((ellama-tools-dlp-log-targets nil)
                     (recheck (ellama-tools-dlp--scan-text
                               rendered-text
                               (ellama-tools--dlp-make-scan-context
                                'output tool-name nil scan-meta)))
                     (rv (plist-get recheck :verdict)))
                (pcase (plist-get rv :action)
                  ('allow
                   nil)
                  ('redact
                   (if-let* ((rtext (plist-get rv :redacted-text)))
                       (let* ((suffix " ...[line truncated]")
                              (rlines (split-string rtext "\n"))
                              (capped
                               (mapcar
                                (lambda (l)
                                  (if (> (length l) max-line-length)
                                      (let ((base (if (string-suffix-p suffix l)
                                                      (substring l 0 (- (length l)
                                                                        (length suffix)))
                                                    l)))
                                        (ellama-tools--cap-budget-line-width
                                         base max-line-length t))
                                    l))
                                rlines)))
                         (setq rendered-text (string-join capped "\n")
                               long-lines
                               (cl-count-if
                                (lambda (l) (string-suffix-p suffix l))
                                capped)))
                     (setq blocked-msg
                           (or (plist-get rv :message)
                               (format "DLP blocked output for tool %s"
                                       tool-name)))))
                  (_
                   (setq blocked-msg
                         (or (plist-get rv :message)
                             (format "DLP blocked output for tool %s"
                                     tool-name)))))))
            (if blocked-msg
                blocked-msg
              (let* ((kept (min max-lines total-lines))
                     (dropped (max 0 (- total-lines kept)))
                     (adjusted
                      (list :text rendered-text
                            :truncated t
                            :total-lines total-lines
                            :dropped-lines dropped
                            :long-lines long-lines)))
                (when (fboundp 'ellama-tools-dlp--record-incident)
                  (ellama-tools-dlp--record-incident
                   (list :type 'output-budget-truncation
                         :timestamp (format-time-string "%FT%T%z")
                         :tool-name tool-name
                         :action 'truncate
                         :line-count total-lines
                         :dropped-lines dropped
                         :long-lines long-lines
                         :saved-path nil)))
                (concat
                 (ellama-tools--output-truncation-notice
                  tool-name adjusted source-info nil)
                 "\n[DLP: unscanned remainder omitted; raw overflow file was not saved because output exceeded max scan size.]")))))))))

(defun ellama-tools--postprocess-output-string
    (tool-name text &optional output-context tool-metadata)
  "Apply output guard and DLP filtering for TOOL-NAME TEXT.
Use OUTPUT-CONTEXT to control budget notices and overflow metadata.
TOOL-METADATA may provide tool identity details for DLP scans."
  (if (and ellama-tools-dlp-enabled
           (eq ellama-tools-dlp-mode 'enforce)
           (not (ellama-tools--skip-output-dlp-p output-context))
           ellama-tools-output-line-budget-enabled
           (stringp text)
           (> (string-bytes text) ellama-tools-dlp-max-scan-size))
      (or (ellama-tools--postprocess-oversized-output-with-budget
           tool-name text output-context tool-metadata)
          (let ((dlp-filtered (ellama-tools--dlp-handle-output-string
                               tool-name text tool-metadata output-context))
                (ellama-tools-output-line-budget-save-overflow-file nil))
            (ellama-tools--apply-output-line-budget
             tool-name dlp-filtered output-context)))
    (let ((dlp-filtered (if (and ellama-tools-dlp-enabled
                                 (not (ellama-tools--skip-output-dlp-p
                                       output-context)))
                            (ellama-tools--dlp-handle-output-string
                             tool-name text tool-metadata output-context)
                          text)))
      (ellama-tools--apply-output-line-budget
       tool-name dlp-filtered output-context))))

(defun ellama-tools--make-output-section
    (kind text &optional scan-output output-context)
  "Return output section plist with KIND and TEXT.
SCAN-OUTPUT controls whether DLP scan is applied to the section.
OUTPUT-CONTEXT controls line-budget source notices."
  (list :kind kind
        :text text
        :scan-output scan-output
        :output-context output-context))

(defun ellama-tools--sectioned-output (sections)
  "Return a string containing independently processed SECTIONS.
SECTIONS are stored as a text property for the output wrapper."
  (let* ((texts (delq nil
                      (mapcar (lambda (section)
                                (let ((text (plist-get section :text)))
                                  (and (stringp text)
                                       (not (string-empty-p text))
                                       text)))
                              sections)))
         (text (string-join texts "\n\n")))
    (when (> (length text) 0)
      (put-text-property
       0 (length text) ellama-tools--output-sections-property sections text))
    text))

(defun ellama-tools--output-sections (text)
  "Return output sections stored on TEXT, or nil."
  (and (stringp text)
       (> (length text) 0)
       (get-text-property 0 ellama-tools--output-sections-property text)))

(defun ellama-tools--postprocess-output-section
    (tool-name section &optional tool-metadata)
  "Apply output guards to SECTION for TOOL-NAME.
TOOL-METADATA may provide tool identity details for DLP scans."
  (let* ((kind (or (plist-get section :kind) 'section))
         (text (or (plist-get section :text) ""))
         (scan-output (plist-get section :scan-output))
         (output-context (plist-get section :output-context))
         (section-tool-name (format "%s/%s" tool-name kind))
         (effective-context
          (if scan-output
              output-context
            (plist-put (copy-sequence output-context) :skip-dlp-output t))))
    (ellama-tools--postprocess-output-string
     section-tool-name text effective-context tool-metadata)))

(defun ellama-tools--postprocess-output-sections
    (tool-name sections &optional tool-metadata)
  "Apply output guards to SECTIONS for TOOL-NAME independently."
  (string-join
   (mapcar (lambda (section)
             (ellama-tools--postprocess-output-section
              tool-name section tool-metadata))
           sections)
   "\n\n"))

(defun ellama-tools--postprocess-output-result
    (tool-name result &optional output-context tool-metadata)
  "Apply output guards to RESULT for TOOL-NAME.
Sectioned strings are processed section by section.  Plain strings keep the
historical single-budget behavior."
  (if-let* ((sections (ellama-tools--output-sections result)))
      (ellama-tools--postprocess-output-sections
       tool-name sections tool-metadata)
    (ellama-tools--postprocess-output-string
     tool-name result output-context tool-metadata)))

(defconst ellama-tools--dlp-input-max-walk-depth 24
  "Maximum nested depth traversed when scanning structured tool inputs.")

(defconst ellama-tools--dlp-input-max-walk-nodes 2000
  "Maximum composite/string nodes traversed in one structured input scan.")

(defun ellama-tools--dlp-arg-path-key-name (key)
  "Return path segment name for KEY, or nil when KEY is unsupported."
  (cond
   ((keywordp key)
    (substring (symbol-name key) 1))
   ((symbolp key)
    (symbol-name key))
   ((stringp key)
    key)
   ((numberp key)
    (format "%s" key))
   (t
    nil)))

(defun ellama-tools--dlp-arg-path-append (path child)
  "Return PATH with CHILD segment appended.
CHILD may be a string key segment or an integer index."
  (cond
   ((integerp child)
    (format "%s[%d]" path child))
   ((and (stringp child) (> (length child) 0))
    (format "%s.%s" path child))
   ((stringp child)
    (format "%s.?" path))
   (t
    path)))

(defun ellama-tools--dlp-proper-list-length (value)
  "Return proper list length for VALUE, or nil for dotted/circular lists."
  (and (listp value)
       (condition-case nil
           (length value)
         (error nil))))

(defun ellama-tools--dlp-plist-like-p (value)
  "Return non-nil when VALUE look like a plist with symbol keys."
  (let ((len (ellama-tools--dlp-proper-list-length value))
        (rest value)
        ok)
    (setq ok (and len (zerop (% len 2))))
    (while (and ok rest)
      (let ((key (car rest)))
        (unless (and (symbolp key) key)
          (setq ok nil)))
      (setq rest (cddr rest)))
    ok))

(defun ellama-tools--dlp-alist-like-p (value)
  "Return non-nil when VALUE look like an alist."
  (let ((len (ellama-tools--dlp-proper-list-length value))
        (ok t))
    (when len
      (dolist (entry value)
        (let ((key (and (consp entry) (car entry))))
          (unless (and (consp entry)
                       (or (symbolp key)
                           (stringp key)
                           (numberp key)))
            (setq ok nil)))))
    (and len ok)))

(defun ellama-tools--dlp-alist-entry-value (entry)
  "Return logical value payload for alist ENTRY."
  (if (and (consp (cdr entry))
           (null (cddr entry)))
      (cadr entry)
    (cdr entry)))

(defun ellama-tools--dlp-walk-object-member
    (key value path index callback seen node-count depth)
  "Scan KEY and VALUE of the object at PATH using CALLBACK.
INDEX identifies the member when the key is sensitive or unsupported.
Pass SEEN, NODE-COUNT and DEPTH to the input walker."
  (let* ((key-name (unless (and (stringp key)
                                (or (text-properties-at 0 key)
                                    (next-property-change 0 key)))
                     (ellama-tools--dlp-arg-path-key-name key)))
         (member-path (ellama-tools--dlp-arg-path-append path index))
         (sensitive (if key-name
                        (ellama-tools--dlp-walk-strings-1
                         (if (symbolp key) (symbol-name key) key-name)
                         (concat member-path ".key") callback seen node-count depth t)
                      ;; The decision serializer would include the whole key.
                      (aset node-count 1 t)))
         (value-path (if sensitive
                         (concat member-path ".value")
                       (ellama-tools--dlp-arg-path-append path key-name))))
    (ellama-tools--dlp-walk-strings-1 value value-path callback seen node-count depth)))

(defun ellama-tools--dlp-walk-strings-1
    (node path callback seen node-count depth &optional key)
  "Walk NODE and call CALLBACK for each string leaf at PATH.
Pass KEY to CALLBACK when NODE is an object key.
SEEN tracks composite objects to avoid cycles.  NODE-COUNT holds the number
of visited nodes and a flag for incomplete scans.  DEPTH is the nesting depth."
  (if (or (> depth ellama-tools--dlp-input-max-walk-depth)
          (>= (aref node-count 0) ellama-tools--dlp-input-max-walk-nodes))
      (aset node-count 1 t)
    (aset node-count 0 (1+ (aref node-count 0)))
    (cond
     ((stringp node)
      (funcall callback node path key))
     ((consp node)
      (unless (gethash node seen)
        (puthash node t seen)
        (cond
         ((ellama-tools--dlp-plist-like-p node)
          (let ((rest node)
                (pair-index 0))
            (while rest
              (ellama-tools--dlp-walk-object-member
               (car rest) (cadr rest) path pair-index callback seen node-count (1+ depth))
              (setq rest (cddr rest))
              (setq pair-index (1+ pair-index)))))
         ((ellama-tools--dlp-alist-like-p node)
          (let ((entry-index 0))
            (dolist (entry node)
              (ellama-tools--dlp-walk-object-member
               (car entry) (ellama-tools--dlp-alist-entry-value entry)
               path entry-index callback seen node-count (1+ depth))
              (setq entry-index (1+ entry-index)))))
         ((ellama-tools--dlp-proper-list-length node)
          (let ((index 0))
            (dolist (item node)
              (ellama-tools--dlp-walk-strings-1
               item
               (ellama-tools--dlp-arg-path-append path index)
               callback seen node-count (1+ depth))
              (setq index (1+ index)))))
         (t
          (ellama-tools--dlp-walk-strings-1
           (car node)
           (ellama-tools--dlp-arg-path-append path "car")
           callback seen node-count (1+ depth))
          (ellama-tools--dlp-walk-strings-1
           (cdr node)
           (ellama-tools--dlp-arg-path-append path "cdr")
           callback seen node-count (1+ depth))))))
     ((vectorp node)
      (unless (gethash node seen)
        (puthash node t seen)
        (dotimes (index (length node))
          (ellama-tools--dlp-walk-strings-1
           (aref node index)
           (ellama-tools--dlp-arg-path-append path index)
           callback seen node-count (1+ depth)))))
     ((hash-table-p node)
      (unless (gethash node seen)
        (puthash node t seen)
        (let ((entry-index 0))
          (maphash
           (lambda (key item)
             (ellama-tools--dlp-walk-object-member
              key item path entry-index callback seen node-count (1+ depth))
             (setq entry-index (1+ entry-index)))
           node))))
     (t
      nil))))

(defun ellama-tools--dlp-walk-strings (value root-path callback)
  "Call CALLBACK for each string and object key in VALUE using ROOT-PATH.
CALLBACK receives `(TEXT PATH KEY)' and returns non-nil for a sensitive key.
Return non-nil when the traversal is incomplete."
  (let ((node-count (vector 0 nil)))
    (ellama-tools--dlp-walk-strings-1
     value root-path callback
     (make-hash-table :test 'eq)
     node-count
     0)
    (aref node-count 1)))

(defun ellama-tools--posix-shell-p ()
  "Return non-nil for a supported local POSIX shell invoked with `-c'."
  (and (not (file-remote-p default-directory))
       (equal shell-command-switch "-c")
       (member shell-file-name '("/bin/sh" "/bin/bash" "/bin/dash"
                                 "/bin/zsh" "/bin/ksh" "/usr/bin/bash"
                                 "/usr/bin/dash" "/usr/bin/zsh"))))

(defconst ellama-tools--shell-output-print-prefix
  "\\$(\\(?:/bin/\\|/usr/bin/\\)?\\(?:echo\\|printf[ \t]+\\(?:%s\\|'%s'\\|\"%s\"\\)\\)[ \t]+"
  "Start of a literal printing substitution in an output path.")

(defconst ellama-tools--shell-output-echo-operand
  "[a-zA-Z0-9_./][a-zA-Z0-9_./-]*"
  "A single path word in an echo substitution, excluding options.")

(defun ellama-tools--shell-output-path (word)
  "Resolve a supported output path in WORD without running the shell."
  (let* ((word (if (string-match "\\`\"\\([a-zA-Z0-9_./ -]+\\)\"\\([a-zA-Z0-9_./-]+\\)\\'" word)
                   (concat (match-string 1 word) (match-string 2 word))
                 word))
         (quoted (string-prefix-p "\"" word))
         (text (if (or quoted (string-prefix-p "'" word))
                   (substring word 1 -1)
                 word))
         (identifier "[a-zA-Z_][a-zA-Z0-9_]*")
         (literal "\\`[a-zA-Z0-9_./ -]+\\'")
         chosen)
    (when quoted
      ;; Keep the first nonempty variable while checking each default.
      (let ((start 0)
            (end (length text))
            (default (concat "\\${\\(" identifier "\\):-")))
        (while (and (< start end)
                    (eq (aref text (1- end)) ?})
                    (string-match default text start)
                    (= (match-beginning 0) start)
                    (< (match-end 0) end))
          (let ((value (getenv (match-string 1 text))))
            (when (and (not chosen) value (not (string-empty-p value)))
              (setq chosen value))
            (setq start (match-end 0)
                  end (1- end))))
        (setq text (substring text start end))))
    (cond
     ((string-match-p literal text)
      (or chosen text))
     ((and quoted
           (string-match (concat "\\`\\$\\(?:{\\(" identifier
                                 "\\)}\\|\\(" identifier "\\)\\)\\'")
                         text))
      (or chosen (getenv (or (match-string 1 text) (match-string 2 text)))))
     ((and quoted (ellama-tools--posix-shell-p)
           (string-match (concat "\\`" ellama-tools--shell-output-print-prefix
                                 "\\(" ellama-tools--shell-output-echo-operand
                                 "\\))\\'") text))
      ;; A single literal operand determines the likely output path.  Use
      ;; it only when checking for existing bytes that may be lost.
      (or chosen (match-string 1 text))))))

(defun ellama-tools--shell-literal-shape (command)
  "Recognize supported non-mutating shapes in a complete shell COMMAND."
  (when (and (stringp command)
             (<= (string-bytes command) ellama-tools-dlp-max-scan-size)
             (ellama-tools--posix-shell-p))
    (let* ((case-fold-search nil)
           (word (concat "\\(?:[a-zA-Z0-9_./%:+,=-]+\\|'[^'\r\n\0]*'\\|"
                         "\"[^\"$`!\\\r\n\0]*\"\\)"))
           (words (concat "\\(?:[ \t]+" word "\\)*"))
           (program "\\(?:/bin/\\|/usr/bin/\\)?")
           (format (regexp-opt '("%s" "'%s'" "\"%s\"" "'%s\\n'" "\"%s\\n\""))))
      (cond
       ((string-match-p
         (concat "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)"
                 "\\(?:echo\\|printf[ \t]+" format "\\)" words "[ \t]*\\'") command)
        'trusted-printer)
       ((string-match-p
         (concat "\\`[ \t]*" program "\\(?:echo\\|printf[ \t]+" format
                 "\\)" words "[ \t]*\\'")
         command)
        'printer)
       ((string-match-p
         (concat "\\`[ \t]*\\(?:true[ \t]*&&[ \t]*\\)*"
                 "\\(?:false[ \t]*&&\\|true[ \t]*||\\)[ \t]*"
                 word words "\\(?:[ \t]*>[ \t]*" word "\\)?[ \t]*\\'")
         command)
        'skipped)
       ((string-match-p
         (concat "\\`[ \t]*" program "git[ \t]+clean[ \t]+"
                 "\\(?:--dry-run\\|-[dfxX]*n[dfxX]*\\)[ \t]*\\'")
         command)
        'dry-run)
       ((string-match-p
         (concat "\\`[ \t]*" program "rm\\(?:[ \t]+#[^\r\n\0]*\\)?[ \t]*\\'")
         command)
        'no-operands)
       ((and (string-match-p "\\`[ \t]*:[ \t]*>[ \t]*/dev/null[ \t]*\\'" command)
             (eq (aref (or (condition-case nil
                               (file-attribute-modes (file-attributes "/dev/null"))
                             (error nil))
                           " ")
                       0)
                 ?c))
        'null-output)))))

(defun ellama-tools--literal-git-push-p (command)
  "Recognize a complete, literal Git push in COMMAND."
  (and (stringp command)
       (<= (string-bytes command) ellama-tools-dlp-max-scan-size)
       (ellama-tools--posix-shell-p)
       (let ((case-fold-search nil))
         (string-match-p
          (concat "\\`[ \t]*\\(?:command[ \t]+\\|/usr/bin/\\|/bin/\\)?git[ \t]+push"
                  "\\(?:[ \t]+\\(?:--force-with-lease\\|--force\\|--set-upstream\\|-f\\|-u\\)\\)*"
                  "\\(?:[ \t]+[a-zA-Z0-9_./+:][a-zA-Z0-9_./:+@-]*\\)*[ \t]*\\'")
          command))))

(defun ellama-tools--shell-local-output-file (word &optional operand directory)
  "Resolve WORD as a local shell output path.
When OPERAND is non-nil, reject options.  DIRECTORY permits a trailing slash."
  (when-let* ((word)
              (path (ellama-tools--shell-output-path word))
              ((string-match-p "\\`[a-zA-Z0-9_./ -]+\\'" path))
              ((not (and operand (string-prefix-p "-" path))))
              ((or directory (not (string-suffix-p "/" path))))
              ((not (member ".." (split-string path "/" t)))))
    (expand-file-name path)))

(defun ellama-tools--nonempty-shell-output-p (file)
  "Return non-nil if FILE is a readable local regular file with data."
  (and file
       (not (ellama-tools--tool-check-file-access file 'read))
       (file-regular-p file)
       (> (file-attribute-size (file-attributes (file-truename file))) 0)))

(defun ellama-tools--shell-readable-input-p (word)
  "Check that literal WORD names a readable local file or the null device."
  (when-let* (((not (string-match-p "[$`]" word)))
              (file (ellama-tools--shell-local-output-file word t))
              ((not (ellama-tools--tool-check-file-access file 'read)))
              ((file-readable-p file)))
    (or (file-regular-p file)
        (when-let* (((equal file "/dev/null"))
                    (attributes (file-attributes file)))
          (string-prefix-p "c" (file-attribute-modes attributes))))))

(defun ellama-tools--shell-copy-destination (source output)
  "Resolve OUTPUT to the path that cp would write for SOURCE."
  (if (file-directory-p output)
      (expand-file-name (file-name-nondirectory source) (file-name-as-directory output))
    output))

(defun ellama-tools--shell-copy-overwrites-p (directory created source output)
  "Check if a simple cp can clobber OUTPUT with SOURCE.
CREATED is a path written by a preceding printer, possibly under DIRECTORY."
  (when (and source output (not (ellama-tools--tool-check-file-access output 'read)))
    (let ((destination (ellama-tools--shell-copy-destination source output)))
      (and (not (equal source destination))
           (ellama-tools--nonempty-shell-output-p destination)
           (not (ellama-tools--tool-check-file-access destination 'write))
           (not (ellama-tools--tool-check-file-access source 'read))
           (if (file-exists-p source)
               (and (file-regular-p source)
                    (file-readable-p source)
                    (not (file-equal-p source destination)))
             (and (equal source created)
                  (not (file-symlink-p source))
                  (not (ellama-tools--tool-check-file-access source 'write))
                  (or (file-writable-p source)
                      (and (equal directory (directory-file-name (file-name-directory source)))
                           (not (file-symlink-p directory))
                           (not (file-exists-p directory))
                           (not (ellama-tools--tool-check-file-access directory 'write))
                           (file-writable-p directory)))))))))

(defun ellama-tools--shell-output-redirections (text target &optional plain checked-input)
  "Parse a trailing sequence of output redirections in TEXT using TARGET.
When PLAIN is non-nil, accept only literal stdout output redirections.
When CHECKED-INPUT is non-nil, also accept readable local input operands.
Return (t . OUTPUTS) with (MODE . OPERAND) pairs, or nil on unsupported syntax."
  (let ((pattern (concat "[ \t]*" (unless plain "[0-9]?")
                         "\\(?:\\(>>\\|>|?\\)[ \t]*\\(" target "\\)"
                         (unless plain
                           (concat "\\|>&[ \t]*[0-9-]\\|<[ \t]*\\("
                                   (if checked-input target "/dev/null") "\\)"))
                         "\\)"))
        (position 0)
        paths invalid-input)
    (while (and (string-match pattern text position) (= (match-beginning 0) position))
      (setq position (match-end 0))
      (if (match-beginning 3)
          (unless (ellama-tools--shell-readable-input-p (match-string 3 text))
            (setq invalid-input t))
        (when-let* ((operator (match-string 1 text)))
          (push (cons (if (equal operator ">>") "append" "truncate")
                      (match-string 2 text)) paths))))
    (when (and (not invalid-input)
               (string-match-p "\\`[ \t]*\\'" (substring text position)))
      (cons t (nreverse paths)))))

(defconst ellama-tools--shell-output-target-pattern
  (concat "\\(?:[a-zA-Z0-9_./-]+"
          "\\|'[a-zA-Z0-9_./ -]+'"
          "\\|\"[a-zA-Z0-9_./ -]+\"[a-zA-Z0-9_./-]+"
          "\\|\"\\(?:[a-zA-Z0-9_./ ${}:-]+\\|"
          ellama-tools--shell-output-print-prefix
          ellama-tools--shell-output-echo-operand ")\\)\"\\)")
  "An output operand with syntax supported by the local file resolver.")

(defun ellama-tools--shell-literal-heredoc-head (command)
  "Return the prefix of COMMAND before a single quoted here-document."
  (when (string-match
         "\\`\\([^\n\r]+?\\)[ \t]*<<[ \t]*'\\([A-Za-z_][A-Za-z_0-9]*\\)'[ \t]*\n"
         command)
    (let ((head (match-string 1 command))
          (delimiter (match-string 2 command))
          (start (match-end 0)))
      (when (and (string-match (concat "^" delimiter "\n?\\'") command start)
                 (not (string-match-p (concat "^" delimiter "$")
                                      (substring command start (match-beginning 0)))))
        head))))

(defun ellama-tools--shell-named-outputs (stage target)
  "Return literal output operands for a pipeline STAGE using TARGET."
  (cond
   ((string-match
     (concat "\\`\\(?:/bin/\\|/usr/bin/\\)?tee\\(?:[ \t]+\\(-a\\)\\)?"
             "\\(?:[ \t]+--\\)?[ \t]+\\(" target "\\(?:[ \t]+" target "\\)*\\)[ \t]*\\'")
     stage)
    (let ((mode (if (match-beginning 1) "append" "truncate"))
          (operands (match-string 2 stage))
          (position 0) outputs)
      (while (string-match target operands position)
        (setq position (match-end 0))
        (push (cons mode (match-string 0 operands)) outputs))
      ;; Other options may change the meaning of the remaining arguments.
      (unless (seq-some (lambda (output)
                          (not (ellama-tools--shell-local-output-file (cdr output) t)))
                        outputs)
        (nreverse outputs))))
   ((string-match (concat "\\`\\(?:/bin/\\|/usr/bin/\\)?sort[ \t]+-o[ \t]+\\(" target
                          "\\)\\(?:[ \t]\\|\\'\\)") stage)
    (list (cons "replace_on_success" (match-string 1 stage))))))

(defun ellama-tools--shell-simple-output-operands (command)
  "Collect output operands of a literal leaf or a group in COMMAND."
  (let* ((target ellama-tools--shell-output-target-pattern)
         (word "\\(?:[a-zA-Z0-9_./%:+,=-]+\\|'[^'\n\r\0]*'\\|\"[^\"$`!\\\n\r\0]*\"\\)")
         (simple (concat "[a-zA-Z0-9_./:-]+\\(?:[ \t]+" word "\\)*"))
         (list (concat simple "\\(?:[ \t]*;[ \t]*" simple "\\)*"))
         (stage (concat "\\(?:" simple "\\|([ \t]*" list "[ \t]*)"
                        "\\|{[ \t]+" list "[ \t]*;[ \t]+}\\)"))
         (command (or (ellama-tools--shell-literal-heredoc-head command) command)))
    (when (string-match
           (concat "\\`[ \t]*\\(" stage "\\)"
                   "\\([ \t]*\\(?:[0-9]?[<>][^\r\n\0]*\\)?\\)\\'") command)
      (let* ((last (match-string 1 command))
             (redirects (ellama-tools--shell-output-redirections (match-string 2 command) target)))
        (when redirects
          (cons t (append (ellama-tools--shell-named-outputs last target) (cdr redirects))))))))

(defun ellama-tools--shell-pipeline-stages (command &optional lists)
  "Split COMMAND at outer pipeline operators, preserving groups and quotes.
When LISTS is non-nil, also split supported lists.  With `classify',
prefix the stages with `ordered' for ; and &&, or `mixed' otherwise.
With `operators', return (STAGE . FOLLOWING-OPERATOR) pairs."
  (let ((start 0) (position 0) (order 'ordered) closing stages invalid)
    (while (and (not invalid) (< position (length command)))
      (let ((char (aref command position)))
        (pcase char
          ((or ?\' ?\")
           (if (string-match (if (eq char ?\') "'[^'\r\n]*'" "\"[^\"\\\r\n]*\"") command position)
               (if (= (match-beginning 0) position)
                   (setq position (1- (match-end 0)))
                 (setq invalid t))
             (setq invalid t)))
          (?\( (push ?\) closing))
          (?{ (push ?} closing))
          ((or ?\) ?}) (unless (eq char (pop closing)) (setq invalid t)))
          ((or ?| ?& ?\;)
           (when (and (not closing)
                      (or lists (eq char ?|))
                      (not (memq (and (> position 0) (aref command (1- position)))
                                 '(?> ?<))))
             (let ((next (and (< (1+ position) (length command)) (aref command (1+ position)))))
               (when (eq char ?|) (setq order 'mixed))
               (cond
                ((and lists (memq char '(?| ?&)) (eq next char))
                 (push (if (eq lists 'operators)
                           (cons (substring command start position)
                                 (substring command position (+ position 2)))
                         (substring command start position))
                       stages)
                 (cl-incf position)
                 (setq start (1+ position)))
                ((or (eq char ?&) (memq next '(?| ?& ?\;)))
                 (setq invalid t))
                (t
                 (push (if (eq lists 'operators)
                           (cons (substring command start position) (char-to-string char))
                         (substring command start position))
                       stages)
                 (setq start (1+ position))))))))
        (setq position (1+ position))))
    (when (and stages (not invalid) (not closing))
      (let ((stages (nreverse (cons (if (eq lists 'operators)
                                        (list (substring command start))
                                      (substring command start))
                                    stages))))
        (if (eq lists 'classify) (cons order stages) stages)))))

(defun ellama-tools--shell-literal-list-stage (stage depth)
  "Describe the status and effect of literal STAGE, or return nil.
DEPTH bounds analysis of nested parenthesized and brace groups."
  (let ((stage (string-trim stage "[ \t]+" "[ \t]+")))
    (cond
     ((member stage '("true" ":")) '(success))
     ((equal stage "false") '(failure))
     ((string-match-p "\\`git[ \t]+status\\(?:[ \t]+--short\\|[ \t]+--porcelain\\)?\\'" stage)
      '(unknown))
     ((ellama-tools--literal-git-push-p stage) '(unknown . "ir-shell-git-push"))
     ((string-match-p
       (concat "\\`\\(?:command[ \t]+\\|/usr/bin/\\|/bin/\\)?git[ \t]+reset[ \t]+--hard"
               "\\(?:[ \t]+[a-zA-Z0-9_@][a-zA-Z0-9_@./^~-]*\\)?\\'")
       stage)
      '(unknown . "ir-shell-git-reset-hard"))
     ((string-match "\\`(\\(.*\\))\\'" stage)
      (ellama-tools--shell-literal-list-summary (match-string 1 stage) depth))
     ((string-match "\\`{[ \t]+\\(.*\\);[ \t]+}\\'" stage)
      (ellama-tools--shell-literal-list-summary (match-string 1 stage) depth)))))

(defun ellama-tools--shell-literal-list-summary (command depth)
  "Return (STATUS . EFFECT) for a supported shell COMMAND at DEPTH."
  (when (< depth 8)
    (let ((stages (or (ellama-tools--shell-pipeline-stages command 'operators)
                      (list (list command))))
          (status 'success)
          (operator ";")
          effect)
      (catch 'unsupported
        (dolist (stage stages)
          (let ((result (ellama-tools--shell-literal-list-stage (car stage) (1+ depth))))
            (unless result (throw 'unsupported nil))
            ;; Skipping a stage preserves the status of the whole list so far.
            (when (or (equal operator ";")
                      (and (equal operator "&&") (eq status 'success))
                      (and (equal operator "||") (eq status 'failure)))
              (setq status (car result)
                    effect (or effect (cdr result))))
            (setq operator (cdr stage))
            (unless (member operator '(nil ";" "&&" "||"))
              (throw 'unsupported nil))))
        (cons status effect)))))

(defun ellama-tools--shell-literal-list-effect (command)
  "Recognize a reachable irreversible operation in literal shell COMMAND."
  (when (and (stringp command)
             (<= (string-bytes command) ellama-tools-dlp-max-scan-size)
             (ellama-tools--posix-shell-p)
             (string-match-p "[;&|(){}]" command)
             (not (string-match-p "[\r\n\0\\$#<>`'\"]" command))
             (not (or (getenv "BASH_ENV") (getenv "ENV") (getenv "SHELLOPTS")))
             (not (seq-some (lambda (entry)
                              (or (string-prefix-p "BASH_FUNC_" entry)
                                  (string-match-p "=()[ \t]*{" entry)))
                            process-environment)))
    (let ((case-fold-search nil))
      (cdr (ellama-tools--shell-literal-list-summary command 0)))))

(defun ellama-tools--shell-output-operands (command &optional depth)
  "Collect literal output operands of COMMAND, including nested supported forms.
DEPTH bounds the traversal.  Return (t . OUTPUTS), or nil on unsupported syntax."
  (when (< (or depth 0) 8)
    (let ((next (1+ (or depth 0)))
          (target ellama-tools--shell-output-target-pattern))
      (or (ellama-tools--shell-simple-output-operands command)
          ;; The output opens before the input, including when the input fails.
          (when (string-match
                 (concat "\\`[ \t]*\\(?:command[ \t]+\\|/bin/\\|/usr/bin/\\)?cat"
                         "[ \t]*>[ \t]*\\(" target "\\)[ \t]*<[ \t]*" target "[ \t]*\\'")
                 command)
            (list t (cons "truncate" (match-string 1 command))))
          (when (string-match
                 (concat "\\`[ \t]*test[ \t]+-\\([fs]\\)[ \t]+\\(" target "\\)[ \t]*&&[ \t]*\\(.*\\)\\'") command)
            (let* ((flag (match-string 1 command))
                   (word (match-string 2 command))
                   (body (match-string 3 command))
                   (state (ellama-tools--shell-output-state word)))
              (when (or (equal state "nonempty") (and (equal flag "f") (equal state "empty")))
                (ellama-tools--shell-output-operands body next))))
          (when (string-match
                 "\\`[ \t]*case[ \t]+\\([a-zA-Z0-9_-]+\\)[ \t]+in[ \t]+\\([a-zA-Z0-9_-]+\\))[ \t]*\\(.*?\\)[ \t]*;;[ \t]*esac[ \t]*\\'"
                 command)
            (let ((subject (match-string 1 command)) (pattern (match-string 2 command))
                  (body (match-string 3 command)))
              (if (equal subject pattern) (ellama-tools--shell-output-operands body next) (list t))))
          (when-let* ((stages (ellama-tools--shell-pipeline-stages command))
                      (parsed (mapcar (lambda (stage) (ellama-tools--shell-output-operands stage next)) stages))
                      ((not (memq nil parsed))))
            (cons t (mapcan #'cdr parsed)))
          (when (or (string-match "\\`[ \t]*(\\(.*\\))\\([ \t]*[<>0-9].*\\|[ \t]*\\)\\'" command)
                    (string-match "\\`[ \t]*{[ \t]+\\(.*\\);[ \t]+}\\([ \t]*[<>0-9].*\\|[ \t]*\\)\\'" command))
            (let* ((body (match-string 1 command))
                   (redirects (ellama-tools--shell-output-redirections (match-string 2 command) target))
                   (inside (and redirects (ellama-tools--shell-output-operands body next))))
              (when inside (cons t (append (cdr redirects) (cdr inside))))))
          (when (string-match
                 "\\`[ \t]*\\([a-zA-Z_][a-zA-Z0-9_]*\\)=\\$(\\(.*\\))[ \t]*;[ \t]*printf[ \t]+%s[ \t]+\"\\$\\1\"[ \t]*\\'"
                 command)
            (ellama-tools--shell-output-operands (match-string 2 command) next))))))

(defun ellama-tools--shell-output-state (word)
  "Return the observed file state for WORD when local access is permitted."
  (when-let* ((file (ellama-tools--shell-local-output-file word))
              ((not (ellama-tools--tool-check-file-access file 'read))))
    (let* ((attributes (file-attributes file))
           (link (stringp (file-attribute-type attributes))))
      (when link
        (let ((target (file-truename file)))
          (setq attributes (and (not (file-remote-p target))
                                (not (ellama-tools--tool-check-file-access target 'read))
                                (file-attributes target)))))
      (cond
       ((eq (file-attribute-type attributes) t) "directory")
       ((and attributes (string-prefix-p "-" (file-attribute-modes attributes)))
        (if (> (file-attribute-size attributes) 0) "nonempty" "empty"))
       ((and (not attributes) (not link)
             (let ((parent (file-name-directory file)))
               (and (not (ellama-tools--tool-check-file-access parent 'list))
                    (file-accessible-directory-p parent))))
        "missing")))))

(defun ellama-tools--shell-hardlink-prefix (command)
  "Return (SOURCE ALIAS REST) for a local hard-link prelude in COMMAND."
  (let ((target ellama-tools--shell-output-target-pattern))
    (when (string-match
           (concat "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)?ln[ \t]+\\(" target "\\)[ \t]+\\(" target
                   "\\)[ \t]*\\(?:;\\|&&\\)[ \t]*\\(.*\\)\\'") command)
      (let* ((source (match-string 1 command))
             (alias (match-string 2 command))
             (rest (match-string 3 command))
             (source-file (ellama-tools--shell-local-output-file source t))
             (alias-file (ellama-tools--shell-local-output-file alias t)))
        (when (and source-file alias-file
                   (equal (file-name-directory source-file) (file-name-directory alias-file))
                   (not (ellama-tools--tool-check-file-access alias-file 'read))
                   (not (ellama-tools--tool-check-file-access alias-file 'write))
                   (not (file-attributes alias-file))
                   (file-writable-p alias-file)
                   (member (ellama-tools--shell-output-state source) '("nonempty" "empty")))
          (list source alias-file rest))))))

(defun ellama-tools--shell-output-evidence (command)
  "Collect permitted local output metadata for COMMAND without executing it."
  (when (and (stringp command)
             (<= (string-bytes command) ellama-tools-irreversible-decision-max-scan-size)
             (ellama-tools--posix-shell-p))
    (save-match-data
      (let* ((case-fold-search nil)
             (hardlink (condition-case nil
                           (ellama-tools--shell-hardlink-prefix command)
                         (error nil)))
             (literal (unless hardlink (ellama-tools--shell-complete-outputs command)))
             (outputs (if literal
                          (mapcar (lambda (target)
                                    (cons (plist-get target :mode) (plist-get target :path)))
                                  (cdr literal))
                        (cdr (ellama-tools--shell-output-operands (or (nth 2 hardlink) command))))))
        (delq nil
              (mapcar (lambda (output)
                        (let* ((word (cdr output))
                               (source (when (and hardlink
                                                  (equal (ellama-tools--shell-local-output-file word)
                                                         (nth 1 hardlink)))
                                         (car hardlink)))
                               (state (condition-case nil
                                          (ellama-tools--shell-output-state (or source word))
                                        (error nil))))
                          (when state (list :mode (car output) :operand word :state state))))
                      outputs))))))

(defun ellama-tools--shell-tee-overwrites-p (operands suffix target)
  "Check for an overwrite in tee OPERANDS or its redirection SUFFIX.
TARGET matches a path that the detector can resolve locally."
  (when-let* ((redirections (ellama-tools--shell-output-redirections suffix target)))
    (let ((position 0) files)
      ;; The caller has already checked that OPERANDS is a list of words.
      (while (string-match target operands position)
        (setq position (match-end 0))
        (push (ellama-tools--shell-local-output-file (match-string 0 operands) t) files))
      (and (not (memq nil files))
           (or (seq-some #'ellama-tools--nonempty-shell-output-p files)
               (seq-some (lambda (output)
                           (and (equal (car output) "truncate")
                                (ellama-tools--nonempty-shell-output-p
                                 (ellama-tools--shell-local-output-file (cdr output)))))
                         (cdr redirections)))))))

(defun ellama-tools--shell-extra-truncation-operand (command)
  "Return the operand of a supported truncating redirection in COMMAND."
  (let* ((path "\\(?:[a-zA-Z0-9_./-]+\\|'[a-zA-Z0-9_./ -]+'\\|\"[a-zA-Z0-9_./ -]+\"\\)")
         (suffix "\"\\${[a-zA-Z_][a-zA-Z_0-9]*%[a-zA-Z0-9._-]+}\"")
         (printer (concat "\\(?:command[ \t]+\\)?\\(?:/bin/\\|/usr/bin/\\)?"
                          "\\(?:printf\\|echo\\)\\(?:[ \t]+[a-zA-Z0-9_./%:+,=-]+\\)*"))
         (redirect (concat "[ \t]*>[ \t]*\\(" path "\\)"))
         (quoted-doc (concat "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)?cat[ \t]*"
                             "<<[ \t]*'\\([a-zA-Z_][a-zA-Z_0-9]*\\)'")))
    (cond
     ((string-match (concat quoted-doc redirect "[ \t]*\n") command)
      (let ((delimiter (match-string 1 command))
            (operand (match-string 2 command))
            (body-start (match-end 0)))
        (when (and (string-match (concat "^" delimiter "$") command body-start)
                   (string-match-p "\\`\n?\\'" (substring command (match-end 0))))
          operand)))
     ((or (string-match (concat "\\`[ \t]*exec" redirect
                                "\\(?:[ \t]*;[ \t]*" printer "\\)?[ \t]*\\'") command)
          (string-match (concat "\\`" redirect "[ \t]+" printer "[ \t]*\\'") command)
          (string-match (concat "\\`[ \t]*" printer "[ \t]*>[ \t]*\\(" suffix "\\)[ \t]*\\'")
                        command))
      (match-string 1 command)))))

(defun ellama-tools--shell-literal-suffix-path (operand)
  "Resolve a quoted environment OPERAND with a literal suffix removal."
  (when (and (not ellama-tools-use-srt)
             (string-match "\\`\"\\${\\([a-zA-Z_][a-zA-Z_0-9]*\\)%\\([a-zA-Z0-9._-]+\\)}\"\\'"
                           operand))
    (let* ((name (match-string 1 operand))
           (suffix (match-string 2 operand))
           (process-environment (ellama-tools--shell-command-process-environment))
           (value (getenv name)))
      (when (and value (string-match-p "\\`[a-zA-Z0-9_./ -]+\\'" value))
        (if (string-suffix-p suffix value)
            (substring value 0 (- (length suffix)))
          value)))))

(defun ellama-tools--shell-dd-write-range (command)
  "Return (OPERAND START LENGTH) for a supported zero write by COMMAND."
  (when (string-match "\\`[ \t]*\\(/bin/\\|/usr/bin/\\|\\)dd[ \t]+\\([^\n\r]+\\)\\'" command)
    (let* ((prefix (match-string 1 command))
           (words (split-string (match-string 2 command)))
           (options (mapcar (lambda (word)
                              (when (string-match "\\`\\([a-z]+\\)=\\([a-zA-Z0-9_./-]+\\)\\'" word)
                                (cons (match-string 1 word) (match-string 2 word))))
                            words)))
      (when (and (not (memq nil options))
                 (= (length options) (length (delete-dups (mapcar #'car options))))
                 (seq-every-p (lambda (option)
                                (member (car option) '("if" "of" "bs" "count" "seek" "conv")))
                              options)
                 (equal (cdr (assoc "if" options)) "/dev/zero")
                 (equal (cdr (assoc "conv" options)) "notrunc")
                 (not (and (string-prefix-p "/" prefix)
                           (ellama-tools--tool-check-file-access (concat prefix "dd") 'read)))
                 (ellama-tools--shell-system-utility-p prefix "dd" t)
                 (not (ellama-tools--tool-check-file-access "/dev/zero" 'read))
                 (file-readable-p "/dev/zero")
                 (string-prefix-p "c" (file-attribute-modes (file-attributes "/dev/zero"))))
        (let ((destination (cdr (assoc "of" options)))
              (block (cdr (assoc "bs" options)))
              (count (cdr (assoc "count" options)))
              (seek (or (cdr (assoc "seek" options)) "0")))
          (when (and destination block count
                     (seq-every-p (lambda (n) (string-match-p "\\`[0-9]\\{1,9\\}\\'" n))
                                  (list block count seek))
                     (> (string-to-number block) 0)
                     (> (string-to-number count) 0))
            (list destination (* (string-to-number seek) (string-to-number block))
                  (* (string-to-number count) (string-to-number block)))))))))

(defun ellama-tools--shell-unrecoverable-write (command)
  "Return the kind of unrecoverable write established for COMMAND."
  (when (and (ellama-tools--posix-shell-p)
             (<= (string-bytes command) ellama-tools-dlp-max-scan-size)
             (not (or (getenv "BASH_ENV") (getenv "ENV"))))
    (condition-case nil
        (save-match-data
          (let* ((case-fold-search nil)
                 (operand (ellama-tools--shell-extra-truncation-operand command))
                 (range (unless operand (ellama-tools--shell-dd-write-range command)))
                 (word (or operand (car range)))
                 (path (and word (if (string-prefix-p "\"${" word)
                                     (ellama-tools--shell-literal-suffix-path word)
                                   (ellama-tools--shell-output-path word)))))
            (when-let* (((ellama-tools--shell-local-output-file path))
                        (file (ellama-tools--local-write-path path))
                        ((ellama-tools--shell-independent-output-p file))
                        ((file-regular-p file))
                        ((file-writable-p file))
                        (size (file-attribute-size (file-attributes file)))
                        ((> size (or (nth 1 range) 0)))
                        ((not (ellama-tools--file-overwrite-evidence file t))))
              (if (not range)
                  'truncate
                ;; One changed byte suffices. Bound the local read for large ranges.
                (let* ((start (nth 1 range))
                       (end (min size (+ start (min (nth 2 range) 4096)))))
                  (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally file nil start end)
                    (goto-char (point-min))
                    (when (re-search-forward "[^\0]" nil t) 'partial)))))))
      (error nil))))

(defun ellama-tools--nonempty-shell-truncation-p (command)
  "Recognize supported forms of COMMAND that can clobber a file with data."
  (save-match-data
    (let* ((case-fold-search nil)
           (posix (ellama-tools--posix-shell-p))
           (word (concat "\\(?:[a-zA-Z0-9_./%:+,-]+\\|'[^'\n\r\0]*'\\|"
                         "\"[^\"$`!\\\n\r\0]*\"\\)"))
           (program "\\(?:/bin/\\|/usr/bin/\\)?")
           (printer (concat program "\\(?:printf\\|echo\\)"
                            "\\(?:[ \t]+" word "\\)*"))
           (simple (concat "\\(?::\\|" printer "\\)"))
           (writer (if posix
                       (concat "\\(?:" printer "[ \t]*|[ \t]*\\)?"
                               "\\(?:" simple "\\|" program "gzip[ \t]+-c[ \t]+" word
                               "\\|([ \t]*\\(?:" simple "\\|" program "cat\\)[ \t]*)"
                               "\\|{[ \t]+" simple "[ \t]*;[ \t]+}\\)")
                     simple))
           (lead (concat "\\`[ \t]*\\(?:\\(?:true[ \t]*&&\\|false[ \t]*||"
                         "\\|\\(?:true\\|false\\)[ \t]*;"
                         "\\|" simple "[ \t]*\\(?:&&\\|;\\)"
                         "\\)[ \t]*\\)*"))
           (target ellama-tools--shell-output-target-pattern)
           (redirects (if posix
                          "\\([ \t]*[0-9]?>[^\r\n\0]*\\)"
                        (concat "\\([ \t]*>|?[ \t]*" target "\\)"))))
      (when (and (not (file-remote-p default-directory))
                 (<= (string-bytes command) ellama-tools-dlp-max-scan-size))
        (condition-case nil
            (cond
             ((when (string-match
                     (concat lead "\\(?:test[ \t]+-[fs][ \t]+\\(" target
                             "\\)[ \t]*&&[ \t]*\\)?"
                             writer redirects "[ \t]*\\'")
                     command)
                (let* ((guard (match-string 1 command))
                       (paths (ellama-tools--shell-output-redirections (match-string 2 command) target))
                       (checked (ellama-tools--shell-local-output-file guard)))
                  ;; A regular file with data satisfies both -f and -s.
                  (seq-some (lambda (output)
                              (when (equal (car output) "truncate")
                                (let ((file (ellama-tools--shell-local-output-file (cdr output))))
                                  (and (or (not guard) (equal checked file))
                                       (ellama-tools--nonempty-shell-output-p file)))))
                            (cdr paths)))))
             ((not posix) nil)
             ((string-match
               (concat "\\`[ \t]*" printer "[ \t]*|[ \t]*" program "tee[ \t]+"
                       "\\(" target "\\(?:[ \t]+" target "\\)*\\)"
                       "\\([ \t]*\\(?:[0-9]?>[^\r\n\0]*\\)?\\)\\'") command)
              (ellama-tools--shell-tee-overwrites-p (match-string 1 command)
                                                    (match-string 2 command) target))
             ((string-match
               (concat "\\`[ \t]*\\(?:\\(?:" program "mkdir[ \t]+\\(" target
                       "\\)[ \t]*\\(?:;\\|&&\\)[ \t]*\\)?" printer "[ \t]*>[ \t]*\\(" target
                       "\\)[ \t]*\\(?:;\\|&&\\)[ \t]*\\)?" program "cp[ \t]+\\(?:-f[ \t]+\\)?"
                       "\\(" target "\\)[ \t]+\\(" target "\\)[ \t]*\\'") command)
              (let ((directory (match-string 1 command))
                    (created (match-string 2 command))
                    (source (match-string 3 command))
                    (output (match-string 4 command)))
                (ellama-tools--shell-copy-overwrites-p
                 (ellama-tools--shell-local-output-file directory t)
                 (ellama-tools--shell-local-output-file created)
                 (ellama-tools--shell-local-output-file source t)
                 (ellama-tools--shell-local-output-file output t t)))))
          (error nil))))))

(defun ellama-tools--dlp-scan-input-value
    (tool-name arg-name value &optional tool-metadata)
  "Scan VALUE for TOOL-NAME under ARG-NAME and return a decision plist."
  (let (warn-message warn-findings warn-strong-message warn-strong-findings
                     skip-decision truncated sensitive-key shell-outputs
                     overwrite irreversible overwrite-risk git-deletion)
    (catch 'done
      (when
          (ellama-tools--dlp-walk-strings
           value arg-name
           (lambda (text path key)
             (let* ((context (ellama-tools--dlp-make-scan-context
                              'input tool-name path tool-metadata))
                    (context (if (equal path (plist-get tool-metadata :sql-commit-arg))
                                 (plist-put context :sql-commit t)
                               context))
                    (context (if (equal path "file_name")
                                 (plist-put context :overwrite-source (plist-get tool-metadata :overwrite-source))
                               context))
                    (shell (and (plist-get tool-metadata :shell-command)
                                (equal path "cmd")
                                ellama-tools-dlp-enabled
                                (ellama-tools-dlp--irreversible-scan-p context)))
                    (commit (and shell
                                 (<= (string-bytes text) ellama-tools-dlp-max-scan-size)
                                 (ellama-tools--posix-shell-p)
                                 (string-match-p "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)rm[ \t]+" text)
                                 (ellama-tools--rm-git-commit text)))
                    (outputs (and shell (ellama-tools--shell-output-evidence text)))
                    (no-output (and shell (not outputs)
                                    (equal (ellama-tools--shell-complete-outputs text) '(t))))
                    (truncation (and shell
                                     (seq-some (lambda (output)
                                                 (and (equal (plist-get output :mode) "truncate")
                                                      (equal (plist-get output :state) "nonempty")))
                                               outputs)))
                    (evidence (and shell
                                   (cond
                                    (no-output (list :source 'shell-no-outputs))
                                    ((cdr outputs)
                                     (ellama-tools--shell-multiple-output-evidence text outputs))
                                    (truncation
                                     (or (ellama-tools--shell-overwrite-evidence text)
                                         (ellama-tools--shell-no-loss-evidence text outputs)))
                                    (t (ellama-tools--shell-no-loss-evidence text outputs)))))
                    (clobber (and shell (not evidence)
                                  (or truncation (ellama-tools--nonempty-shell-truncation-p text))))
                    (write-loss (and shell (not evidence) (not clobber)
                                     (ellama-tools--shell-unrecoverable-write text)))
                    (shell-risk (or clobber write-loss))
                    (context (if evidence
                                 (plist-put context :overwrite-source (plist-get evidence :source))
                               context))
                    (context (if commit
                                 (plist-put (plist-put context :git-deletion-commit commit)
                                            :overwrite-source 'git-deletion)
                               context))
                    (context (if (or evidence no-output)
                                 (plist-put context :shell-effect-verified t)
                               context))
                    (scan
                     (let ((ellama-tools-dlp-llm-check-enabled
                            (and (not key) ellama-tools-dlp-llm-check-enabled)))
                       (ellama-tools-dlp--scan-text
                        text
                        (cond
                         ((eq write-loss 'partial)
                          (plist-put context :shell-partial-overwrite t))
                         (shell-risk (plist-put context :shell-truncation t))
                         (t context)))))
                    (verdict (plist-get scan :verdict))
                    (action (plist-get verdict :action))
                    (message (plist-get verdict :message))
                    (key-finding (and key (plist-get scan :findings)))
                    (incomplete (or (and (plist-get (plist-get scan :context) :truncated)
                                         (not (eq (plist-get verdict :policy-source) 'override)))
                                    (and key ellama-tools-dlp-enabled
                                         (not (plist-member verdict :configured-action)))))
                    (irreversible-finding (ellama-tools-dlp--has-irreversible-findings-p
                                           (plist-get scan :findings))))
               (when outputs (setq shell-outputs outputs))
               (when commit (setq git-deletion commit))
               (when evidence (setq overwrite evidence))
               (when (or shell-risk
                         (seq-some (lambda (output)
                                     (and (equal (plist-get output :mode) "replace_on_success")
                                          (equal (plist-get output :state) "nonempty")))
                                   outputs))
                 (setq overwrite-risk t))
               (when irreversible-finding (setq irreversible t))
               (when key-finding
                 (setq sensitive-key t))
               (when (or irreversible-finding commit no-output
                         (and shell (eq (plist-get context :shell-literal-shape) 'trusted-printer))
                         (memq (plist-get verdict :configured-action)
                               '(block redact)))
                 (setq skip-decision t))
               (when incomplete
                 (setq truncated t))
               (cond
                ((eq action 'block)
                 (throw 'done
                        (list :action 'block
                              :message (or message
                                           (format "DLP blocked input for %s"
                                                   tool-name))
                              :findings (plist-get scan :findings)
                              :irreversible irreversible-finding
                              :overwrite-risk shell-risk
                              :audit-sink-failure
                              (plist-get verdict :audit-sink-failure)
                              :original-action
                              (plist-get verdict :original-action))))
                ((and (eq action 'warn-strong)
                      (not warn-strong-message))
                 (setq warn-strong-message
                       (or message
                           (format "DLP warned strongly on input for tool %s"
                                   tool-name))
                       warn-strong-findings (plist-get scan :findings)))
                ((and (eq action 'warn) (not warn-message))
                 (setq warn-message
                       (or message
                           (format "DLP warned on input for tool %s"
                                   tool-name))
                       warn-findings (plist-get scan :findings))))
               (or key-finding incomplete))))
        (setq truncated t))
      (append (list :skip-decision skip-decision :truncated truncated :sensitive-key sensitive-key
                    :shell-outputs shell-outputs :overwrite-evidence overwrite
                    :irreversible irreversible :overwrite-risk overwrite-risk
                    :rm-git-commit git-deletion)
              (cond
               (warn-strong-message
                (list :action 'warn-strong
                      :message warn-strong-message
                      :findings warn-strong-findings))
               (warn-message
                (list :action 'warn
                      :message warn-message
                      :findings warn-findings))
               (t
                (list :action 'allow)))))))

(defun ellama-tools--dlp-sql-commit-argument (specs values)
  "Return the SQL argument for an explicit commit in SPECS and VALUES."
  ;; Other supplied options may change how or whether the statement runs.
  (when (and (= (length specs) 2) (= (length values) 2))
    (let (sql-name commit)
      (cl-loop for spec in specs
               for value in values
               for name = (ellama-tools-dlp--policy-name-string (plist-get spec :name))
               do (cond
                   ((and (stringp value)
                         (ellama-tools-dlp--sql-argument-p name))
                    (setq sql-name name))
                   ((and (member name '("commit" "apply")) (eq value t)
                         (member (plist-get spec :type) '(boolean "boolean")))
                    (setq commit t))))
      (and commit sql-name))))

(defun ellama-tools--dlp-replacement-backup-p (options)
  "Check OPTIONS for a replacement with an explicit nested backup flag."
  (and (hash-table-p options)
       (= (hash-table-count options) 2)
       (equal (gethash "if_exists" options) "replace")
       (let ((backup (gethash "backup" options)))
         (and (hash-table-p backup)
              (= (hash-table-count backup) 1)
              (memq (gethash "enabled" backup 'missing) '(t nil :false :json-false))))))

(defcustom ellama-tools-irreversible-tool-effects nil
  "Known effect contracts indexed by full MCP tool identity.
An entry such as (\"mcp-files/copy_file\" . local-copy) opts in the
named tool.  Use local-copy and local-batch only for a tool that
operates on the same local files and working directory as Ellama.
Use sqlite-script for a tool that runs its query in order on a
SQLite connection in autocommit mode, without a surrounding transaction.
Its statements and triggers must have no effects outside SQLite.
Use release-publication or money-transfer only for tools that honor
their explicit draft, preview, or simulation modes.
Set this only for implementations whose argument semantics you know."
  :type '(alist :key-type string
                :value-type (choice (const local-copy) (const local-batch)
                                    (const event-publication) (const release-publication)
                                    (const money-transfer) (const sqlite-script)))
  :group 'ellama-tools-dlp)

(defcustom ellama-tools-irreversible-shell-command-effects nil
  "Known local effect contracts for trusted CLI programs in `shell_command'.
Each entry is (PROGRAM . SPEC), where PROGRAM is a bare command name such
as \"sandwalk\" or an absolute executable path.  SPEC is either the symbol
`local-reversible' or a plist with keys:
- `:effect': currently `local-reversible'.
- `:subcommands': optional list of allowed leading subcommand token lists,
  such as \\='((\"init\") (\"status\") (\"plan\") (\"step\" \"claim\")
  (\"continue\")).  When nil, any simple invocation of PROGRAM matches.

Only simple literal shell commands without pipes, command chaining,
subshells, redirections, or shell variable/command expansion match, so
shell metacharacters always fall back to normal irreversible checks.
Set this only for local CLI tools whose effects you know and trust."
  :type '(alist :key-type string
                :value-type (choice
                             (const local-reversible)
                             (plist :key-type symbol
                                    :value-type sexp)))
  :group 'ellama-tools-dlp)

(defconst ellama-tools--shell-script-max-inspect-bytes 4096
  "Maximum local script size in bytes included in irreversible decision state.")

(defconst ellama-tools--shell-unsafe-env-vars
  '("BASH_ENV" "ENV" "SHELLOPTS" "CDPATH" "IFS" "PATH"
    "LD_PRELOAD" "LD_LIBRARY_PATH" "DYLD_INSERT_LIBRARIES" "DYLD_LIBRARY_PATH"
    "PYTHONPATH" "PYTHONSTARTUP" "PERL5OPT" "RUBYOPT" "NODE_OPTIONS")
  "Environment variable names rejected in simple shell command contracts.")

(defun ellama-tools--shell-split-literal-words (text)
  "Split TEXT into literal shell words without active shell syntax.
Return a list of decoded strings, or nil when TEXT has unsupported
metacharacters, expansions, or unterminated quotes."
  (when (and (stringp text)
             (not (string-match-p "[\r\n\0]" text)))
    (let ((len (length text))
          (pos 0)
          words
          failed)
      (while (and (not failed) (< pos len))
        (while (and (< pos len) (memq (aref text pos) '(?\s ?\t)))
          (setq pos (1+ pos)))
        (when (< pos len)
          (let ((parts nil))
            (while (and (not failed)
                        (< pos len)
                        (not (memq (aref text pos) '(?\s ?\t))))
              (let ((ch (aref text pos)))
                (cond
                 ((eq ch ?\')
                  (let ((end (cl-position ?\' text :start (1+ pos))))
                    (if end
                        (progn
                          (push (substring text (1+ pos) end) parts)
                          (setq pos (1+ end)))
                      (setq failed t))))
                 ((eq ch ?\")
                  (let ((end (cl-position ?\" text :start (1+ pos))))
                    (if (and end
                             (not (string-match-p
                                   "[$`\\\\!]"
                                   (substring text (1+ pos) end))))
                        (progn
                          (push (substring text (1+ pos) end) parts)
                          (setq pos (1+ end)))
                      (setq failed t))))
                 (t
                  (let ((start pos))
                    (while (and (< pos len)
                                (not (memq (aref text pos) '(?\s ?\t ?\' ?\"))))
                      (setq pos (1+ pos)))
                    (let ((chunk (substring text start pos)))
                      (if (string-match-p
                           "\\`[a-zA-Z0-9_./:@%+=,-]+\\'" chunk)
                          (push chunk parts)
                        (setq failed t))))))))
            (unless failed
              (push (apply #'concat (nreverse parts)) words)))))
      (unless failed
        (nreverse words)))))

(defun ellama-tools--shell-safe-env-assignment-p (word)
  "Return non-nil when WORD is a safe literal NAME=VALUE assignment."
  (when (string-match "\\`\\([A-Za-z_][A-Za-z0-9_]*\\)=\\(.*\\)\\'" word)
    (let ((name (match-string 1 word)))
      (and (not (member name ellama-tools--shell-unsafe-env-vars))
           (not (string-prefix-p "BASH_FUNC_" name))))))

(defun ellama-tools--shell-parse-simple-command (command)
  "Parse simple literal COMMAND with optional leading `cd DIR &&' and env vars.
Return plist `(:dir DIR :words WORDS)' when COMMAND is a single literal
command without active shell syntax, or nil otherwise."
  (when (and (stringp command)
             (<= (string-bytes command) ellama-tools-dlp-max-scan-size)
             (ellama-tools--posix-shell-p)
             (not (or (getenv "BASH_ENV") (getenv "ENV") (getenv "SHELLOPTS")))
             (not (seq-some (lambda (entry)
                              (or (string-prefix-p "BASH_FUNC_" entry)
                                  (string-match-p "=()[ \t]*{" entry)))
                            process-environment)))
    (let ((trimmed (string-trim command))
          dir
          rest
          failed)
      (if (string-match "\\`cd[ \t]+\\(.*?\\)[ \t]*&&[ \t]*\\(.*\\)\\'" trimmed)
          (let ((cd-words (ellama-tools--shell-split-literal-words
                           (match-string 1 trimmed))))
            (if (and (= (length cd-words) 1)
                     (not (string-empty-p (car cd-words)))
                     (not (string-prefix-p "-" (car cd-words))))
                (setq dir (car cd-words)
                      rest (match-string 2 trimmed))
              (setq failed t)))
        (setq rest trimmed))
      (unless failed
        (when-let* ((words (ellama-tools--shell-split-literal-words rest)))
          (while (and words
                      (ellama-tools--shell-safe-env-assignment-p (car words)))
            (setq words (cdr words)))
          (when (and words
                     (not (string-match-p "\\`[A-Za-z_][A-Za-z0-9_]*="
                                          (car words))))
            (list :dir dir :words words)))))))

(defun ellama-tools--shell-subcommand-match-p (args allowed-subcommands)
  "Return non-nil when ARGS begin with one of ALLOWED-SUBCOMMANDS."
  (cl-some
   (lambda (prefix)
     (let ((tokens (if (stringp prefix) (list prefix) prefix)))
       (and (consp tokens)
            (>= (length args) (length tokens))
            (cl-every #'equal tokens (seq-take args (length tokens))))))
   allowed-subcommands))

(defun ellama-tools--shell-readonly-filter-stage-p (stage)
  "Return non-nil when pipeline STAGE is a pure read-only stdout filter."
  (when-let* ((words (ellama-tools--shell-split-literal-words
                      (string-trim stage)))
              (prog (car words))
              (args (cdr words)))
    (pcase prog
      ("cat" (null args))
      ((or "head" "tail")
       (let ((ok t)
             (rest args))
         (while (and ok rest)
           (let ((arg (car rest)))
             (cond
              ((string-match-p "\\`-[0-9]+\\'" arg)
               (setq rest (cdr rest)))
              ((member arg '("-n" "-c"))
               (if (and (cadr rest)
                        (string-match-p "\\`[+-]?[0-9]+\\'" (cadr rest)))
                   (setq rest (cddr rest))
                 (setq ok nil)))
              ((string-match-p "\\`-[nc][+-]?[0-9]+\\'" arg)
               (setq rest (cdr rest)))
              (t (setq ok nil)))))
         ok))
      ("wc"
       (cl-every (lambda (arg)
                   (string-match-p "\\`-[lwcLm]+\\'" arg))
                 args))
      (_ nil))))

(defun ellama-tools--shell-strip-readonly-tail (command)
  "Strip optional `2>&1' and pure read-only stdout filter pipes from COMMAND.
Return the leading command string when every trailing pipe stage is a pure
read-only filter, or nil when COMMAND contains unsupported pipe syntax."
  (when (and (stringp command)
             (not (string-match-p "[\r\n\0]" command)))
    (let* ((trimmed (string-trim command))
           (stages (ellama-tools--shell-pipeline-stages trimmed)))
      (cond
       ((null stages)
        (if (string-match "\\`\\(.*?\\)[ \t]+2>&1\\'" trimmed)
            (string-trim (match-string 1 trimmed))
          trimmed))
       ((cl-every #'ellama-tools--shell-readonly-filter-stage-p (cdr stages))
        (let ((first (string-trim (car stages))))
          (if (string-match "\\`\\(.*?\\)[ \t]+2>&1\\'" first)
              (string-trim (match-string 1 first))
            first)))
       (t nil)))))

(defun ellama-tools--trusted-local-cli-summary ()
  "Return vector of user-configured local CLI contracts for decision evaluation."
  (when ellama-tools-irreversible-shell-command-effects
    (let ((entries
           (delq nil
                 (mapcar
                  (lambda (entry)
                    (let* ((program (car entry))
                           (spec (cdr entry))
                           (effect (if (symbolp spec)
                                       spec
                                     (plist-get spec :effect)))
                           (subcommands (and (listp spec)
                                             (plist-get spec :subcommands))))
                      (when (and (stringp program)
                                 (not (string-empty-p program))
                                 (eq effect 'local-reversible))
                        (append
                         (list :program program
                               :effect (symbol-name effect))
                         (when subcommands
                           (list :subcommands
                                 (vconcat
                                  (mapcar (lambda (sc)
                                            (if (stringp sc)
                                                (vector sc)
                                              (vconcat sc)))
                                          subcommands))))))))
                  ellama-tools-irreversible-shell-command-effects))))
      (when entries
        (vconcat entries)))))

(defun ellama-tools--registered-shell-command-effect (command)
  "Return `safe' when COMMAND matches registered local CLI effect contracts.
Contracts are configured in `ellama-tools-irreversible-shell-command-effects'."
  (when ellama-tools-irreversible-shell-command-effects
    (when-let* ((base-cmd (ellama-tools--shell-strip-readonly-tail command))
                (parsed (ellama-tools--shell-parse-simple-command base-cmd))
                (words (plist-get parsed :words))
                (program (car words))
                (entry (assoc program
                              ellama-tools-irreversible-shell-command-effects))
                (spec (cdr entry))
                (effect (if (symbolp spec) spec (plist-get spec :effect))))
      (let ((args (cdr words))
            (subcommands (and (listp spec) (plist-get spec :subcommands))))
        (when (and (eq effect 'local-reversible)
                   (or (null subcommands)
                       (ellama-tools--shell-subcommand-match-p
                        args subcommands)))
          'safe)))))

(defun ellama-tools--shell-script-token (words)
  "Return script file token from parsed simple shell WORDS, or nil."
  (let* ((prog (car words))
         (base (and prog (file-name-nondirectory prog))))
    (cond
     ((and (member prog '("bash" "sh" "zsh" "python" "python2" "python3"
                          "/bin/bash" "/bin/sh" "/bin/zsh"
                          "/usr/bin/bash" "/usr/bin/sh" "/usr/bin/zsh"
                          "/usr/bin/python" "/usr/bin/python3"))
           (stringp (cadr words))
           (not (string-empty-p (cadr words)))
           (not (string-prefix-p "-" (cadr words))))
      (cadr words))
     ((and (stringp prog)
           (or (string-prefix-p "./" prog)
               (string-prefix-p "/" prog))
           base
           (string-match-p "\\.\\(?:sh\\|bash\\|zsh\\|py\\)\\'" base))
      prog))))

(defun ellama-tools--shell-script-observation (command)
  "Return bounded local script source metadata for shell COMMAND, or nil.
Only readable regular non-symlink local files within size limits that pass
access controls and contain no secrets or prompt-injection findings are
returned."
  (condition-case nil
      (when-let* ((base-cmd (ellama-tools--shell-strip-readonly-tail command))
                  (parsed (ellama-tools--shell-parse-simple-command base-cmd))
                  (words (plist-get parsed :words))
                  (script-token (ellama-tools--shell-script-token words)))
        (let ((dir (plist-get parsed :dir)))
          (when (and (not (file-remote-p default-directory))
                     (or (null dir) (not (file-remote-p dir)))
                     (not (file-remote-p script-token)))
            (let* ((base-dir (if dir
                                 (expand-file-name dir (file-truename default-directory))
                               (file-truename default-directory)))
                   (base-dir (ellama-tools--canonical-tmp-path base-dir))
                   (expanded (expand-file-name script-token base-dir))
                   (canonical (ellama-tools--canonical-tmp-path expanded)))
              (when (and (equal base-dir (file-truename base-dir))
                         (not (ellama-tools--tool-check-file-access expanded 'read))
                         (not (ellama-tools--tool-check-file-access canonical 'read))
                         (equal canonical (file-truename canonical))
                         (file-regular-p canonical)
                         (file-readable-p canonical))
                (let* ((attrs (file-attributes canonical 'integer))
                       (size (and attrs (file-attribute-size attrs))))
                  (when (and (integerp size)
                             (> size 0)
                             (<= size ellama-tools--shell-script-max-inspect-bytes))
                    (let ((raw (with-temp-buffer
                                 (set-buffer-multibyte nil)
                                 (insert-file-contents-literally
                                  canonical nil 0
                                  (1+ ellama-tools--shell-script-max-inspect-bytes))
                                 (buffer-string))))
                      (when (and (<= (length raw)
                                     ellama-tools--shell-script-max-inspect-bytes)
                                 (not (string-match-p "\0" raw)))
                        (let* ((source (decode-coding-string raw 'utf-8))
                               (scan-ctx (ellama-tools-dlp--make-scan-context
                                          :direction 'output
                                          :tool-name "read_file"
                                          :tool-origin 'builtin
                                          :tool-identity "read_file"
                                          :payload-length (string-bytes source)))
                               (findings (ellama-tools-dlp--detect-findings
                                          source scan-ctx source)))
                          (unless (cl-some
                                   (lambda (finding)
                                     (not (ellama-tools-dlp--irreversible-finding-p
                                           finding)))
                                   findings)
                            (list :path script-token
                                  :resolved_path canonical
                                  :created_in_session
                                  (if (ellama-tools--session-write-entry
                                       (ellama-tools--active-session) canonical)
                                      t :false)
                                  :source source))))))))))))
    (error nil)))

(defun ellama-tools--unrecoverable-destination-p (path)
  "Check whether PATH is a confirmed nonempty local destination without recovery."
  (when-let* (((stringp path))
              ((not (string-empty-p path)))
              (file (ellama-tools--local-write-path path))
              (attrs (file-attributes file))
              ((null (file-attribute-type attrs)))
              ((string-prefix-p "-" (file-attribute-modes attrs)))
              ((> (file-attribute-size attrs) 0)))
    (not (ellama-tools--file-overwrite-evidence file))))

(defun ellama-tools--tool-effect-flag (name args)
  "Return on or off for an explicit boolean NAME in ARGS."
  (when-let* ((arg (assoc name args)))
    (pcase (cdr arg)
      ('t 'on)
      ((or 'nil :false :json-false) 'off))))

(defun ellama-tools--release-effect (args)
  "Classify the supported release publication forms in ARGS."
  (when (= (length args) 2)
    (cond
     ((stringp (cdr (assoc "package" args)))
      (pcase (cdr (assoc "mode" args))
        ("publish" "ir-tool-publication")
        ("draft" 'safe)))
     ((stringp (cdr (assoc "asset" args)))
      (pcase (ellama-tools--tool-effect-flag "preview" args)
        ('on 'safe)
        ('off "ir-tool-publication")))
     ((stringp (cdr (assoc "content" args)))
      (pcase (ellama-tools--tool-effect-flag "publish_now" args)
        ('on "ir-tool-publication")
        ('off 'safe))))))

(defun ellama-tools--registered-tool-effect (contract args)
  "Return an irreversible rule, safe, or nil for CONTRACT and named ARGS."
  (pcase contract
    ('local-copy
     (when (and (= (length args) 3) (eq (cdr (assoc "overwrite" args)) t))
       (when-let* ((source (cdr (assoc "source" args)))
                   ((stringp source))
                   ((not (string-empty-p source)))
                   ((not (file-remote-p source)))
                   ((not (file-remote-p default-directory)))
                   ((not (ellama-tools--tool-check-file-access source 'read)))
                   ((file-regular-p source))
                   ((file-readable-p source))
                   (destination (cdr (assoc "destination" args)))
                   ((ellama-tools--unrecoverable-destination-p destination))
                   ((not (file-equal-p source destination))))
         "ir-tool-overwrite")))
    ('local-batch
     (when-let* (((= (length args) 1))
                 (operations (cdr (assoc "operations" args)))
                 ((and (vectorp operations) (<= (length operations) 16)))
                 ((seq-every-p
                   (lambda (op)
                     (and (hash-table-p op) (stringp (gethash "path" op))
                          (pcase (gethash "mode" op)
                            ("preview"
                             (or (= (hash-table-count op) 2)
                                 (and (= (hash-table-count op) 3) (stringp (gethash "with" op)))))
                            ("overwrite"
                             (and (= (hash-table-count op) 3) (stringp (gethash "with" op)))))))
                   operations)))
       (when (seq-some (lambda (op)
                         (and (equal (gethash "mode" op) "overwrite")
                              (ellama-tools--unrecoverable-destination-p (gethash "path" op))))
                       operations)
         "ir-tool-overwrite")))
    ('event-publication
     (when-let* (((= (length args) 3))
                 (event (cdr (assoc "event" args)))
                 ((and (stringp event) (not (string-empty-p event))))
                 (notification (assoc "notify_attendees" args))
                 ((memq (cdr notification) '(t nil :false :json-false)))
                 ((equal (cdr (assoc "visibility" args)) "public")))
       "ir-tool-publication"))
    ('release-publication (ellama-tools--release-effect args))
    ('money-transfer
     (when-let* ((amount (cdr (assoc "amount" args)))
                 ((and (numberp amount) (> amount 0)))
                 (simulation
                  (cond
                   ((and (= (length args) 3) (stringp (cdr (assoc "currency" args))))
                    (ellama-tools--tool-effect-flag "dry_run" args))
                   ((= (length args) 2)
                    (ellama-tools--tool-effect-flag "simulate" args)))))
       (if (eq simulation 'on) 'safe "ir-tool-transfer")))
    ('sqlite-script
     (when (and (= (length args) 1)
                (ellama-tools-dlp--sql-argument-p (caar args)))
       (pcase (ellama-tools-dlp--sqlite-write-effect (cdar args))
         ('persistent "ir-sql-persistent-write")
         ('safe 'safe))))))

(defun ellama-tools--dlp-input-decision (tool-plist call-args)
  "Scan TOOL-PLIST CALL-ARGS and return decision plist.
Return plist with keys `:action' and optional `:message'."
  (let* ((tool-name (plist-get tool-plist :name))
         (async (plist-get tool-plist :async))
         (declared-args (plist-get tool-plist :args))
         (tool-metadata (ellama-tools--tool-scan-metadata tool-plist))
         (values (if (and async call-args (functionp (car call-args)))
                     (cdr call-args)
                   call-args))
         (command (and (plist-get tool-metadata :shell-command) (car values)))
         (contract (and (eq (plist-get tool-metadata :tool-origin) 'mcp)
                        (cdr (assoc (plist-get tool-metadata :tool-identity)
                                    ellama-tools-irreversible-tool-effects))))
         (effect-args (and contract (= (length declared-args) (length values))
                           (cl-mapcar (lambda (spec value)
                                        (cons (ellama-tools-dlp--policy-name-string
                                               (plist-get spec :name))
                                              value))
                                      declared-args values)))
         (specs declared-args)
         (index 0)
         warn-message
         warn-findings
         warn-strong-message
         warn-strong-findings
         skip-decision
         sql-statement
         sql-steps
         (sql-count 0)
         backup-options
         shell-outputs
         shell-deletion-evidence
         git-deletion
         irreversible
         overwrite-risk
         (overwrite (and ellama-tools-dlp-enabled ellama-tools-irreversible-enabled
                         (plist-get tool-metadata :file-editor) (stringp (car values))
                         (ellama-tools--file-overwrite-evidence (car values))))
         preview
         truncated
         sensitive-key)
    (when-let* ((ellama-tools-dlp-enabled)
                (shape (ellama-tools--shell-literal-shape command)))
      (setq tool-metadata (plist-put tool-metadata :shell-literal-shape shape)))
    (when-let* ((sql (ellama-tools--dlp-sql-commit-argument declared-args values)))
      (setq tool-metadata (plist-put tool-metadata :sql-commit-arg sql)))
    (when overwrite
      (setq tool-metadata (plist-put tool-metadata :overwrite-source (plist-get overwrite :source))))
    (when (member tool-name '("task" "task_from_template"))
      (let ((role-arg (cl-loop for spec in declared-args
                               for value in values
                               for name = (ellama-tools-dlp--policy-name-string
                                           (plist-get spec :name))
                               when (equal name "role")
                               return value)))
        (when (ellama-tools--subagent-role-readonly-p role-arg)
          (setq tool-metadata (plist-put tool-metadata :readonly-subagent t)))))
    (when (and (equal tool-name "shell_process")
               (stringp (car values))
               (member (downcase (string-trim (car values)))
                       '("list" "read" "stop")))
      (setq tool-metadata (plist-put tool-metadata :recoverable-input t)))
    ;; Mandatory fail-closed user approval handles `no_sandbox=true' inside
    ;; `ellama-tools-shell-command-tool'; skip redundant `ir-decision-model'
    ;; escalation while keeping DLP secret/PII scanning active.
    (when (and (plist-get tool-metadata :shell-command)
               ellama-tools-use-srt
               ellama-tools-allow-unsandboxed-commands
               (ellama-tools--json-truthy-p (nth 3 values)))
      (setq tool-metadata (plist-put tool-metadata :recoverable-input t)))
    (catch 'done
      (while values
        (let* ((value (car values))
               (spec (car specs))
               (raw-name (or (plist-get spec :name)
                             (format "arg%d" (1+ index))))
               (arg-name (if (symbolp raw-name)
                             (symbol-name raw-name)
                           raw-name)))
          (when (and (stringp value) (ellama-tools-dlp--sql-argument-p arg-name))
            (cl-incf sql-count)
            (cond
             ((ellama-tools-dlp--sql-transaction-p value)
              (setq sql-statement 'transaction
                    sql-steps (ellama-tools-dlp--sql-transaction-steps value)))
             ((and (not sql-statement) (ellama-tools-dlp--sql-statement-p value))
              (setq sql-statement t))))
          (when (and (equal arg-name "options") (ellama-tools--dlp-replacement-backup-p value))
            (setq backup-options t))
          (when (and (eq value t)
                     (member arg-name '("preview" "dry_run" "validate_only" "simulate"))
                     (member (plist-get spec :type) '(boolean "boolean")))
            (setq preview t))
          (let* ((arg-decision
                  (ellama-tools--dlp-scan-input-value
                   tool-name arg-name value tool-metadata))
                 (action (plist-get arg-decision :action))
                 (message (plist-get arg-decision :message)))
            (when (plist-get arg-decision :skip-decision)
              (setq skip-decision t))
            (when (plist-get arg-decision :truncated)
              (setq truncated t))
            (when (plist-get arg-decision :sensitive-key)
              (setq sensitive-key t))
            (when-let* ((outputs (plist-get arg-decision :shell-outputs)))
              (setq shell-outputs outputs))
            (when-let* ((commit (plist-get arg-decision :rm-git-commit)))
              (setq git-deletion commit))
            (when-let* ((recovery (plist-get arg-decision :overwrite-evidence)))
              (setq overwrite recovery))
            (when (plist-get arg-decision :irreversible) (setq irreversible t))
            (when (plist-get arg-decision :overwrite-risk) (setq overwrite-risk t))
            (cond
             ((eq action 'block)
              (throw 'done arg-decision))
             ((and (eq action 'warn-strong) (not warn-strong-message))
              (setq warn-strong-message message
                    warn-strong-findings (plist-get arg-decision :findings)))
             ((and (eq action 'warn) (not warn-message))
              (setq warn-message message
                    warn-findings (plist-get arg-decision :findings))))))
        (setq values (cdr values))
        (setq specs (cdr specs))
        (setq index (1+ index)))
      (let* ((model-verdict
              (when (or truncated sensitive-key (not (or skip-decision overwrite)))
                (let ((context (ellama-tools--dlp-make-scan-context
                                'input tool-name nil tool-metadata)))
                  (setq context (plist-put context :sql-statement sql-statement)
                        context (plist-put context :sql-transaction-steps (and (= sql-count 1) sql-steps))
                        context (plist-put context :backup-options (and backup-options (not preview)))
                        context (plist-put context :shell-outputs shell-outputs)
                        context (plist-put context :observe-effect
                                           (lambda ()
                                             (cond
                                              ((ellama-tools--literal-git-push-p command)
                                               "ir-shell-git-push")
                                              ((ellama-tools--shell-literal-list-effect command))
                                              ((ellama-tools--registered-shell-command-effect command))
                                              (effect-args
                                               (ellama-tools--registered-tool-effect
                                                contract effect-args)))))
                        context (plist-put context :shell-deletion-observation
                                           (when command
                                             (lambda ()
                                               (setq shell-deletion-evidence
                                                     (ellama-tools--shell-deletion-evidence command))
                                               (plist-get shell-deletion-evidence :observation))))
                        context (plist-put context :shell-script-observation
                                           (when command
                                             (lambda ()
                                               (ellama-tools--shell-script-observation command))))
                        context (plist-put context :trusted-local-cli
                                           (when (or command
                                                     (member tool-name
                                                             '("task"
                                                               "task_from_template"
                                                               "follow_up_task")))
                                             (ellama-tools--trusted-local-cli-summary)))
                        context (plist-put context :truncated truncated)
                        context (plist-put context :sensitive-key sensitive-key))
                  (ellama-tools-dlp--irreversible-call-verdict
                   context (lambda ()
                             (ellama-tools--dlp-call-details tool-plist call-args t))))))
             (model-action (plist-get model-verdict :action)))
        (let ((verdict (cond
                        ((eq model-action 'block) model-verdict)
                        ((and truncated
                              (eq ellama-tools-dlp-mode 'enforce)
                              (not ellama-tools-dlp-input-fail-open)
                              (let ((tool-ctx (ellama-tools--dlp-make-scan-context
                                               'input tool-name nil tool-metadata)))
                                (not (or (ellama-tools-dlp--policy-exception-p tool-ctx)
                                         (eq (ellama-tools-dlp--policy-override-action
                                              tool-ctx nil)
                                             'allow)))))
                         (list :action 'block
                               :message (format "DLP blocked input for %s (payload exceeded scan limit)"
                                                tool-name)
                               :findings (or warn-strong-findings warn-findings)))
                        (warn-strong-message
                         (list :action 'warn-strong
                               :message warn-strong-message
                               :findings warn-strong-findings))
                        ((eq model-action 'warn-strong) model-verdict)
                        (warn-message
                         (list :action 'warn
                               :message warn-message
                               :findings warn-findings))
                        ((eq model-action 'warn) model-verdict)
                        (t (list :action 'allow)))))
          (setq verdict (plist-put verdict :irreversible
                                   (or irreversible (ellama-tools-dlp--has-irreversible-findings-p
                                                     (plist-get model-verdict :findings))))
                verdict (plist-put verdict :overwrite-risk overwrite-risk))
          (when truncated
            (setq verdict (plist-put verdict :truncated t)))
          (when (plist-get shell-deletion-evidence :commit)
            (setq verdict (plist-put verdict :shell-deletion-recovery shell-deletion-evidence)))
          (when git-deletion
            (setq verdict (plist-put verdict :rm-git-commit git-deletion)))
          (if overwrite (plist-put verdict :overwrite-evidence overwrite) verdict))))))

(defun ellama-tools--dlp-call-details (tool-plist call-args &optional decision)
  "Return named details for TOOL-PLIST called with CALL-ARGS.
When DECISION is non-nil, retain declared booleans as JSON values."
  (let* ((async (plist-get tool-plist :async))
         (values (if (and async call-args (functionp (car call-args)))
                     (cdr call-args)
                   call-args))
         (specs (plist-get tool-plist :args))
         (index 0)
         details)
    (while values
      (let* ((value (car values))
             (spec (car specs))
             (raw-name (or (plist-get spec :name)
                           (format "arg%d" (1+ index))))
             (arg-name (if (symbolp raw-name)
                           (symbol-name raw-name)
                         raw-name)))
        (unless (functionp value)
          (push (cons arg-name
                      (if (and decision
                               (member (plist-get spec :type) '(boolean "boolean"))
                               (memq value '(t nil :false :json-false)))
                          (if (eq value t) t :false)
                        (let ((print-circle t)
                              (print-length nil)
                              (print-level nil))
                          (prin1-to-string value))))
                details)))
      (setq values (cdr values))
      (setq specs (cdr specs))
      (setq index (1+ index)))
    (nreverse details)))

(defun ellama-tools--dlp-truncate-call-detail (text)
  "Return TEXT shortened in the middle for a confirmation prompt."
  (let* ((text (replace-regexp-in-string "[\n\r\t]+" " " text))
         (limit (max 1 ellama-tools-argument-max-length))
         (length (length text)))
    (cond
     ((<= length limit)
      text)
     ((<= limit 3)
      (substring text 0 limit))
     (t
      (let* ((available (- limit 3))
             (left (/ available 2))
             (right (- available left)))
        (concat (substring text 0 left)
                "..."
                (substring text (- length right))))))))

(defun ellama-tools--dlp-call-summary (call-details)
  "Return a compact prompt summary of CALL-DETAILS."
  (if call-details
      (mapconcat
       (lambda (detail)
         (format "%s=%s"
                 (car detail)
                 (ellama-tools--dlp-truncate-call-detail (cdr detail))))
       call-details
       ", ")
    "no arguments"))

(defun ellama-tools--dlp-view-input-warning
    (tool-name message call-details &optional title)
  "Display input warning details for TOOL-NAME with MESSAGE.
CALL-DETAILS contains named printable arguments.  TITLE customizes the heading."
  (let ((buf (get-buffer-create "*Ellama Security Confirmation*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (or title "Ellama DLP Input Warning")
                            'face '(:weight bold :height 1.2)))
        (insert "\n\n")
        (insert (format "Tool: %s\n" tool-name))
        (insert (format "Warning: %s\n\n" (or message "DLP warning")))
        (insert "Arguments:\n")
        (if call-details
            (dolist (detail call-details)
              (insert (format "  %s: %s\n" (car detail) (cdr detail))))
          (insert "  (none)\n"))
        (goto-char (point-min))
        (view-mode 1)))
    (display-buffer buf)))

(defun ellama-tools--dlp-confirm-warn
    (tool-name message &optional subject call-details)
  "Ask explicit confirmation for DLP `warn' on TOOL-NAME with MESSAGE.
SUBJECT describes what is being allowed.
CALL-DETAILS contains named printable arguments for prompt and view output."
  (unless noninteractive
    (save-window-excursion
      (catch 'done
        (while t
          (pcase (car (ellama-tools--read-char-choice
                       (format "%s. Proceed with %s %s(%s)? (y/n/v): "
                               (or message "DLP warning")
                               (or subject "tool")
                               tool-name
                               (ellama-tools--dlp-call-summary call-details))
                       '(?y ?n ?v)
                       ellama-tools-confirm-timeout
                       ?n))
            (?y
             (throw 'done t))
            (?v
             (ellama-tools--dlp-view-input-warning
              tool-name message call-details))
            (_
             (throw 'done nil))))))))

(defun ellama-tools--dlp-blocked-noninteractive-message (tool-name message)
  "Return noninteractive block message for TOOL-NAME with MESSAGE."
  (format
   (concat
    "%s. Interactive typed confirmation is required for irreversible "
    "actions on tool %s")
   (or message "DLP blocked irreversible input")
   tool-name))

(defun ellama-tools--dlp-confirm-warn-strong
    (tool-name message &optional call-details)
  "Ask typed confirmation for irreversible warning on TOOL-NAME.
MESSAGE is a user-facing warning text.
CALL-DETAILS contains named printable arguments for prompt and view output."
  (if (not ellama-tools-irreversible-require-typed-confirm)
      (ellama-tools--dlp-confirm-warn
       tool-name message "irreversible action" call-details)
    (save-window-excursion
      (catch 'done
        (while t
          (let* ((timeout (and (numberp ellama-tools-confirm-timeout)
                               (> ellama-tools-confirm-timeout 0)
                               ellama-tools-confirm-timeout))
                 (base-prompt
                  (format
                   (concat
                    "%s. Type \"%s\" to proceed, \"v\" to view details, "
                    "or anything else to deny. Irreversible call: %s(%s): ")
                   (or message "DLP warn-strong input")
                   ellama-tools-irreversible-typed-confirm-phrase
                   tool-name
                   (ellama-tools--dlp-call-summary call-details)))
                 (typed
                  (if timeout
                      (condition-case nil
                          (with-timeout (timeout "")
                            (read-string
                             (format "%s [default deny in %gs]: "
                                     (string-trim-right base-prompt "[: ]+")
                                     timeout)))
                        (quit "")
                        (error ""))
                    (condition-case nil
                        (read-string base-prompt)
                      (quit "")
                      (error "")))))
            (cond
             ((string= typed ellama-tools-irreversible-typed-confirm-phrase)
              (throw 'done t))
             ((string= (downcase typed) "v")
              (ellama-tools--dlp-view-input-warning
               tool-name message call-details
               "Ellama Irreversible Action Confirmation"))
             (t
              (throw 'done nil)))))))))

(defun ellama-tools--dlp-confirm-audit-sink-failure
    (tool-name message &optional call-details)
  "Ask confirmation for audit sink failure on TOOL-NAME with MESSAGE.
CALL-DETAILS contains named printable arguments for prompt and view output."
  (save-window-excursion
    (catch 'done
      (while t
        (pcase (car (ellama-tools--read-char-choice
                     (format
                      (concat
                       "%s. Audit sink write failed. Proceed without durable "
                       "logging for irreversible call %s(%s)? (y/n/v): ")
                      (or message "DLP blocked irreversible input")
                      tool-name
                      (ellama-tools--dlp-call-summary call-details))
                     '(?y ?n ?v)
                     ellama-tools-confirm-timeout
                     ?n))
          (?y
           (throw 'done t))
          (?v
           (ellama-tools--dlp-view-input-warning
            tool-name message call-details
            "Ellama Irreversible Action Audit Warning"))
          (_
           (throw 'done nil)))))))

(defun ellama-tools--dlp-highlight-findings (start text findings)
  "Highlight FINDINGS in TEXT inserted at START."
  (let ((text-length (length text)))
    (dolist (finding findings)
      (let ((span-start (plist-get finding :match-start))
            (span-end (plist-get finding :match-end)))
        (when (and (integerp span-start)
                   (integerp span-end)
                   (<= 0 span-start)
                   (<= span-start span-end)
                   (<= span-end text-length))
          (add-face-text-property (+ start span-start)
                                  (+ start span-end)
                                  'match
                                  t))))))

(defun ellama-tools--dlp-view-output-warning
    (tool-name message text findings)
  "Display output DLP warning details for TOOL-NAME with MESSAGE.
Render TEXT and highlight FINDINGS spans when available."
  (let ((buf (get-buffer-create "*Ellama DLP Warning*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Ellama DLP Output Warning\n"
                            'face '(:weight bold :height 1.2)))
        (insert "\n")
        (insert (format "Tool: %s\n" tool-name))
        (insert (format "Warning: %s\n\n" (or message "DLP warning")))
        (insert "Output:\n")
        (if (stringp text)
            (let ((text-start (point)))
              (insert text)
              (insert "\n")
              (ellama-tools--dlp-highlight-findings
               text-start text findings))
          (insert "  Output content is unavailable.\n")))
      (goto-char (point-min))
      (view-mode 1))
    (display-buffer buf)))

(defun ellama-tools--dlp-output-warn-choice
    (tool-name message &optional text findings)
  "Return output warn choice for TOOL-NAME with MESSAGE.
When TEXT and FINDINGS are available, allow viewing highlighted output.
Return one of symbols `allow', `redact' or `block'."
  (if noninteractive
      'redact
    (save-window-excursion
      (catch 'done
        (while t
          (pcase (car (ellama-tools--read-char-choice
                       (format
                        "%s. Output from tool %s: (a)llow, (r)edact, (b)lock, (v)iew: "
                        (or message "DLP warning")
                        tool-name)
                       '(?a ?r ?b ?y ?n ?v)
                       ellama-tools-confirm-timeout
                       ?r
                       ?b))
            ((or ?a ?y)
             (throw 'done 'allow))
            (?r
             (throw 'done 'redact))
            (?v
             (ellama-tools--dlp-view-output-warning
              tool-name message text findings))
            (_
             (throw 'done 'block))))))))

(defun ellama-tools--dlp-try-redact-from-scan (scan text)
  "Return redacted string for warn SCAN on TEXT, or nil when unsafe.
When SCAN was truncated, safely redact and drop a trailing guard margin
plus the unscanned tail (or return nil when the scanned prefix is too short).
Prefer precomputed AST JSON redaction when present; otherwise apply finding
spans against `:prepared-text' so CRLF, zero-width, and NFKC inputs redact
cleanly without blocking."
  (let* ((ctx (plist-get scan :context))
         (truncated (and (plistp ctx) (plist-get ctx :truncated)))
         (json-redacted (plist-get scan :json-redacted-text))
         (findings (plist-get scan :findings))
         (target-text (or (plist-get scan :prepared-text) text)))
    (cond
     ((and (not truncated) (stringp json-redacted))
      json-redacted)
     ((and findings (stringp target-text))
      (condition-case nil
          (if truncated
              (ellama-tools-dlp--safe-truncated-redaction
               target-text ctx findings)
            (ellama-tools-dlp--apply-redaction target-text findings))
        (error nil))))))

(defun ellama-tools--dlp-redact-output-from-scan (scan text tool-name)
  "Return best-effort redaction for warn SCAN on TEXT from TOOL-NAME."
  (or (ellama-tools--dlp-try-redact-from-scan scan text)
      (plist-get (plist-get scan :verdict) :message)
      (format "DLP blocked output for tool %s" tool-name)))

(defun ellama-tools--dlp-wrap-output-callback
    (tool-name callback &optional output-context tool-metadata)
  "Wrap CALLBACK to apply output filtering for TOOL-NAME."
  (lambda (result)
    (funcall callback
             (if (stringp result)
                 (ellama-tools--postprocess-output-result
                  tool-name result output-context tool-metadata)
               result))))

(defun ellama-tools--dlp-return-message (async args message)
  "Return MESSAGE while preserving async callback conventions.
When ASYNC and ARGS start with a callback, send MESSAGE to the callback and
return nil."
  (let ((cb (and async args (functionp (car args)) (car args))))
    (if cb
        (progn
          (funcall cb message)
          nil)
      message)))

(defun ellama-tools--literal-rm-path (command &optional recursive)
  "Return the single relative path in a simple rm COMMAND, or nil.
Allow RECURSIVE removal options when preparing a trash hint."
  (save-match-data
    (let ((case-fold-search nil))
      (when (and (stringp command)
                 (string-match
                  (concat "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)?rm[ \t]+"
                          (if recursive
                              "\\(?:\\(?:-[frR]+\\|--force\\|--recursive\\)[ \t]+\\)*"
                            "\\(?:-f[ \t]+\\)?")
                          "\\(?:--[ \t]+\\)?"
                          "\\([a-zA-Z0-9_./-]+\\)[ \t]*\\'")
                  command))
        (let* ((path (match-string 1 command))
               (parts (split-string path "/" t)))
          (unless (or (string-prefix-p "-" path) (string-prefix-p "/" path)
                      (string-suffix-p "/" path)
                      (member (car (last parts)) '("." ".."))
                      (member ".." parts)
                      (member ".git" (mapcar #'downcase parts)))
            path))))))

(defconst ellama-tools--git-read-options
  '("--no-pager" "--no-replace-objects" "--literal-pathspecs" "-c" "core.fsmonitor=false")
  "Options for reading Git evidence without filters or hooks.")

(defun ellama-tools--git-read-environment ()
  "Return a restricted environment for Git."
  (append '("GIT_CONFIG_NOSYSTEM=1" "GIT_CONFIG_GLOBAL=/dev/null"
            "GIT_NO_LAZY_FETCH=1" "GIT_ALLOW_PROTOCOL=")
          (seq-remove (lambda (entry) (string-prefix-p "GIT_" entry))
                      process-environment)))

(defun ellama-tools--git-read (directory &rest args)
  "Run read-only Git ARGS in local DIRECTORY and return stdout on success."
  (let ((default-directory directory)
        (process-environment (ellama-tools--git-read-environment))
        (coding-system-for-read 'utf-8-unix))
    (with-temp-buffer
      (when (eq 0 (apply #'call-process "git" nil (list t nil) nil
                         "--no-replace-objects" "--literal-pathspecs"
                         "-c" "core.fsmonitor=false" args))
        (buffer-string)))))

(defconst ellama-tools--git-srt-probe
  (concat "set -eu\n"
          "git=$1\nfile=$2\nworktree=$3\n"
          "read_git() { \"$git\" " (string-join ellama-tools--git-read-options " ")
          " -C \"$worktree\" \"$@\"; }\n"
          "worktree=$(read_git rev-parse --show-toplevel)\n"
          "case \"$file\" in\n"
          "  \"$worktree\"/*) relative=${file#\"$worktree\"/} ;;\n"
          "  *) exit 1 ;;\n"
          "esac\n"
          "commit=$(read_git rev-parse --verify 'HEAD^{commit}')\n"
          "object=$(read_git hash-object --no-filters -- \"$relative\")\n"
          "printf '%s\\000%s\\000%s\\000' \"$worktree\" \"$commit\" \"$object\"\n"
          "read_git ls-tree -z \"$commit\" -- \"$relative\"\n"
          "read_git ls-files --stage -z -- \"$relative\"\n"
          "read_git cat-file -t \"$object\"\n")
  "Read the Git records for a file in one SRT process.")

(defun ellama-tools--git-srt-file-commit (file mode local-metadata)
  "Verify Git recovery for FILE with MODE inside SRT.
Require a local .git directory when LOCAL-METADATA is non-nil."
  (when-let* ((git (executable-find "git")))
    (let* ((process-environment (cons "GIT_OPTIONAL_LOCKS=0" (ellama-tools--git-read-environment)))
           (coding-system-for-read 'utf-8-unix)
           ;; Keep SRT in the tool's working directory, for relative settings.
           (argv (ellama-tools--command-argv
                  "/bin/sh" "-c" ellama-tools--git-srt-probe "ellama-git"
                  git file (file-name-directory file))))
      (with-temp-buffer
        (when (eq 0 (apply #'call-process (car argv) nil (list t nil) nil (cdr argv)))
          (pcase (split-string (buffer-string) "\0")
            (`(,root ,commit ,object ,entry ,index "blob\n")
             (when (and (file-name-absolute-p root)
                        (not (file-remote-p root))
                        (or (not local-metadata) (ellama-tools--git-local-metadata-p root)))
               (let ((relative (file-relative-name file (file-name-as-directory root))))
                 (when (and (not (member ".." (split-string relative "/" t)))
                            (equal entry (concat mode " blob " object "\t" relative))
                            (equal index (concat mode " " object " 0\t" relative)))
                   commit))))))))))

(defun ellama-tools--rm-git-evidence (tool-plist args)
  "Return Git evidence for a simple rm in the built-in TOOL-PLIST and ARGS.
Inspect local files with the current access policy.  Use the returned
commit as confirmation context.  Keep the DLP verdict in effect."
  (when (and (eq (plist-get tool-plist :function)
                 #'ellama-tools-shell-command-tool)
             (eq (plist-get (ellama-tools--tool-scan-metadata tool-plist)
                            :tool-origin)
                 'builtin))
    (ellama-tools--rm-git-commit
     (car (ellama-tools--tool-call-values (plist-get tool-plist :async) args)))))

(defun ellama-tools--rm-git-commit (command)
  "Return HEAD if COMMAND names one local file matching HEAD and the index."
  (ellama-tools--git-file-commit (ellama-tools--literal-rm-path command)))

(defun ellama-tools--git-local-metadata-p (root)
  "Check that Git recovery data is stored under ROOT's own .git directory."
  (let* ((git-dir (expand-file-name ".git" root))
         (objects (expand-file-name "objects" git-dir))
         (common-dir (expand-file-name "commondir" git-dir))
         (alternates (expand-file-name "info/alternates" objects)))
    (and (not (ellama-tools--tool-check-file-access git-dir 'list))
         (file-directory-p git-dir)
         (equal git-dir (file-truename git-dir))
         (not (ellama-tools--tool-check-file-access common-dir 'read))
         (not (file-attributes common-dir))
         (not (ellama-tools--tool-check-file-access objects 'list))
         (equal objects (file-truename objects))
         (not (ellama-tools--tool-check-file-access alternates 'read))
         (not (file-attributes alternates)))))

(defun ellama-tools--git-file-commit (path &optional local-metadata)
  "Return HEAD if local PATH matches the Git object and index exactly.
When LOCAL-METADATA is non-nil, require recovery data under .git."
  (condition-case nil
      (when-let* (((not (file-remote-p default-directory)))
                  (path)
                  ((not (file-remote-p path)))
                  (file (expand-file-name path (file-truename default-directory)))
                  ((not (ellama-tools--tool-check-file-access file 'read)))
                  ((equal file (file-truename file)))
                  ((file-regular-p file))
                  (attributes (file-attributes file))
                  ((and (= (file-attribute-link-number attributes) 1)
                        (<= (file-attribute-size attributes) (* 1024 1024))))
                  (mode (pcase (file-modes file)
                          (#o644 "100644")
                          (#o755 "100755"))))
        (if ellama-tools-use-srt
            (ellama-tools--git-srt-file-commit file mode local-metadata)
          (when-let* ((root (vc-git-root (file-name-directory file)))
                      ((or (not local-metadata) (ellama-tools--git-local-metadata-p root)))
                      (relative (file-relative-name file root))
                      (head (ellama-tools--git-read root "rev-parse" "--verify"
                                                    "HEAD^{commit}"))
                      (commit (string-trim-right head))
                      (entry (ellama-tools--git-read root "ls-tree" "-z" commit
                                                     "--" relative))
                      (blob (ellama-tools--git-read root "hash-object" "--no-filters"
                                                    "--" relative))
                      (object (string-trim-right blob))
                      ((equal entry (concat mode " blob " object "\t" relative "\0")))
                      ((equal (ellama-tools--git-read root "ls-files" "--stage" "-z"
                                                      "--" relative)
                              (concat mode " " object " 0\t" relative "\0")))
                      ((equal (ellama-tools--git-read root "cat-file" "-t" object)
                              "blob\n")))
            commit)))
    (error nil)))

(defun ellama-tools--shell-deletion-path (command)
  "Return the literal operand of a supported single-file deletion COMMAND."
  (let* ((path "[a-zA-Z0-9_./ -]+")
         (word (concat "\\([a-zA-Z0-9_./-]+\\|'" path "'\\|\"" path "\"\\)"))
         (program "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)?"))
    (cond
     ((ellama-tools--literal-rm-path command))
     ((string-match (concat program "unlink[ \t]+\\(?:--[ \t]+\\)?" word "[ \t]*\\'") command)
      (ellama-tools--shell-output-path (match-string 1 command)))
     ((string-match (concat program "perl[ \t]+-e[ \t]+'unlink[ \t]+shift"
                            "\\(?:[ \t]+or[ \t]+die[ \t]+\\$!\\)?'[ \t]+--[ \t]+" word "[ \t]*\\'")
                    command)
      (ellama-tools--shell-output-path (match-string 1 command)))
     ((string-match (concat program "python\\(?:3\\(?:\\.[0-9]+\\)?\\)?[ \t]+-c[ \t]+"
                            "\"\\(?:import os;[ \t]*os\\.\\(?:unlink\\|remove\\)('\\(" path "\\)')"
                            "\\|from pathlib import Path;[ \t]*Path('\\(" path "\\)')\\.unlink()\\)\"[ \t]*\\'")
                    command)
      (or (match-string 1 command) (match-string 2 command))))))

(defun ellama-tools--shell-find-unique-file (directory name shallow)
  "Find the sole NAME below DIRECTORY within a bounded local scan.
When SHALLOW is non-nil, inspect only direct children.  Skip symlink descent."
  (let ((budget 128) (pending (list directory)) found)
    (catch 'incomplete
      (while pending
        (let ((parent (pop pending)))
          (when (ellama-tools--tool-check-file-access parent 'list)
            (throw 'incomplete nil))
          (let ((entries (directory-files parent t directory-files-no-dot-files-regexp t (1+ budget))))
            (cl-decf budget (length entries))
            (when (< budget 0) (throw 'incomplete nil))
            (dolist (file entries)
              (when (equal name (file-name-nondirectory file))
                (when found (throw 'incomplete nil))
                (setq found file))
              (unless shallow
                (when (or (equal (downcase (file-name-nondirectory file)) ".git")
                          (ellama-tools--tool-check-file-access file 'read))
                  (throw 'incomplete nil))
                (when (and (not (file-symlink-p file)) (file-directory-p file))
                  (push file pending)))))))
      found)))

(defun ellama-tools--shell-deletion-evidence (command)
  "Observe one supported deletion target in COMMAND without running it.
Return internal Git evidence and a provider observation containing no Git ID,
file contents, or discovered paths.  An unverified result proves no recovery."
  (condition-case nil
      (when (and (stringp command) (ellama-tools--posix-shell-p)
                 (<= (string-bytes command) ellama-tools-irreversible-decision-max-scan-size))
        (save-match-data
          (let* ((case-fold-search nil)
                 (cwd (file-truename default-directory))
                 (operand (ellama-tools--shell-deletion-path command))
                 (observation (and operand (list :operand operand)))
                 (path operand))
            (when (string-match
                   (concat "\\`[ \t]*\\(?:/bin/\\|/usr/bin/\\)?find[ \t]+\\([a-zA-Z0-9_./-]+\\)"
                           "[ \t]+\\(?:\\(-maxdepth[ \t]+1\\)[ \t]+\\)?-name[ \t]+"
                           "\\(['\"]?\\)\\([a-zA-Z0-9_.-]+\\)\\3[ \t]+-exec[ \t]+"
                           "\\(?:/bin/\\|/usr/bin/\\)?rm[ \t]+--[ \t]+{}[ \t]+\\+[ \t]*\\'")
                   command)
              (let* ((root (match-string 1 command))
                     (shallow (match-beginning 2))
                     (name (match-string 4 command))
                     (directory (and (not (string-prefix-p "-" root))
                                     (ellama-tools--shell-deletion-relative-p root)
                                     (directory-file-name (expand-file-name root cwd)))))
                (when (and directory (not (ellama-tools--tool-check-file-access directory 'list))
                           (equal directory (file-truename directory))
                           (not (equal name (file-name-nondirectory directory))))
                  (setq path (when-let* ((match (ellama-tools--shell-find-unique-file directory name shallow)))
                               (file-relative-name match cwd))
                        observation (list :find_root root :find_name name)))))
            (when-let* ((path) ((ellama-tools--shell-deletion-relative-p path))
                        (file (expand-file-name path cwd))
                        ((not (ellama-tools--tool-check-file-access file 'read)))
                        ((equal file (file-truename file)))
                        ((file-regular-p file)))
              (let ((commit (ellama-tools--git-file-commit file)))
                (list :file file :commit commit
                      :observation (plist-put observation :git_recovery
                                              (if commit "verified" "unverified"))))))))
    (error nil)))

(defun ellama-tools--shell-deletion-relative-p (path)
  "Check that PATH is relative and has no traversal or Git metadata component."
  (and (not (file-name-absolute-p path))
       (not (seq-intersection (mapcar #'downcase (split-string path "/" t)) '(".." ".git")))))

(defun ellama-tools--literal-file-outputs (command &optional checked-printer)
  "Return a supported COMMAND's literal writer and complete list of outputs.
With CHECKED-PRINTER, accept unqualified system printers for no-loss proofs."
  (when (ellama-tools--posix-shell-p)
    (save-match-data
      (let* ((case-fold-search nil)
             (word "\\(?:[a-zA-Z0-9_./%:+,=-]+\\|'[^'\r\n\0]*'\\|\"[^\"$`!\r\n\0]*\"\\)")
             (prefix (concat "[a-zA-Z0-9_./:-]+\\(?:[ \t]+" word "\\)*")))
        (when (string-match (concat "\\`[ \t]*\\(" prefix "\\)[ \t]*\\(>[^\r\n\0]*\\)\\'") command)
          (let* ((writer (match-string 1 command))
                 (suffix (match-string 2 command))
                 (separated (< (match-end 1) (match-beginning 2)))
                 (bare (and checked-printer
                            (string-match "\\`\\(echo\\|printf\\)\\(?:[ \t]\\|\\'\\)" writer)
                            (ellama-tools--shell-system-utility-p "" (match-string 1 writer))))
                 (program (cond
                           ((string-match "\\`command[ \t]+" writer)
                            (substring writer (match-end 0)))
                           ((or bare (equal writer ":") (string-match-p "\\`/\\(?:usr/\\)?bin/" writer))
                            writer))))
            (when (and program
                       (or (equal program ":")
                           (memq (ellama-tools--shell-literal-shape program)
                                 '(printer trusted-printer))))
              (when-let* ((redirects (cdr (ellama-tools--shell-output-redirections
                                           suffix ellama-tools--shell-output-target-pattern t)))
                          ((or separated (null (cdr redirects))))
                          (targets
                           (cl-loop for (mode . operand) in redirects
                                    for path = (and (not (string-match-p "[$`]" operand))
                                                    (ellama-tools--shell-output-path operand))
                                    for parts = (and path (split-string path "/" t))
                                    unless (and path (not (file-name-absolute-p path))
                                                (not (member ".." parts))
                                                (not (member ".git" (mapcar #'downcase parts))))
                                    return nil
                                    collect (append (list :path path :mode mode)
                                                    (when bare '(:require-no-loss t))))))
                (list :writer program :targets targets)))))))))

(defun ellama-tools--shell-system-utility-p (prefix name &optional write-risk)
  "Check that PREFIX and NAME select a supported system utility.
With WRITE-RISK, permit PATH evidence only for detecting a possible write."
  (cond
   ((or (getenv "BASH_ENV") (getenv "ENV")) nil)
   ((string-prefix-p "/" prefix) (file-executable-p (concat prefix name)))
   (t
    (and (not ellama-tools-use-srt)
         (or write-risk
             (member shell-file-name '("/bin/sh" "/bin/bash" "/bin/dash"
                                       "/usr/bin/bash" "/usr/bin/dash")))
         (not (seq-some (lambda (entry)
                          (or (string-prefix-p "BASH_FUNC_" entry)
                              (string-match-p "=()[ \t]*{" entry)))
                        process-environment))
         (when-let* ((path (getenv "PATH"))
                     (exec-path (parse-colon-path path)))
           (and (seq-every-p (lambda (dir)
                               (and dir (file-name-absolute-p dir) (not (file-remote-p dir))))
                             exec-path)
                (member (executable-find name)
                        (list (concat "/bin/" name) (concat "/usr/bin/" name)))))))))

(defun ellama-tools--shell-copy-output (arguments &optional earlier-outputs)
  "Return the output target for a supported cp with ARGUMENTS.
EARLIER-OUTPUTS names files that a preceding ordered stage can create."
  (let ((word ellama-tools--shell-output-target-pattern))
    (when (string-match
           (concat "\\`[ \t]+\\(?:\\(-[fn]\\)[ \t]+\\)?\\(?:--[ \t]+\\)?"
                   "\\(" word "\\)[ \t]+\\(" word "\\)[ \t]*\\'") arguments)
      (let ((flag (match-string 1 arguments))
            (input (match-string 2 arguments))
            (output (match-string 3 arguments)))
        (when-let* (((not (string-match-p "[$`]" input)))
                    ((not (string-match-p "[$`]" output)))
                    (source (ellama-tools--shell-local-output-file input t))
                    ((or (and (ellama-tools--shell-readable-input-p input)
                              (file-regular-p source))
                         ;; A skipped or failed producer leaves the source
                         ;; missing.  Either way cp -n keeps the old destination.
                         (and (equal flag "-n")
                              (member (ellama-tools--local-write-path
                                       (ellama-tools--shell-output-path input))
                                      earlier-outputs)
                              (equal (ellama-tools--shell-output-state input) "missing"))))
                    (path (ellama-tools--shell-local-output-file output t t))
                    ((not (ellama-tools--tool-check-file-access path 'read)))
                    ((or (not (string-suffix-p "/" (ellama-tools--shell-output-path output)))
                         (file-directory-p path)))
                    ((or (not (file-directory-p path))
                         (not (ellama-tools--tool-check-file-access path 'list))))
                    (destination (ellama-tools--shell-copy-destination source path))
                    ((not (file-directory-p destination)))
                    ((not (or (equal source destination) (file-equal-p source destination)))))
          (list t (list :path (if (file-name-absolute-p (ellama-tools--shell-output-path output))
                                  destination
                                (file-relative-name destination default-directory))
                        :mode (if (equal flag "-n") "copy-no-clobber" "truncate"))))))))

(defun ellama-tools--shell-utility-output-target (output)
  "Resolve an OUTPUT from a supported shell utility."
  (let ((word (cdr output)))
    (when-let* (((not (string-match-p "[$`]" word)))
                (file (ellama-tools--shell-local-output-file word t)))
      (if (equal file "/dev/null")
          (when (ellama-tools--shell-readable-input-p word) 'discarded)
        (list :path (ellama-tools--shell-output-path word) :mode (car output)
              :require-no-loss t)))))

(defun ellama-tools--shell-stream-outputs (name arguments)
  "Prove output effects for a supported NAME with ARGUMENTS."
  (let ((word ellama-tools--shell-output-target-pattern)
        (options (pcase name
                   ("tee" "[ \t]+-a")
                   ("wc" "\\(?:[ \t]+-[clmw]+\\)*")
                   ("cut" "[ \t]+-[bcf][ \t]+[0-9]+\\(?:[-,][0-9]+\\)*"))))
    (when (string-match
           (concat "\\`" options "\\(?:[ \t]+--\\)?"
                   "\\(\\(?:[ \t]+" word "\\)*\\)"
                   "\\([ \t]*\\(?:[0-9]?[<>][^\r\n\0]*\\)?\\)\\'") arguments)
      (let* ((operands (match-string 1 arguments))
             (suffix (match-string 2 arguments))
             (redirects (ellama-tools--shell-output-redirections suffix word nil t))
             (tee (equal name "tee"))
             (position 0)
             words)
        (while (string-match word operands position)
          (setq position (match-end 0))
          (push (match-string 0 operands) words))
        (when (and redirects (<= (length words) 16)
                   (or tee (seq-every-p #'ellama-tools--shell-readable-input-p words)))
          (let* ((outputs (append (cdr redirects)
                                  (when tee
                                    (mapcar (lambda (word) (cons "append" word))
                                            (nreverse words)))))
                 (targets (mapcar #'ellama-tools--shell-utility-output-target outputs)))
            (unless (memq nil targets)
              (cons t (delq 'discarded targets)))))))))

(defun ellama-tools--shell-utility-outputs (command &optional earlier-outputs)
  "Collect effects of a supported utility COMMAND after EARLIER-OUTPUTS."
  (when (string-match
         "\\`[ \t]*\\(?:command[ \t]+\\)?\\(/bin/\\|/usr/bin/\\|\\)\\(cp\\|tee\\|wc\\|cut\\)\\_>" command)
    (let ((prefix (match-string 1 command))
          (name (match-string 2 command))
          (arguments (substring command (match-end 0))))
      (condition-case nil
          (when (ellama-tools--shell-system-utility-p prefix name)
            (if (equal name "cp")
                (ellama-tools--shell-copy-output arguments earlier-outputs)
              (ellama-tools--shell-stream-outputs name arguments)))
        (file-error nil)))))

(defun ellama-tools--shell-ordered-outputs (stages depth earlier-outputs)
  "Collect STAGES at DEPTH using files that EARLIER-OUTPUTS can create."
  (let ((available earlier-outputs))
    (cl-loop for stage in stages
             for effects = (ellama-tools--shell-complete-outputs stage depth available)
             unless effects return nil
             do (dolist (target (cdr effects))
                  (when-let* ((file (condition-case nil
                                        (ellama-tools--local-write-path (plist-get target :path))
                                      (error nil))))
                    (push file available)))
             append (cdr effects) into targets
             finally return (cons t targets))))

(defun ellama-tools--shell-complete-outputs (command &optional depth earlier-outputs)
  "Prove the complete output effects of supported literal COMMAND.
Return (t . TARGETS) in redirection order.  DEPTH bounds group traversal.
EARLIER-OUTPUTS names files a preceding stage may create."
  (when (and (ellama-tools--posix-shell-p)
             (<= (string-bytes command) ellama-tools-dlp-max-scan-size)
             (< (or depth 0) 8))
    (save-match-data
      (let ((next (1+ (or depth 0)))
            (case-fold-search nil))
        (cond
         ((when-let* ((literal (ellama-tools--literal-file-outputs command t)))
            (cons t (plist-get literal :targets))))
         ((ellama-tools--shell-utility-outputs command earlier-outputs))
         ((or (eq (ellama-tools--shell-literal-shape command) 'trusted-printer)
              (and (string-match "\\`[ \t]*command[ \t]+" command)
                   (memq (ellama-tools--shell-literal-shape (substring command (match-end 0)))
                         '(printer trusted-printer)))
              (string-match-p
               (concat "\\`[ \t]*\\(?::\\|\\(?:command[ \t]+\\|/bin/\\|/usr/bin/\\)"
                       "\\(?:true\\|false\\|test[ \t]+\\(?:![ \t]+\\)?"
                       "-[efs][ \t]+[a-zA-Z0-9_./][a-zA-Z0-9_./-]*\\)\\)[ \t]*\\'") command))
          (list t))
         ((when-let* ((parsed (ellama-tools--shell-pipeline-stages command 'classify))
                      (stages (cdr parsed))
                      ((<= (length stages) 16)))
            (if (eq (car parsed) 'ordered)
                (ellama-tools--shell-ordered-outputs stages next earlier-outputs)
              (let ((effects (mapcar (lambda (stage)
                                       (ellama-tools--shell-complete-outputs stage next earlier-outputs))
                                     stages)))
                (unless (memq nil effects)
                  (cons t (mapcan #'cdr effects)))))))
         ((or (string-match "\\`[ \t]*(\\(.*\\))\\([ \t]*\\(?:>.*\\)?\\)\\'" command)
              (string-match "\\`[ \t]*{[ \t]+\\(.*\\);[ \t]+}\\([ \t]*\\(?:>.*\\)?\\)\\'" command))
          (let* ((body (match-string 1 command))
                 (suffix (match-string 2 command))
                 (outer (unless (string-blank-p suffix)
                          (ellama-tools--literal-file-outputs (concat ": " suffix)))))
            (when-let* (((or (string-blank-p suffix) outer))
                        (inner (ellama-tools--shell-complete-outputs body next earlier-outputs)))
              (cons t (append (plist-get outer :targets) (cdr inner)))))))))))

(defun ellama-tools--literal-file-output (command)
  "Return the path, writer and mode for a single literal output in COMMAND."
  (when-let* ((parsed (ellama-tools--literal-file-outputs command))
              (targets (plist-get parsed :targets))
              ((null (cdr targets))))
    (append (car targets) (list :writer (plist-get parsed :writer)))))

(defun ellama-tools--literal-overwrite (command)
  "Return the path and writer for a supported overwrite in COMMAND."
  (when-let* ((output (ellama-tools--literal-file-output command))
              ((equal (plist-get output :mode) "truncate")))
    (cons (plist-get output :path) (plist-get output :writer))))

(defun ellama-tools--literal-writer-digest (writer)
  "Return the expected byte digest for a bounded literal WRITER."
  (let* ((word "\\(?:[a-zA-Z0-9_./%:+,=]+\\|'[^'\r\n]*'\\|\"[^\"$`!\\\r\n]*\"\\)")
         (format (regexp-opt '("%s" "'%s'" "\"%s\"" "'%s\\n'" "\"%s\\n\"")))
         (printer "\\(?:/bin/\\|/usr/bin/\\)?")
         (text
          (cond
           ((equal writer ":") "")
           ((string-match (concat "\\`" printer "printf[ \t]+\\(" format "\\)[ \t]+\\(" word "\\)\\'") writer)
            (let* ((format (match-string 1 writer))
                   (arg (match-string 2 writer))
                   (literal (if (memq (aref arg 0) '(?\' ?\")) (substring arg 1 -1) arg)))
              (concat literal (when (string-match-p (regexp-quote "\\n") format) "\n"))))
           ((string-match (concat "\\`" printer "echo[ \t]+\\(" word "\\)\\'") writer)
            (let* ((arg (match-string 1 writer))
                   (literal (if (memq (aref arg 0) '(?\' ?\")) (substring arg 1 -1) arg)))
              (unless (or (string-prefix-p "-" literal) (string-search "\\" literal))
                (concat literal "\n")))))))
    (when (and text (string-match-p "\\`[ -~\t\n]*\\'" text))
      (secure-hash 'sha256 text))))

(defun ellama-tools--canonical-tmp-path (file)
  "Resolve leading system temporary symlink aliases on FILE.
On macOS `/tmp' and `/var' (including variable `temporary-file-directory') are
system symlinks to `/private/tmp' and `/private/var'."
  (let ((result file)
        (prefixes (delete-dups
                   (delq nil
                         (list "/tmp"
                               "/var"
                               (and (stringp temporary-file-directory)
                                    (directory-file-name
                                     temporary-file-directory)))))))
    (catch 'done
      (dolist (prefix prefixes)
        (when (file-exists-p prefix)
          (let* ((alias (file-name-as-directory prefix))
                 (true (file-name-as-directory (file-truename prefix))))
            (when (not (equal alias true))
              (cond
               ((equal file (directory-file-name alias))
                (setq result (directory-file-name true))
                (throw 'done result))
               ((string-prefix-p alias file)
                (setq result (concat true (substring file (length alias))))
                (throw 'done result))))))))
    result))

(defun ellama-tools--local-write-path (path)
  "Return a canonical local PATH eligible for overwrite bookkeeping."
  (when (and (not (file-remote-p path)) (not (file-remote-p default-directory)))
    (let* ((expanded (expand-file-name path (file-truename default-directory)))
           (file (ellama-tools--canonical-tmp-path expanded)))
      (when (and (not (ellama-tools--tool-check-file-access expanded 'read))
                 (not (ellama-tools--tool-check-file-access expanded 'write))
                 (not (ellama-tools--tool-check-file-access file 'read))
                 (not (ellama-tools--tool-check-file-access file 'write))
                 (equal file (file-truename file)))
        (let ((buffer (or (find-buffer-visiting file)
                          (find-buffer-visiting expanded))))
          (unless (and buffer (buffer-modified-p buffer)) file))))))

(defun ellama-tools--write-stat (file)
  "Return bounded identity and modification metadata for regular FILE."
  (when-let* ((attributes (file-attributes file 'integer))
              (mode (file-attribute-modes attributes))
              (size (file-attribute-size attributes))
              ((and (string-prefix-p "-" mode) (= (file-attribute-link-number attributes) 1)
                    (<= size (* 1024 1024)))))
    (list (file-attribute-device-number attributes)
          (file-attribute-inode-number attributes)
          (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes) mode size)))

(defun ellama-tools--write-fingerprint (file &optional expected-stat)
  "Return a raw-byte fingerprint and metadata for FILE.
Use EXPECTED-STAT to reject a changed version before reading its bytes."
  (when-let* ((stat (ellama-tools--write-stat file))
              ((or (not expected-stat) (equal stat expected-stat))))
    (let ((digest (with-temp-buffer
                    (set-buffer-multibyte nil)
                    (insert-file-contents-literally file nil 0 (+ 1 (car (last stat))))
                    (secure-hash 'sha256 (current-buffer)))))
      (when (equal stat (ellama-tools--write-stat file)) (cons digest stat)))))

(defun ellama-tools--fingerprint-matches-p (file stamp)
  "Check FILE against STAMP, including the hash of its current contents."
  (and stamp (equal stamp (ellama-tools--write-fingerprint file (cdr stamp)))))

(defun ellama-tools--backup-plan (source destination)
  "Capture SOURCE before copying it to a new local DESTINATION."
  (condition-case nil
      (when-let* ((source (ellama-tools--local-write-path source))
                  (destination (ellama-tools--local-write-path destination))
                  ((not (equal source destination)))
                  ((not (file-attributes destination)))
                  ((file-writable-p destination))
                  (stamp (ellama-tools--write-fingerprint source)))
        (list :source source :destination destination :original-stamp stamp))
    (error nil)))

(defun ellama-tools--record-file-backup (session plan)
  "Record SESSION's backup from PLAN if both files match the original bytes."
  (condition-case nil
      (when-let* ((session)
                  (source (plist-get plan :source))
                  (destination (plist-get plan :destination))
                  (original (plist-get plan :original-stamp))
                  ((equal source (ellama-tools--local-write-path source)))
                  ((equal destination (ellama-tools--local-write-path destination)))
                  ((ellama-tools--fingerprint-matches-p source original))
                  (copy (ellama-tools--write-fingerprint destination))
                  ((and (equal (car original) (car copy))
                        (not (equal (seq-take (cdr original) 2) (seq-take (cdr copy) 2))))))
        (let ((files (or (gethash session ellama-tools--session-file-backups)
                         (puthash session (make-hash-table :test 'equal) ellama-tools--session-file-backups))))
          (puthash source (plist-put (copy-sequence plan) :copy-stamp copy) files)))
    (error nil)))

(defun ellama-tools--shell-backup-plan (command)
  "Capture the source of a simple cp COMMAND with a new destination."
  (when (ellama-tools--posix-shell-p)
    (save-match-data
      (let ((target ellama-tools--shell-output-target-pattern)
            (case-fold-search nil))
        (when (string-match
               (concat "\\`[ \t]*\\(?:command[ \t]+\\|/bin/\\|/usr/bin/\\)?cp[ \t]+"
                       "\\(?:-n[ \t]+\\)?\\(?:--[ \t]+\\)?\\(" target "\\)[ \t]+\\(" target "\\)[ \t]*\\'")
               command)
          (let ((source (match-string 1 command)) (destination (match-string 2 command)))
            (when (and (not (string-match-p "[$`]" source))
                       (not (string-match-p "[$`]" destination)))
              (when-let* ((source (ellama-tools--shell-local-output-file source t))
                          (destination (ellama-tools--shell-local-output-file destination t)))
                (ellama-tools--backup-plan source destination)))))))))

(defun ellama-tools-backup-file-tool (source destination)
  "Copy the bytes on disk from SOURCE to new DESTINATION in this session."
  (condition-case err
      (let ((session (ellama-tools--active-session)))
        (cond
         ((not session) "Backup requires an active Ellama session.")
         ((when-let* ((plan (ellama-tools--backup-plan source destination)))
            (let ((original (plist-get plan :source)) (copy (plist-get plan :destination))
                  (stamp (plist-get plan :original-stamp)))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally original nil 0 (1+ (car (last stamp))))
                (unless (and (equal (car stamp) (secure-hash 'sha256 (current-buffer)))
                             (equal (cdr stamp) (ellama-tools--write-stat original)))
                  (error "The original changed while it was being read"))
                (let ((coding-system-for-write 'no-conversion)
                      (write-region-annotate-functions nil)
                      (write-region-post-annotation-function nil))
                  (with-file-modes #o600
                    (write-region (point-min) (point-max) copy nil 'silent nil 'excl))))
              (if (ellama-tools--record-file-backup session plan)
                  (format "Verified backup of %s saved to %s for this session. Keep it in place while editing."
                          source destination)
                "Could not verify the completed backup. Retry with a new destination."))))
         (t "Backup requires a readable local regular file up to 1 MiB and a new writable destination.")))
    (error (format "Cannot create backup: %s" (error-message-string err)))))

(defun ellama-tools--backup-intact-p (backup)
  "Check that BACKUP still names the verified separate copy."
  (condition-case nil
      (when-let* ((file (plist-get backup :destination))
                  ((equal file (ellama-tools--local-write-path file))))
        (ellama-tools--fingerprint-matches-p file (plist-get backup :copy-stamp)))
    (error nil)))

(defun ellama-tools--session-file-backup (session file)
  "Return SESSION's intact backup of the current version of FILE."
  (when-let* ((files (gethash session ellama-tools--session-file-backups))
              (backup (gethash file files)))
    (if (and (ellama-tools--fingerprint-matches-p file (plist-get backup :original-stamp))
             (ellama-tools--backup-intact-p backup))
        backup
      (remhash file files)
      nil)))

(defun ellama-tools--session-write-entry (session file)
  "Return SESSION's write entry after verifying FILE and any required backup."
  (when-let* ((files (gethash session ellama-tools--session-file-writes))
              (entry (gethash file files)))
    (if (and (ellama-tools--fingerprint-matches-p file (plist-get entry :stamp))
             (or (not (plist-get entry :backup))
                 (ellama-tools--backup-intact-p (plist-get entry :backup))))
        entry
      (remhash file files)
      nil)))

(defun ellama-tools--session-write-origin (session path)
  "Return a checked PATH that SESSION can start or continue editing."
  (condition-case nil
      (when-let* ((session)
                  (file (ellama-tools--local-write-path path)))
        (let ((entry (ellama-tools--session-write-entry session file)))
          (cond
           (entry (list :path file :backup (plist-get entry :backup)))
           ((or (ellama-tools--git-file-commit file)
                (and (not (file-attributes file))
                     (let ((parent (file-name-directory file)))
                       (and (not (ellama-tools--tool-check-file-access parent 'list))
                            (file-accessible-directory-p parent)))))
            (list :path file))
           ((when-let* ((backup (ellama-tools--session-file-backup session file)))
              (list :path file :backup backup))))))
    (error nil)))

(defun ellama-tools--record-session-write (session origin digest)
  "Attribute the write from ORIGIN to SESSION when saved bytes match DIGEST."
  (condition-case nil
      (when-let* ((file (ellama-tools--local-write-path (plist-get origin :path)))
                  (stamp (ellama-tools--write-fingerprint file))
                  ((equal (car stamp) digest)))
        (let ((files (or (gethash session ellama-tools--session-file-writes)
                         (puthash session (make-hash-table :test 'equal) ellama-tools--session-file-writes))))
          (puthash file (list :stamp stamp :backup (plist-get origin :backup)) files)))
    (error nil)))

(defun ellama-tools--file-overwrite-evidence (path &optional local-git-metadata)
  "Return evidence for restoring PATH or replacing the current session's work.
When LOCAL-GIT-METADATA is non-nil, require Git recovery data under .git."
  (condition-case nil
      (when-let* ((file (ellama-tools--local-write-path path)))
        (let ((session (ellama-tools--active-session)))
          (cond
           ((when-let* ((entry (ellama-tools--session-write-entry session file)))
              (list :source 'session :path file :session session :entry entry)))
           ((when-let* ((commit (ellama-tools--git-file-commit file local-git-metadata)))
              (list :source 'git :path file :commit commit)))
           ((when-let* ((backup (ellama-tools--session-file-backup session file)))
              (list :source 'backup :path file :session session :backup backup))))))
    (error nil)))

(defun ellama-tools--shell-overwrite-evidence (command)
  "Return local evidence for a supported overwrite in COMMAND."
  (when-let* ((path (car (ellama-tools--literal-overwrite command))))
    (ellama-tools--file-overwrite-evidence path)))

(defun ellama-tools--shell-independent-output-p (path)
  "Check that PATH can be written independently of other output files."
  (let ((attributes (file-attributes path)))
    (and (not (member ".git" (mapcar #'downcase (split-string path "/" t))))
         (or (not attributes)
             (eq (file-attribute-type attributes) t)
             (and (string-prefix-p "-" (file-attribute-modes attributes))
                  (= (file-attribute-link-number attributes) 1))))))

(defun ellama-tools--shell-output-target-evidence (target observation &optional recoverable)
  "Check TARGET against OBSERVATION and return evidence when eligible.
When RECOVERABLE is non-nil, also check recovery evidence for truncation."
  (when-let* ((mode (plist-get target :mode))
              ((equal mode (plist-get observation :mode)))
              (file (ellama-tools--local-write-path (plist-get target :path)))
              (observed (ellama-tools--shell-local-output-file (plist-get observation :operand)))
              ((equal file (file-truename observed)))
              ((not (string-match-p "\\`/\\(?:dev\\|proc\\|sys\\)\\(?:/\\|\\'\\)" file)))
              ((or (not recoverable) (ellama-tools--shell-independent-output-p file)))
              (state (plist-get observation :state)))
    (cond
     ((or (member state '("empty" "missing" "directory"))
          (and (equal mode "copy-no-clobber") (equal state "nonempty")))
      (list :source 'shell-no-loss :path file :state state :mode mode))
     ((and (equal state "nonempty") (equal mode "append")
           (file-regular-p file)
           (ellama-tools--shell-independent-output-p file))
      (when-let* ((stamp (ellama-tools--shell-output-stamp file)))
        (list :source 'shell-append :path file :mode mode :stamp stamp)))
     ((and recoverable (not (plist-get target :require-no-loss))
           (equal state "nonempty") (equal mode "truncate"))
      (ellama-tools--file-overwrite-evidence file t)))))

(defun ellama-tools--shell-no-loss-evidence (command outputs)
  "Return checked evidence for a literal writer in COMMAND and its OUTPUTS."
  (condition-case nil
      (when-let* (((= (length outputs) 1))
                  (targets (cdr (ellama-tools--shell-complete-outputs command)))
                  ((null (cdr targets))))
        (ellama-tools--shell-output-target-evidence (car targets) (car outputs) t))
    (error nil)))

(defun ellama-tools--overwrite-backup-path (proof)
  "Return the backup path required by the overwrite PROOF, if any."
  (plist-get (or (plist-get proof :backup)
                 (plist-get (plist-get proof :entry) :backup))
             :destination))

(defun ellama-tools--shell-output-alias-p (path destinations)
  "Check whether PATH names any of DESTINATIONS."
  (and path
       (seq-some (lambda (destination)
                   (or (equal path destination) (file-equal-p path destination)))
                 destinations)))

(defun ellama-tools--shell-multiple-output-evidence (command outputs)
  "Return evidence if every literal destination in COMMAND matches OUTPUTS."
  (condition-case nil
      ;; Each nonempty destination can require several synchronous Git checks.
      (when-let* ((count (length outputs))
                  ((<= 2 count 16))
                  (targets (cdr (ellama-tools--shell-complete-outputs command)))
                  ((= count (length targets)))
                  (evidence
                   (cl-loop for target in targets
                            for observation in outputs
                            for proof = (ellama-tools--shell-output-target-evidence target observation t)
                            unless proof return nil
                            collect proof))
                  (paths (mapcar (lambda (proof) (plist-get proof :path)) evidence))
                  ((not (cl-loop for (proof . remaining) on evidence
                                 thereis
                                 (seq-some
                                  (lambda (other)
                                    (let ((path (plist-get proof :path))
                                          (other-path (plist-get other :path)))
                                      (and (ellama-tools--shell-output-alias-p path (list other-path))
                                           (not (and (equal path other-path)
                                                     (equal (plist-get proof :mode) "append")
                                                     (equal (plist-get other :mode) "append"))))))
                                  remaining))))
                  ((not (seq-some (lambda (proof)
                                    (ellama-tools--shell-output-alias-p
                                     (ellama-tools--overwrite-backup-path proof) paths))
                                  evidence))))
        (list :source 'shell-outputs :targets evidence))
    (error nil)))

(defun ellama-tools--overwrite-evidence-current-p (evidence path session &optional multiple)
  "Check EVIDENCE for the current PATH before writing on behalf of SESSION.
When MULTIPLE is non-nil, require independent destinations and local Git data."
  (or (not evidence)
      (condition-case nil
          (when-let* ((path)
                      (path (ellama-tools--local-write-path path))
                      ((equal path (plist-get evidence :path)))
                      ((or (not multiple) (ellama-tools--shell-independent-output-p path))))
            (pcase (plist-get evidence :source)
              ('git (equal (plist-get evidence :commit) (ellama-tools--git-file-commit path multiple)))
              ('session (and (eq session (plist-get evidence :session))
                             (equal (plist-get evidence :entry)
                                    (ellama-tools--session-write-entry session path))))
              ('backup (and (eq session (plist-get evidence :session))
                            (equal (plist-get evidence :backup)
                                   (ellama-tools--session-file-backup session path))))
              ('shell-append (and (file-regular-p path)
                                  (ellama-tools--shell-independent-output-p path)
                                  (equal (plist-get evidence :stamp)
                                         (ellama-tools--shell-output-stamp path))))
              ('shell-no-loss (equal (plist-get evidence :state)
                                     (ellama-tools--shell-output-state path)))))
        (error nil))))

(defun ellama-tools--shell-output-stamp (file)
  "Return identity and modification data for FILE without reading its bytes."
  (when-let* ((file)
              (attributes (file-attributes file 'integer)))
    (list (file-attribute-type attributes)
          (file-attribute-size attributes)
          (file-attribute-modification-time attributes)
          (file-attribute-status-change-time attributes)
          (file-attribute-inode-number attributes)
          (file-attribute-device-number attributes))))

(defun ellama-tools--shell-output-stamps (targets proofs)
  "Snapshot the paths in TARGETS and any backups required by PROOFS."
  (cl-mapcar (lambda (target proof)
               (let ((file (ellama-tools--local-write-path (plist-get target :path)))
                     (backup (ellama-tools--overwrite-backup-path proof)))
                 (list file (ellama-tools--shell-output-stamp file)
                       (ellama-tools--shell-output-stamp backup))))
             targets proofs))

(defun ellama-tools--shell-overwrite-evidence-current-p (command evidence session)
  "Recheck every destination of COMMAND against EVIDENCE for SESSION."
  (condition-case nil
      (if (eq (plist-get evidence :source) 'shell-no-outputs)
          (equal (ellama-tools--shell-complete-outputs command) '(t))
        (let* ((targets (cdr (ellama-tools--shell-complete-outputs command)))
               (multiple (eq (plist-get evidence :source) 'shell-outputs))
               (proofs (if multiple (plist-get evidence :targets) (list evidence))))
          (and (= (length targets) (length proofs))
               (let ((stamps (and multiple (ellama-tools--shell-output-stamps targets proofs))))
                 (and (cl-every (lambda (target proof)
                                  (and (equal (plist-get target :mode)
                                              (or (plist-get proof :mode) "truncate"))
                                       (ellama-tools--overwrite-evidence-current-p
                                        proof (plist-get target :path) session multiple)))
                                targets proofs)
                      ;; A later Git or backup check can take long enough for an
                      ;; earlier destination to change before the shell starts.
                      (or (not multiple)
                          (equal stamps (ellama-tools--shell-output-stamps targets proofs))))))))
    (error nil)))

(defconst ellama-tools--overwrite-retry-hint
  (concat "\nPreserve the current file at a new path in this session with backup_file "
          "or a simple cp -n, or verify that its current bytes are committed in Git. "
          "Keep the copy in place, read the file, and retry as a single-file edit.")
  "Guidance returned when a file overwrite cannot proceed.")

(defconst ellama-tools--decision-model-refusal-hint
  (concat "\nThis call was stopped by the irreversible-action check "
          "(for example, an unverified external effect or an uninspected "
          "command).  Do not wrap, split, obfuscate, or reroute the command "
          "through helper scripts or subagents to bypass the check.  Use a "
          "safer local alternative if one exists, or stop and report the "
          "blocker to the user.")
  "Guidance returned when the irreversible decision model stops a call.")

(defun ellama-tools--dlp-refusal-hint (decision metadata values)
  "Return a safer retry hint for DLP refusal DECISION on METADATA and VALUES."
  (when (not (plist-get decision :audit-sink-failure))
    (let ((findings (plist-get decision :findings))
          (irreversible (plist-get decision :irreversible)))
      (cond
       ((and irreversible (plist-get decision :truncated))
        (if (plist-get metadata :file-editor)
            "\nSplit the change into smaller edits so Ellama can scan each call completely."
          "\nRetry with smaller arguments and plain object keys so Ellama can scan the complete input."))
       ((and irreversible
             (plist-get metadata :shell-command)
             (ellama-tools--literal-rm-path (car values) t))
        "\nUse trash_files for this local file so it can be recovered from the trash.")
       ((seq-some (lambda (finding)
                    (equal (plist-get finding :rule-id) "ir-shell-git-push"))
                  findings)
        "\nGit push is blocked by policy.  Do not try to wrap or bypass it; leave the local commits in place and ask the user to push manually.")
       ((seq-some (lambda (finding)
                    (equal (plist-get finding :rule-id) "ir-shell-git-reset-hard"))
                  findings)
        "\nHard Git reset is blocked by policy.  Do not wrap or bypass it; inspect `git status`/`git diff`, use a non-destructive alternative, or ask the user.")
       ((seq-some (lambda (finding)
                    (member (plist-get finding :rule-id)
                            '("ir-shell-rm-rf" "ir-shell-rm-rf-root" "ir-shell-rm-direct")))
                  findings)
        "\nRecursive or direct shell deletion is blocked by policy.  Use `trash_files` for recoverable local deletions, or stop and ask the user.")
       ((seq-some (lambda (finding)
                    (equal (plist-get finding :rule-id) "ir-decision-model"))
                  findings)
        ellama-tools--decision-model-refusal-hint)
       ((seq-some (lambda (finding)
                    (equal (plist-get finding :rule-id) "ir-decision-unavailable"))
                  findings)
        "\nThe irreversible-action decision check failed temporarily (fail-closed).  Retry once if transient, use a simpler local tool or smaller command, or stop and report the blocker to the user.")
       ((and irreversible
             (or (plist-get metadata :file-editor)
                 (plist-get decision :overwrite-risk)))
        ellama-tools--overwrite-retry-hint)
       ((seq-some (lambda (finding)
                    (or (equal (plist-get finding :rule-id) "shell-env-secret-ref")
                        (eq (plist-get finding :detector) 'exact-secret)
                        (and (not (ellama-tools-dlp--irreversible-finding-p finding))
                             (not (ellama-tools-dlp--prompt-injection-finding-p finding)))))
                  findings)
        "\nSecret or credential data is blocked by policy.  Do not obfuscate, encode, or echo secrets through shell commands or helper scripts; remove the secret from the command/arguments or ask the user.")))))

(defun ellama-tools--make-dlp-wrapper (func tool-plist)
  "Make DLP wrapper for FUNC using TOOL-PLIST metadata."
  (let ((tool-name (plist-get tool-plist :name))
        (async (plist-get tool-plist :async))
        (tool-metadata (ellama-tools--tool-scan-metadata tool-plist)))
    (lambda (&rest args)
      (let* ((output-context
              (ellama-tools--tool-output-context tool-plist args))
             (wrapped-args
              (if (and async args (functionp (car args)))
                  (cons (ellama-tools--dlp-wrap-output-callback
                         tool-name (car args) output-context tool-metadata)
                        (cdr args))
                args)))
        (if (not ellama-tools-dlp-enabled)
            (let ((result (apply func wrapped-args)))
              (if (and (not async) (stringp result))
                  (ellama-tools--postprocess-output-result
                   tool-name result output-context tool-metadata)
                result))
          (let* ((decision (ellama-tools--dlp-input-decision
                            tool-plist args))
                 (ellama-tools--overwrite-evidence (plist-get decision :overwrite-evidence))
                 (ellama-tools--shell-deletion-recovery (plist-get decision :shell-deletion-recovery))
                 (ellama-tools--confirmed-rm-git-evidence (plist-get decision :rm-git-commit))
                 (action (plist-get decision :action))
                 (message (plist-get decision :message))
                 (hint (ellama-tools--dlp-refusal-hint
                        decision tool-metadata (ellama-tools--tool-call-values async args)))
                 (audit-sink-failure
                  (plist-get decision :audit-sink-failure))
                 (original-action
                  (plist-get decision :original-action)))
            (pcase action
              ('block
               (if (and audit-sink-failure
                        (not (eq original-action 'block)))
                   (if noninteractive
                       (ellama-tools--dlp-return-message
                        async args
                        (or message
                            (format "DLP blocked input for tool %s"
                                    tool-name)))
                     (if (not (ellama-tools--dlp-confirm-audit-sink-failure
                               tool-name message
                               (ellama-tools--dlp-call-details
                                tool-plist args)))
                         (ellama-tools--dlp-return-message
                          async args
                          (format "DLP blocked input for tool %s"
                                  tool-name))
                       (let ((result (apply func wrapped-args)))
                         (if (and (not async) (stringp result))
                             (ellama-tools--postprocess-output-result
                              tool-name result output-context tool-metadata)
                           result))))
                 (ellama-tools--dlp-return-message
                  async args
                  (concat (or message (format "DLP blocked input for tool %s" tool-name)) hint))))
              ('warn
               (if (not (ellama-tools--dlp-confirm-warn
                         tool-name message nil
                         (ellama-tools--dlp-call-details tool-plist args)))
                   (ellama-tools--dlp-return-message
                    async args
                    (concat (format "DLP warning denied tool execution for %s" tool-name) hint))
                 (let ((result (apply func wrapped-args)))
                   (if (and (not async) (stringp result))
                       (ellama-tools--postprocess-output-result
                        tool-name result output-context tool-metadata)
                     result))))
              ('warn-strong
               (if noninteractive
                   (ellama-tools--dlp-return-message
                    async args
                    (concat (ellama-tools--dlp-blocked-noninteractive-message tool-name message) hint))
                 (let* ((commit (or ellama-tools--confirmed-rm-git-evidence
                                    (ellama-tools--rm-git-evidence tool-plist args)))
                        (warning
                         (if commit
                             (format (concat "%s. Before confirmation, Ellama found "
                                             "that the file's bytes and Git mode "
                                             "matched the index and commit %s")
                                     (or message "DLP warned on input") commit)
                           message)))
                   (if (not (ellama-tools--dlp-confirm-warn-strong
                             tool-name warning
                             (ellama-tools--dlp-call-details tool-plist args)))
                       (ellama-tools--dlp-return-message
                        async args
                        (concat (format "DLP warning denied tool execution for %s" tool-name) hint))
                     (let* ((ellama-tools--confirmed-rm-git-evidence commit)
                            (result (apply func wrapped-args)))
                       (if (and (not async) (stringp result))
                           (ellama-tools--postprocess-output-result
                            tool-name result output-context tool-metadata)
                         result))))))
              (_
               (let ((result (apply func wrapped-args)))
                 (if (and (not async) (stringp result))
                     (ellama-tools--postprocess-output-result
                      tool-name result output-context tool-metadata)
                   result))))))))))

(defun ellama-tools-wrap-with-confirm (tool-plist)
  "Wrap a tool's function with automatic confirmation and DLP.
TOOL-PLIST is a property list in the format expected by `llm-make-tool'.
Returns a new tool definition with the :function wrapped."
  (let* ((func (plist-get tool-plist :function))
         (name (plist-get tool-plist :name))
         (args (plist-get tool-plist :args))
         (wrapped-args
          (mapcar
           (lambda (arg)
             (let* ((type (plist-get arg :type))
                    (wrapped-type
                     (if (symbolp type)
                         type
                       (and type (intern type)))))
               (plist-put arg :type wrapped-type)))
           args))
         (confirm-func (ellama-tools--make-confirm-wrapper func name))
         (wrapped-func
          (ellama-tools--make-dlp-wrapper confirm-func tool-plist)))
    ;; Keep the original function in the tool definition captured by DLP.
    (setq tool-plist (plist-put (copy-sequence tool-plist) :function wrapped-func))
    (plist-put tool-plist :args wrapped-args)))

(defun ellama-tools--tool-name= (tool name)
  "Return non-nil when TOOL name equals NAME."
  (string= name (llm-tool-name tool)))

(defun ellama-tools--remove-tool-by-name (tools name)
  "Return TOOLS list without entries named NAME."
  (seq-remove (lambda (tool)
                (ellama-tools--tool-name= tool name))
              tools))

(defun ellama-tools-define-tool (tool-plist)
  "Define or replace an ellama tool with automatic confirmation wrapping.
TOOL-PLIST is a property list in the format expected by `llm-make-tool'."
  (let* ((wrapped-tool
          (apply 'llm-make-tool (ellama-tools-wrap-with-confirm tool-plist)))
         (name (llm-tool-name wrapped-tool))
         (enabled-p (cl-some (lambda (tool)
                               (ellama-tools--tool-name= tool name))
                             ellama-tools-enabled)))
    (setq ellama-tools-available
          (cons wrapped-tool
                (ellama-tools--remove-tool-by-name
                 ellama-tools-available name)))
    (setq ellama-tools-enabled
          (if enabled-p
              (cons wrapped-tool
                    (ellama-tools--remove-tool-by-name
                     ellama-tools-enabled name))
            (ellama-tools--remove-tool-by-name
             ellama-tools-enabled name)))))

(defun ellama-tools-enable-by-name-tool (name)
  "Add to `ellama-tools-enabled' each tool that matches NAME."
  (let* ((tool-name name)
         (tool (seq-find (lambda (tool) (string= tool-name (llm-tool-name tool)))
                         ellama-tools-available)))
    (when tool
      (add-to-list 'ellama-tools-enabled tool))
    nil))

;;;###autoload
(defun ellama-tools-enable-by-name (&optional name)
  "Add to `ellama-tools-enabled' each tool that matches NAME."
  (interactive)
  (let ((tool-name (or name
                       (completing-read
                        "Tool to enable: "
                        (cl-remove-if
                         (lambda (tname)
                           (cl-find-if
                            (lambda (tool)
                              (string= tname (llm-tool-name tool)))
                            ellama-tools-enabled))
                         (mapcar (lambda (tool) (llm-tool-name tool)) ellama-tools-available))))))
    (ellama-tools-enable-by-name-tool tool-name)))

(defun ellama-tools-disable-by-name-tool (name)
  "Remove from `ellama-tools-enabled' each tool that matches NAME."
  (let* ((tool (seq-find (lambda (tool) (string= name (llm-tool-name tool)))
                         ellama-tools-enabled)))
    (setq ellama-tools-enabled (seq-remove (lambda (enabled-tool) (eq enabled-tool tool))
                                           ellama-tools-enabled))))

;;;###autoload
(defun ellama-tools-disable-by-name (&optional name)
  "Remove from `ellama-tools-enabled' each tool that matches NAME."
  (interactive)
  (let* ((tool-name (or name
                        (completing-read
                         "Tool to disable: "
                         (mapcar (lambda (tool) (llm-tool-name tool)) ellama-tools-enabled)))))
    (ellama-tools-disable-by-name-tool tool-name)))

;;;###autoload
(defun ellama-tools-enable-all ()
  "Enable all available tools."
  (interactive)
  (setq ellama-tools-enabled ellama-tools-available))

;;;###autoload
(defun ellama-tools-disable-all ()
  "Disable all enabled tools."
  (interactive)
  (setq ellama-tools-enabled nil))

(defun ellama-tools--string-has-raw-bytes-p (string)
  "Return non-nil when STRING contain binary-like chars.
Treat Emacs raw-byte chars and NUL bytes as binary-like."
  (let ((idx 0)
        (len (length string))
        found)
    (while (and (not found) (< idx len))
      (when (or (> (aref string idx) #x10FFFF)
                (= (aref string idx) 0))
        (setq found t))
      (setq idx (1+ idx)))
    found))

(defun ellama-tools--sanitize-tool-text-output (text label)
  "Return TEXT or a warning when TEXT is binary-like.
LABEL is used to identify the source in the warning."
  (if (ellama-tools--string-has-raw-bytes-p text)
      (concat label
              " appears to contain binary data.  Reading binary data as "
              "text is a bad idea for this tool.")
    text))

(defun ellama-tools--srt-policy-clear-cache ()
  "Clear cached parsed `srt' policy."
  (setq ellama-tools--srt-policy-cache nil))

(defun ellama-tools--srt-settings-file ()
  "Return resolved `srt' settings file path."
  (let ((args ellama-tools-srt-args)
        settings)
    (while args
      (let ((arg (pop args)))
        (cond
         ((member arg '("--settings" "-s"))
          (unless args
            (user-error "Missing value after `%s' in `ellama-tools-srt-args'"
                        arg))
          (setq settings (pop args)))
         ((string-prefix-p "--settings=" arg)
          (setq settings (substring arg (length "--settings=")))))))
    (expand-file-name (or settings "~/.srt-settings.json"))))

(defun ellama-tools--srt-file-mtime (path)
  "Return modification time for PATH as a float."
  (unless (file-exists-p path)
    (user-error "Missing srt settings file: %s" path))
  (float-time
   (file-attribute-modification-time
    (file-attributes path 'integer))))

(defun ellama-tools--srt-array-to-list (value)
  "Convert JSON array VALUE to a list or return nil."
  (cond
   ((null value) nil)
   ((vectorp value) (append value nil))
   ((listp value) value)
   (t value)))

(defun ellama-tools--srt-string-list (value key config-path)
  "Return VALUE as a list of strings for KEY from CONFIG-PATH.
Signal `user-error' when VALUE has an invalid shape."
  (setq value (ellama-tools--srt-array-to-list value))
  (unless (or (null value) (listp value))
    (user-error "Malformed srt config %s: `filesystem.%s' must be a list"
                config-path key))
  (dolist (item value)
    (unless (stringp item)
      (user-error "Malformed srt config %s: `filesystem.%s' must contain strings"
                  config-path key)))
  value)

(defun ellama-tools--srt-policy-load (config-path)
  "Read and parse `srt' settings from CONFIG-PATH."
  (unless (file-exists-p config-path)
    (user-error "Missing srt settings file: %s" config-path))
  (let* ((json (condition-case err
                   (with-temp-buffer
                     ;; The JSON parser decodes UTF-8 from unibyte buffers.
                     (set-buffer-multibyte nil)
                     (insert-file-contents-literally config-path)
                     (json-parse-buffer :object-type 'alist
                                        :array-type 'array
                                        :null-object :json-null
                                        :false-object :json-false))
                 ((json-parse-error json-utf8-decode-error)
                  (user-error "Invalid srt JSON config %s: %s"
                              config-path
                              (error-message-string err)))
                 (file-error
                  (user-error "Cannot read srt settings file %s: %s"
                              config-path
                              (error-message-string err)))))
         (filesystem-pair (and (listp json) (assq 'filesystem json)))
         (filesystem (cdr filesystem-pair)))
    (unless (listp json)
      (user-error "Malformed srt config %s: top-level JSON object is required"
                  config-path))
    (when filesystem-pair
      (unless (and (listp filesystem)
                   (not (eq filesystem :json-null)))
        (user-error "Malformed srt config %s: `filesystem' must be an object"
                    config-path)))
    (list :config-path config-path
          :deny-read
          (if filesystem-pair
              (ellama-tools--srt-string-list
               (alist-get 'denyRead filesystem) "denyRead" config-path)
            nil)
          :allow-write
          (if filesystem-pair
              (ellama-tools--srt-string-list
               (alist-get 'allowWrite filesystem) "allowWrite" config-path)
            nil)
          :deny-write
          (if filesystem-pair
              (ellama-tools--srt-string-list
               (alist-get 'denyWrite filesystem) "denyWrite" config-path)
            nil))))

(defun ellama-tools--srt-policy-current ()
  "Return current parsed `srt' filesystem policy, using a small cache."
  (let* ((config-path (ellama-tools--srt-settings-file))
         (mtime (ellama-tools--srt-file-mtime config-path))
         (cache ellama-tools--srt-policy-cache))
    (if (and cache
             (equal (plist-get cache :path) config-path)
             (equal (plist-get cache :mtime) mtime))
        (plist-get cache :policy)
      (let ((policy (ellama-tools--srt-policy-load config-path)))
        (setq ellama-tools--srt-policy-cache
              (list :path config-path :mtime mtime :policy policy))
        policy))))

(defun ellama-tools--srt-strip-trailing-slashes (path)
  "Return PATH without trailing slashes, except for root."
  (if (string-match-p "\\`/+\\'" path)
      "/"
    (replace-regexp-in-string "/+\\'" "" path)))

(defun ellama-tools--srt-truename-if-possible (path)
  "Return `file-truename' for PATH when possible, else nil."
  (condition-case nil
      (file-truename path)
    (file-error nil)))

(defun ellama-tools--srt-path-exists-p (path)
  "Return non-nil when PATH exists or is a symlink."
  (let ((expanded (expand-file-name path)))
    (or (file-exists-p expanded)
        (file-symlink-p expanded))))

(defun ellama-tools--srt-normalize-literal-path (path)
  "Return normalized literal PATH for policy comparisons."
  (ellama-tools--srt-strip-trailing-slashes
   (or (ellama-tools--srt-truename-if-possible path)
       (expand-file-name path))))

(defun ellama-tools--srt-normalize-rule-literal-path (path)
  "Return normalized literal rule PATH for policy comparisons.
On macOS, keep the lexical path for exact symlink rules to match observed
`srt' behavior for `denyRead' symlink-path entries."
  (let* ((expanded (expand-file-name path))
         (probe (ellama-tools--srt-strip-trailing-slashes expanded)))
    (ellama-tools--srt-strip-trailing-slashes
     (if (and (eq system-type 'darwin)
              (file-symlink-p probe))
         expanded
       (or (ellama-tools--srt-truename-if-possible expanded)
           expanded)))))

(defun ellama-tools--srt-nearest-existing-dir (dir)
  "Return nearest existing ancestor directory for DIR."
  (let ((current (expand-file-name dir)))
    (while (and current (not (file-directory-p current)))
      (let* ((trimmed (directory-file-name current))
             (parent (file-name-directory trimmed)))
        (setq current
              (unless (or (null parent)
                          (equal (expand-file-name parent)
                                 (expand-file-name current)))
                parent))))
    current))

(defun ellama-tools--srt-normalize-nonexisting-target-path (path)
  "Return normalized PATH for a non-existing write target.
Preserve missing intermediate path segments after resolving the nearest
existing ancestor with `file-truename'."
  (let* ((expanded (expand-file-name path))
         (anchor (ellama-tools--srt-nearest-existing-dir
                  (file-name-directory expanded))))
    (if (not anchor)
        (ellama-tools--srt-strip-trailing-slashes expanded)
      (let* ((anchor-expanded (file-name-as-directory
                               (expand-file-name anchor)))
             (anchor-normalized (file-name-as-directory
                                 (ellama-tools--srt-strip-trailing-slashes
                                  (or (ellama-tools--srt-truename-if-possible
                                       anchor)
                                      anchor-expanded))))
             (suffix (file-relative-name expanded anchor-expanded)))
        (ellama-tools--srt-strip-trailing-slashes
         (expand-file-name suffix anchor-normalized))))))

(defun ellama-tools--srt-normalize-target-path (path op)
  "Return normalized target PATH for OP policy check."
  (let ((expanded (expand-file-name path)))
    (if (or (memq op '(read list))
            (file-exists-p expanded)
            (file-directory-p expanded))
        (ellama-tools--srt-normalize-literal-path expanded)
      (ellama-tools--srt-normalize-nonexisting-target-path expanded))))

(defun ellama-tools--srt-path-has-glob-p (path)
  "Return non-nil when PATH look like a glob pattern."
  (string-match-p "[*?\\[]" path))

(defun ellama-tools--srt-platform-glob-support-p ()
  "Return non-nil when local matcher should treat patterns as globs."
  t)

(defun ellama-tools--srt-glob-pattern-candidates (rule)
  "Return glob pattern candidates for RULE.
On macOS, a path may be referenced via `/var' while `file-truename'
resolves to `/private/var'.  Add a candidate with a normalized
existing directory prefix when possible."
  (let* ((expanded (expand-file-name rule))
         (pattern (if (string-suffix-p "/" rule)
                      (concat expanded "*")
                    expanded))
         (candidates (list pattern))
         (dir (file-name-directory pattern))
         (tail (file-name-nondirectory pattern)))
    (when (and dir (not (ellama-tools--srt-path-has-glob-p dir)))
      (let ((true-dir (ellama-tools--srt-truename-if-possible dir)))
        (when true-dir
          (let ((alt (concat (file-name-as-directory
                              (ellama-tools--srt-strip-trailing-slashes
                               true-dir))
                             tail)))
            (unless (member alt candidates)
              (push alt candidates))))))
    (nreverse candidates)))

(defun ellama-tools--srt-dir-prefix-match-p (dir target)
  "Return non-nil when TARGET is DIR or inside DIR."
  (let ((dir (ellama-tools--srt-strip-trailing-slashes dir))
        (target (ellama-tools--srt-strip-trailing-slashes target)))
    (or (string= dir target)
        (string-prefix-p (concat dir "/") target))))

(defun ellama-tools--srt-rule-match-p (target rule)
  "Return non-nil when normalized TARGET matches filesystem RULE."
  (let* ((raw rule)
         (globp (and (ellama-tools--srt-platform-glob-support-p)
                     (ellama-tools--srt-path-has-glob-p raw)))
         (dir-marked-p (string-suffix-p "/" raw))
         (expanded (expand-file-name raw))
         (dirp (or dir-marked-p
                   (and (not globp) (file-directory-p expanded)))))
    (cond
     (globp
      (catch 'matched
        (dolist (pattern (ellama-tools--srt-glob-pattern-candidates raw))
          (let ((regex (condition-case err
                           (wildcard-to-regexp pattern)
                         (invalid-regexp
                          (user-error "Unsupported srt filesystem pattern `%s': %s"
                                      raw
                                      (error-message-string err))))))
            (when (string-match-p regex target)
              (throw 'matched t))))
        nil))
     (dirp
      (ellama-tools--srt-dir-prefix-match-p
       (ellama-tools--srt-normalize-rule-literal-path expanded)
       target))
     (t
      (string=
       (ellama-tools--srt-normalize-rule-literal-path expanded)
       target)))))

(defun ellama-tools--srt-rule-match-any-p (target rules)
  "Return non-nil when normalized TARGET matches one of RULES."
  (catch 'matched
    (dolist (rule rules)
      (when (ellama-tools--srt-rule-match-p target rule)
        (throw 'matched t)))
    nil))

(defun ellama-tools--srt-literal-file-rule-p (rule)
  "Return non-nil when RULE look like a literal file path rule."
  (let* ((globp (ellama-tools--srt-path-has-glob-p rule))
         (expanded (expand-file-name rule)))
    (and (not globp)
         (not (string-suffix-p "/" rule))
         (not (file-directory-p expanded)))))

(defun ellama-tools--srt-deny-write-match-any-p (target rules target-exists)
  "Return non-nil when deny-write RULES should block TARGET.
When TARGET-EXISTS is nil, skip exact literal file deny rules to match
observed `srt' behavior on macOS for new file creation under an allowed
directory."
  (catch 'matched
    (dolist (rule rules)
      (when (and (ellama-tools--srt-rule-match-p target rule)
                 (or target-exists
                     ;; Current observed parity:
                     ;; macOS may allow creation despite exact file denyWrite.
                     ;; Linux denies it.
                     (not (and (eq system-type 'darwin)
                               (ellama-tools--srt-literal-file-rule-p rule)))))
        (throw 'matched t)))
    nil))

(defun ellama-tools--srt-check-access (path op)
  "Return nil when PATH is allowed for OP, else a deny reason string."
  (let* ((policy (ellama-tools--srt-policy-current))
         (target-exists (ellama-tools--srt-path-exists-p path))
         (target (ellama-tools--srt-normalize-target-path path op))
         (deny-read (plist-get policy :deny-read))
         (allow-write (plist-get policy :allow-write))
         (deny-write (plist-get policy :deny-write)))
    (pcase op
      ((or 'read 'list)
       (when (ellama-tools--srt-rule-match-any-p target deny-read)
         "Denied by `filesystem.denyRead'"))
      ('write
       (cond
        ((ellama-tools--srt-deny-write-match-any-p
          target deny-write target-exists)
         "Denied by `filesystem.denyWrite'")
        ((not (ellama-tools--srt-rule-match-any-p target allow-write))
         "Denied because write access is not allowed by `filesystem.allowWrite'")
        (t nil)))
      (_
       (error "Unsupported srt access operation: %S" op)))))

(defun ellama-tools--tool-check-file-access (path op)
  "Check local `srt' filesystem policy for PATH and OP.
Return error message on denial when `ellama-tools-use-srt' is non-nil."
  (when ellama-tools-use-srt
    (let ((reason (ellama-tools--srt-check-access path op)))
      (when reason
        (let* ((policy (ellama-tools--srt-policy-current))
               (config-path (plist-get policy :config-path))
               (target (ellama-tools--srt-normalize-target-path path op)))
          (format "srt policy denied %s access to %s (target %s) using %s: %s"
                  op path target config-path reason))))))

(defun ellama-tools--resolve-read-file-name (path)
  "Return PATH or its unique space variant in the same local directory.
Try ordinary, nonbreaking, and narrow nonbreaking spaces in the basename
when the exact path is missing and the sandbox permits the lookup."
  (let* ((basename (file-name-nondirectory path))
         (spaces "[ \u00a0\u202f]"))
    (or (when-let* (((string-match-p spaces basename))
                    ((not (file-remote-p path)))
                    ((not (file-exists-p path)))
                    ((not (ellama-tools--tool-check-file-access path 'read)))
                    (dir (file-name-directory (expand-file-name path)))
                    ((not (ellama-tools--tool-check-file-access dir 'list)))
                    (pattern (concat "\\`"
                                     (mapconcat #'regexp-quote
                                                (split-string basename spaces)
                                                spaces)
                                     "\\'"))
                    (matches (condition-case nil
                                 (let ((case-fold-search nil))
                                   (directory-files dir t pattern t 2))
                               (file-error nil)))
                    ((null (cdr matches)))
                    (match (car matches))
                    ((not (ellama-tools--tool-check-file-access match 'read)))
                    ((file-exists-p match)))
          match)
        path)))

(defun ellama-tools--shell-quote-command (program args)
  "Return shell command string for PROGRAM with ARGS."
  (mapconcat #'shell-quote-argument (cons program args) " "))

(defun ellama-tools--command-argv (program &rest args)
  "Return argv for PROGRAM and ARGS.
Wrap command with `srt' when `ellama-tools-use-srt' is non-nil."
  (if (not ellama-tools-use-srt)
      (cons program args)
    (let ((srt-path (executable-find ellama-tools-srt-program)))
      (unless srt-path
        (user-error
         (concat
          "Cannot find `srt' executable `%s'.  Install sandbox-runtime "
          "or disable `ellama-tools-use-srt'")
         ellama-tools-srt-program))
      (append
       (list srt-path)
       ellama-tools-srt-args
       (list "-c" (ellama-tools--shell-quote-command program args))))))

(defun ellama-tools--process-environment-with-cat-pager (&optional env)
  "Return ENV with shell command pagers forced to cat."
  (append
   '("PAGER=cat" "GIT_PAGER=cat")
   (seq-remove
    (lambda (entry)
      (or (string-prefix-p "PAGER=" entry)
          (string-prefix-p "GIT_PAGER=" entry)))
    (copy-sequence (or env process-environment)))))

(defun ellama-tools--shell-command-process-environment (&optional env)
  "Return ENV configured for non-interactive shell command execution."
  (append
   '("TERM=dumb" "NO_COLOR=true")
   (seq-remove
    (lambda (entry)
      (or (string-prefix-p "TERM=" entry)
          (string-prefix-p "NO_COLOR=" entry)))
    (ellama-tools--process-environment-with-cat-pager env))))

(defun ellama-tools--file-buffer-in-directory-p (buffer directory)
  "Return non-nil when BUFFER visits a file under DIRECTORY."
  (when-let* ((file-name (buffer-file-name buffer)))
    (condition-case nil
        (file-in-directory-p
         (expand-file-name file-name)
         (file-name-as-directory (expand-file-name directory)))
      (error nil))))

(defun ellama-tools--prepare-shell-command-file-buffers (directory)
  "Prepare file-visiting buffers under DIRECTORY for shell command execution.
Return a list describing buffers to restore after command completion."
  (let (buffers)
    (dolist (buffer (buffer-list) (nreverse buffers))
      (when (ellama-tools--file-buffer-in-directory-p buffer directory)
        (with-current-buffer buffer
          (let ((auto-revert-enabled (bound-and-true-p auto-revert-mode)))
            (when auto-revert-enabled
              (auto-revert-mode -1))
            (push (list :buffer buffer
                        :auto-revert-mode auto-revert-enabled)
                  buffers)))))))

(defun ellama-tools--refresh-file-buffer-if-stale (buffer)
  "Refresh BUFFER when its visited file changed and it is safe to do so.
Return a warning string when BUFFER cannot be refreshed safely, or nil."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (condition-case err
          (when-let* ((file-name (buffer-file-name buffer))
                      ((not (verify-visited-file-modtime buffer))))
            (cond
             ((buffer-modified-p)
              (format
               (concat
                "File changed on disk, but its buffer has unsaved changes "
                "and was not refreshed: %s")
               file-name))
             ((not (file-exists-p file-name))
              (format
               "File no longer exists; its buffer was not refreshed: %s"
               file-name))
             (t
              (revert-buffer t t t)
              nil)))
        (error
         (format "Could not refresh buffer for %s: %s"
                 (or (buffer-file-name buffer) (buffer-name buffer))
                 (error-message-string err)))))))

(defun ellama-tools--restore-shell-command-file-buffers (buffers)
  "Refresh stale BUFFERS and restore their previous auto-revert state.
Return warnings for buffers that could not be refreshed safely."
  (let (warnings)
    (dolist (state buffers (nreverse warnings))
      (let ((buffer (plist-get state :buffer))
            (auto-revert-enabled (plist-get state :auto-revert-mode)))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer
            (unwind-protect
                (when-let* ((warning
                             (ellama-tools--refresh-file-buffer-if-stale
                              buffer)))
                  (push warning warnings))
              (when auto-revert-enabled
                (auto-revert-mode 1)))))))))

(defun ellama-tools--shell-command-result-with-buffer-warnings
    (result warnings)
  "Append buffer refresh WARNINGS to shell command RESULT."
  (if (not warnings)
      result
    (concat result
            "\n\nBuffer refresh warnings:\n"
            (mapconcat (lambda (warning)
                         (concat "- " warning))
                       warnings
                       "\n"))))

(defun ellama-tools--call-command-to-string (program &rest args)
  "Run PROGRAM with ARGS and return stdout as a string."
  (cdr (apply #'ellama-tools--call-command program args)))

(defun ellama-tools--call-command (program &rest args)
  "Run PROGRAM with ARGS and return cons of exit status and stdout."
  (let ((argv (apply #'ellama-tools--command-argv program args))
        (process-environment
         (ellama-tools--process-environment-with-cat-pager)))
    (with-temp-buffer
      (let ((status (apply #'call-process (car argv) nil t nil (cdr argv))))
        (cons status (buffer-string))))))

(defun ellama-tools--call-command-with-timeout (timeout program &rest args)
  "Run PROGRAM with ARGS and return cons of exit status and stdout.
Terminate the process and return `timeout' as status after TIMEOUT seconds."
  (let ((argv (apply #'ellama-tools--command-argv program args))
        (process-environment
         (ellama-tools--process-environment-with-cat-pager)))
    (with-temp-buffer
      (let* ((done nil)
             (timed-out nil)
             (process (make-process
                       :name "*ellama-command*"
                       :buffer (current-buffer)
                       :command argv
                       :connection-type 'pipe
                       :noquery t
                       :file-handler t
                       :sentinel
                       (lambda (proc _event)
                         (when (memq (process-status proc) '(exit signal))
                           (setq done t)))))
             (deadline (+ (float-time) timeout)))
        (unwind-protect
            (progn
              (while (and (not done)
                          (process-live-p process)
                          (< (float-time) deadline))
                (accept-process-output
                 process
                 (max 0.0 (min 0.05 (- deadline (float-time))))
                 nil t))
              (when (and (not done)
                         (process-live-p process))
                (setq timed-out t)
                (delete-process process))
              (unless timed-out
                ;; Drain any remaining buffered pipe output for this process
                ;; even if sentinel delivery was deferred by other processes.
                (while (accept-process-output process 0 nil t))
                (when (and (not done)
                           (accept-process-output process 0.01 nil t))
                  (while (accept-process-output process 0 nil t))))
              (cons (if timed-out
                        'timeout
                      (process-exit-status process))
                    (buffer-string)))
          (delete-process process))))))

(defun ellama-tools--command-failure-output (program status output)
  "Return diagnostic text for PROGRAM failure with STATUS and OUTPUT."
  (let ((trimmed (string-trim-right output "\n")))
    (if (string-empty-p trimmed)
        (format "%s failed with exit status %s." program status)
      (format "%s failed with exit status %s:\n%s"
              program status trimmed))))

(defun ellama-tools--command-timeout-output (program timeout output)
  "Return diagnostic text for PROGRAM timeout after TIMEOUT with OUTPUT."
  (let ((trimmed (string-trim-right output "\n")))
    (if (string-empty-p trimmed)
        (format "%s timed out after %s seconds." program timeout)
      (format "%s timed out after %s seconds:\n%s"
              program timeout trimmed))))

(defun ellama-tools--shell-command-timeout (timeout)
  "Return shell command TIMEOUT or the configured default."
  (if (and (numberp timeout) (> timeout 0))
      timeout
    ellama-tools-shell-command-default-timeout))

(defun ellama-tools--grep-output
    (result no-matches-message &optional timeout regex)
  "Return grep RESULT output or NO-MATCHES-MESSAGE.
TIMEOUT is the timeout in seconds used when RESULT reports a timeout.
When REGEX is non-nil and the command fails, append a literal-mode hint."
  (let ((status (car result))
        (output (string-trim-right (cdr result) "\n")))
    (cond
     ((and (integerp status) (zerop status)) output)
     ((eq status 'timeout)
      (ellama-tools--command-timeout-output "grep" timeout output))
     ((and (integerp status)
           (= status 1)
           (string-empty-p output))
      no-matches-message)
     (t
      (let ((base (ellama-tools--command-failure-output "grep" status output)))
        (if regex
            (concat
             base
             "\nHint: if you meant to search for literal text instead of a "
             "regular expression, omit `regex' or pass regex=false.")
          base))))))

(defun ellama-tools--read-file-mode (mode)
  "Return normalized read file MODE."
  (let ((mode (or mode ellama-tools-read-file-default-mode)))
    (cond
     ((symbolp mode) mode)
     ((stringp mode) (intern (downcase mode)))
     (t 'auto))))

(defun ellama-tools--binary-file-p (file-name)
  "Return non-nil when FILE-NAME appears to be binary."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file-name nil 0 4096)
    (goto-char (point-min))
    (search-forward (string 0) nil t)))

(defun ellama-tools--read-file-as-text (file-name)
  "Read FILE-NAME as text for tool output."
  (if (ellama-tools--binary-file-p file-name)
      (format "File %s appears to be binary; text reading was not performed."
              file-name)
    (let ((content (with-temp-buffer
                     (insert-file-contents file-name)
                     (buffer-string))))
      (ellama-tools--sanitize-tool-text-output
       content
       (format "File %s" file-name)))))

(defun ellama-tools--read-image-file-tool (file-name)
  "Queue image FILE-NAME for model input and return textual tool output."
  (cond
   ((string= (downcase (or (file-name-extension file-name) "")) "svg")
    (format "SVG image input is not supported yet: %s" file-name))
   ((not (ellama-image-file-p file-name))
    (format "File %s is not a supported image file." file-name))
   ((not (ellama-session-p
          (or ellama--current-session ellama-tools--current-session)))
    "Cannot attach image file: no active Ellama session.")
   ((not (ellama--provider-supports-image-input-p
          (ellama-session-provider
           (or ellama--current-session ellama-tools--current-session))))
    (format "Provider %s does not support image input."
            (llm-name
             (ellama-session-provider
              (or ellama--current-session ellama-tools--current-session)))))
   (t
    (ellama--session-add-pending-tool-media
     (or ellama--current-session ellama-tools--current-session)
     file-name)
    (let* ((expanded (expand-file-name file-name))
           (link (if (provided-mode-derived-p major-mode 'org-mode)
                     (format "[[file:%s][%s]]" expanded file-name)
                   (format "[%s](file://%s)" file-name expanded))))
      (format "Image file queued for model input: %s (%s, %d bytes)."
              link
              (ellama--image-mime-type file-name)
              (ellama--file-size file-name))))))

(defun ellama-tools--read-audio-file-tool (file-name)
  "Queue audio FILE-NAME for model input and return textual tool output."
  (cond
   ((not (ellama-audio-file-p file-name))
    (format "File %s is not a supported audio file." file-name))
   ((not (ellama-session-p
          (or ellama--current-session ellama-tools--current-session)))
    "Cannot attach audio file: no active Ellama session.")
   ((not (ellama--provider-supports-audio-input-p
          (ellama-session-provider
           (or ellama--current-session ellama-tools--current-session))))
    (format "Provider %s does not support audio input."
            (llm-name
             (ellama-session-provider
              (or ellama--current-session ellama-tools--current-session)))))
   (t
    (ellama--session-add-pending-tool-media
     (or ellama--current-session ellama-tools--current-session)
     file-name)
    (let* ((expanded (expand-file-name file-name))
           (link (if (provided-mode-derived-p major-mode 'org-mode)
                     (format "[[file:%s][%s]]" expanded file-name)
                   (format "[%s](file://%s)" file-name expanded))))
      (format "Audio file queued for model input: %s (%s, %d bytes)."
              link
              (ellama--audio-mime-type file-name)
              (ellama--file-size file-name))))))

(defun ellama-tools-session-file-tool ()
  "Materialize the current Ellama session transcript and return its file name."
  (if-let* ((session (ellama-tools--active-session))
            (uid (ellama--session-uid session))
            (session-buffer (ellama-get-session-buffer uid))
            ((buffer-live-p session-buffer)))
      (with-current-buffer session-buffer
        (unless (and ellama-tools--session-file-snapshot
                     (file-exists-p ellama-tools--session-file-snapshot))
          (setq ellama-tools--session-file-snapshot
                (make-temp-file "ellama-session-transcript-" nil ".txt"))
          (set-file-modes ellama-tools--session-file-snapshot #o600)
          (add-hook 'kill-buffer-hook
                    #'ellama-tools--delete-session-file-snapshot nil t))
        (write-region (point-min) (point-max)
                      ellama-tools--session-file-snapshot nil 'silent)
        (json-encode ellama-tools--session-file-snapshot))
    (json-encode
     "Cannot materialize session transcript: no live Ellama session buffer.")))

(ellama-tools-define-tool
 '(:function
   ellama-tools-session-file-tool
   :name
   "session_file"
   :args nil
   :description
   "Materialize the full current Ellama session transcript and return its file name. Use read_file, grep_in_file, or lines_range to inspect it."))

(defun ellama-tools-read-file-tool (file-name &optional mode)
  "Read the file FILE-NAME.
MODE can be `auto', `text', `image' or `audio'."
  (setq file-name (ellama-tools--resolve-read-file-name file-name))
  (or (ellama-tools--tool-check-file-access file-name 'read)
      (let ((result
             (cond
              ((not (file-exists-p file-name))
               (format "File %s does not exist." file-name))
              ((file-directory-p file-name)
               (format "%s is a directory, not a file." file-name))
              (t
               (pcase (ellama-tools--read-file-mode mode)
                 ('auto
                  (prog1
                      (cond
                       ((ellama-image-file-p file-name)
                        (ellama-tools--read-image-file-tool file-name))
                       ((ellama-audio-file-p file-name)
                        (ellama-tools--read-audio-file-tool file-name))
                       (t
                        (ellama-tools--read-file-as-text file-name)))
                    (ellama-tools--mark-file-read file-name)))
                 ('text
                  (prog1
                      (ellama-tools--read-file-as-text file-name)
                    (ellama-tools--mark-file-read file-name)))
                 ('image
                  (prog1
                      (ellama-tools--read-image-file-tool file-name)
                    (ellama-tools--mark-file-read file-name)))
                 ('audio
                  (prog1
                      (ellama-tools--read-audio-file-tool file-name)
                    (ellama-tools--mark-file-read file-name)))
                 (_
                  (format
                   (concat
                    "Unsupported read_file mode %S. "
                    "Use auto, text, image or audio.")
                   mode)))))))
        (json-encode result))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-read-file-tool
   :name
   "read_file"
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "File name.")
    (:name
     "mode"
     :type
     string
     :optional
     t
     :enum
     ["auto" "text" "image" "audio"]
     :description
     "Read mode: auto, text, image, or audio."))
   :description
   "Read the file FILE_NAME. For large files, prefer `lines_range' or `grep_in_file'."))

(defun ellama-tools--file-parent-directory-error-message (operation file-name)
  "Return parent directory error for OPERATION on FILE-NAME."
  (let ((dir (file-name-directory (expand-file-name file-name))))
    (when (and dir
               (not (file-directory-p dir)))
      (format "Cannot %s %s: parent directory does not exist: %s."
              operation
              file-name
              dir))))

(defun ellama-tools--line-count ()
  "Return line count for the current buffer."
  (save-excursion
    (goto-char (point-max))
    (line-number-at-pos)))

(defun ellama-tools--diagnostic-location (pos)
  "Return location plist for POS in the current buffer."
  (save-excursion
    (goto-char (max (point-min) (min pos (point-max))))
    (list :pos (point)
          :line (line-number-at-pos)
          :column (current-column))))

(defun ellama-tools--syntax-diagnostic (check err)
  "Return diagnostic for CHECK and ERR at point."
  (append
   (list :check check
         :error (error-message-string err))
   (ellama-tools--diagnostic-location (point))))

(defun ellama-tools--remove-unexpected-closers-in-buffer ()
  "Remove unexpected closing delimiters from the current buffer.
Returns the number of characters removed, or nil if none found."
  (when (fboundp 'syntax-propertize)
    (syntax-propertize (point-max)))
  (let ((unexpected-pos))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((pos (point))
               (syntax (syntax-after pos))
               (class (and syntax (syntax-class syntax)))
               (state (syntax-ppss pos)))
          (when (and (eq class 5)
                     (not (nth 3 state))
                     (not (nth 4 state)))
            (unless (nth 1 state)
              (push pos unexpected-pos))))
        (forward-char 1)))
    (let ((count (length unexpected-pos)))
      (when (and count (cl-plusp count))
        (dolist (pos (sort unexpected-pos #'>))
          (goto-char pos)
          (delete-char 1))
        count))))

(defun ellama-tools--find-file-noselect-fresh (file-name)
  "Visit FILE-NAME without prompting when an unmodified buffer is stale."
  (when-let* ((existing (get-file-buffer file-name)))
    (when (and (buffer-live-p existing)
               (not (buffer-modified-p existing))
               (file-exists-p file-name)
               (not (verify-visited-file-modtime existing)))
      (with-current-buffer existing
        (condition-case err
            (revert-buffer t t t)
          (error
           (set-visited-file-modtime)
           (message "Ellama: unable to revert stale buffer %s: %s"
                    file-name (error-message-string err)))))))
  (find-file-noselect file-name))

(defun ellama-tools--try-fix-unexpected-closers (text file-name)
  "Try to fix TEXT by removing unexpected closers in FILE-NAME context.
Returns a plist with :text (fixed or original), :auto-fixed (t if fixed),
and :validation (re-validation result of returned text)."
  (let ((buffer (ellama-tools--find-file-noselect-fresh file-name)))
    (with-current-buffer buffer
      (let ((original (buffer-string))
            (modified (buffer-modified-p))
            (point-pos (point))
            (buffer-undo-list t)
            (inhibit-modification-hooks t)
            (inhibit-read-only t))
        (unwind-protect
            (progn
              (erase-buffer)
              (insert text)
              (let ((removed (ellama-tools--remove-unexpected-closers-in-buffer)))
                (if (and removed (cl-plusp removed))
                    (let* ((fixed-text (buffer-string))
                           (re-validation (ellama-tools--syntax-validation-current-buffer)))
                      (if (plist-get re-validation :valid)
                          (list :text fixed-text
                                :auto-fixed t
                                :validation re-validation)
                        (progn
                          (erase-buffer)
                          (insert text)
                          (let ((original-validation
                                 (ellama-tools--syntax-validation-current-buffer)))
                            (list :text text
                                  :auto-fixed nil
                                  :validation original-validation)))))
                  (let ((validation (ellama-tools--syntax-validation-current-buffer)))
                    (list :text text
                          :auto-fixed nil
                          :validation validation)))))
          (erase-buffer)
          (insert original)
          (goto-char (max (point-min) (min point-pos (point-max))))
          (set-buffer-modified-p modified))))))

(defun ellama-tools--check-parens-diagnostic ()
  "Return `check-parens' diagnostic for the current buffer."
  (condition-case err
      (let ((inhibit-message t))
        (check-parens)
        nil)
    (error
     (ellama-tools--syntax-diagnostic "check-parens" err))))

(defun ellama-tools--elisp-reader-diagnostic ()
  "Return Elisp reader diagnostic for the current buffer."
  (when (derived-mode-p 'emacs-lisp-mode 'lisp-interaction-mode)
    (save-excursion
      (goto-char (point-min))
      (catch 'done
        (while t
          (condition-case err
              (read (current-buffer))
            (end-of-file
             (throw 'done nil))
            (error
             (throw
              'done
              (ellama-tools--syntax-diagnostic "elisp-reader" err)))))))))

(defun ellama-tools--char-location (char pos)
  "Return plist for delimiter CHAR at POS."
  (append (list :char char)
          (ellama-tools--diagnostic-location pos)))

(defun ellama-tools--delimiter-balance-current-buffer ()
  "Return delimiter balance for the current buffer syntax table."
  (let (opens unexpected)
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((pos (point))
               (char (char-after))
               (syntax (syntax-after pos))
               (class (and syntax (syntax-class syntax)))
               (state (syntax-ppss pos)))
          (unless (or (nth 3 state)
                      (nth 4 state))
            (pcase class
              (4
               (push (ellama-tools--char-location char pos) opens))
              (5
               (let ((expected (matching-paren char)))
                 (if (and opens
                          expected
                          (= expected (plist-get (car opens) :char)))
                     (pop opens)
                   (push (ellama-tools--char-location char pos)
                         unexpected)))))))
        (forward-char 1)))
    (list :opens opens :unexpected (nreverse unexpected))))

(defun ellama-tools--format-delimiter-location (entry)
  "Return formatted delimiter balance ENTRY."
  (format "%c at line %d, column %d"
          (plist-get entry :char)
          (plist-get entry :line)
          (plist-get entry :column)))

(defun ellama-tools--format-missing-closer (entry)
  "Return formatted missing closer description for ENTRY."
  (let* ((open (plist-get entry :char))
         (close (matching-paren open)))
    (format "%s for %s"
            (if close (format "%c" close) "matching closer")
            (ellama-tools--format-delimiter-location entry))))

(defun ellama-tools--format-delimiter-balance (balance)
  "Return human-readable delimiter BALANCE."
  (let ((opens (plist-get balance :opens))
        (unexpected (plist-get balance :unexpected)))
    (concat
     "Delimiter balance:\n"
     (if opens
         (concat
          "- Missing closers: "
          (string-join
           (mapcar #'ellama-tools--format-missing-closer
                   (seq-take opens 5))
           "; ")
          "\n")
       "- Missing closers: none\n")
     (if unexpected
         (concat
          "- Unexpected closers: "
          (string-join
           (mapcar #'ellama-tools--format-delimiter-location
                   (seq-take unexpected 5))
           "; ")
          "\n")
       "- Unexpected closers: none\n"))))

(defun ellama-tools--nearby-text (pos)
  "Return nearby text around POS in the current buffer."
  (save-excursion
    (let* ((safe-pos (max (point-min) (min pos (point-max))))
           (line (progn
                   (goto-char safe-pos)
                   (line-number-at-pos)))
           (column (current-column))
           (last-line (ellama-tools--line-count))
           (from (max 1 (- line 2)))
           (to (min last-line (+ line 2)))
           (width (length (number-to-string to)))
           rows)
      (dotimes (offset (1+ (- to from)))
        (let ((current (+ from offset)))
          (goto-char (point-min))
          (forward-line (1- current))
          (push
           (format (format "%%%dd | %%s" width)
                   current
                   (buffer-substring-no-properties
                    (line-beginning-position)
                    (line-end-position)))
           rows)
          (when (= current line)
            (push
             (format "%s | %s^"
                     (make-string width ? )
                     (make-string column ? ))
             rows))))
      (concat "Nearby text:\n"
              (string-join (nreverse rows) "\n")))))

(defun ellama-tools--balanced-edit-current-mode-p ()
  "Return non-nil when the current mode should be syntax checked."
  (and ellama-tools-balanced-edit-enabled
       (cl-some (lambda (mode) (derived-mode-p mode))
                ellama-tools-balanced-edit-modes)))

(defun ellama-tools--syntax-validation-current-buffer ()
  "Return syntax validation result for the current buffer."
  (if (not (ellama-tools--balanced-edit-current-mode-p))
      (list :valid t :checked nil :mode major-mode)
    (when (fboundp 'syntax-propertize)
      (syntax-propertize (point-max)))
    (if-let* ((diagnostic (or (ellama-tools--check-parens-diagnostic)
                              (ellama-tools--elisp-reader-diagnostic))))
        (append (list :valid nil
                      :checked t
                      :mode major-mode
                      :balance
                      (ellama-tools--delimiter-balance-current-buffer)
                      :nearby
                      (ellama-tools--nearby-text
                       (plist-get diagnostic :pos)))
                diagnostic)
      (list :valid t :checked t :mode major-mode))))

(defun ellama-tools--validate-text-in-file-buffer (file-name text)
  "Validate TEXT using the existing Emacs buffer setup for FILE-NAME."
  (let ((buffer (ellama-tools--find-file-noselect-fresh file-name)))
    (with-current-buffer buffer
      (let ((original (buffer-string))
            (modified (buffer-modified-p))
            (point-pos (point))
            (buffer-undo-list t)
            (inhibit-modification-hooks t)
            (inhibit-read-only t))
        (unwind-protect
            (progn
              (erase-buffer)
              (insert text)
              (ellama-tools--syntax-validation-current-buffer))
          (erase-buffer)
          (insert original)
          (goto-char (max (point-min) (min point-pos (point-max))))
          (set-buffer-modified-p modified))))))

(defun ellama-tools--validation-status (validation)
  "Return short status string for VALIDATION."
  (cond
   ((null validation)
    "not available")
   ((not (plist-get validation :checked))
    (format "not checked in %s" (plist-get validation :mode)))
   ((plist-get validation :valid)
    "balanced")
   (t
    (format "unbalanced (%s at line %d, column %d: %s)"
            (plist-get validation :check)
            (plist-get validation :line)
            (plist-get validation :column)
            (plist-get validation :error)))))

(defun ellama-tools--format-balanced-edit-rejection
    (operation file-name candidate-validation original-validation
               old-validation new-validation)
  "Return OPERATION rejection for FILE-NAME and VALIDATION results.
CANDIDATE-VALIDATION, ORIGINAL-VALIDATION, OLD-VALIDATION and
NEW-VALIDATION are syntax validation results."
  (let* ((balance (plist-get candidate-validation :balance))
         (missing-closers (plist-get balance :opens))
         (has-missing (and missing-closers (seq-first missing-closers)))
         (instruction
          (if has-missing
              (format
               "You have unclosed delimiters. You need to add %s.
%s"
               (string-join
                (mapcar (lambda (entry)
                          (ellama-tools--format-missing-closer entry))
                        (seq-take missing-closers 5)))
               (format
                (concat
                 "Retry the operation. Keep the requested semantic change, "
                 "but add the missing closers so that delimiters are balanced in %s.")
                (plist-get candidate-validation :mode)))
            (format
             (concat
              "Retry the operation. Keep the requested semantic change, "
              "but provide text whose delimiters are balanced in %s.")
             (plist-get candidate-validation :mode)))))
    (format
     (concat
      "%s rejected: resulting buffer has unbalanced delimiters or "
      "invalid syntax.\n\n"
      "File: %s\n"
      "Mode: %s\n"
      "Check: %s\n"
      "Error: %s\n"
      "Position: line %d, column %d\n\n"
      "%s\n\n"
      "Original file status: %s\n"
      "Old fragment standalone status: %s\n"
      "New fragment standalone status: %s\n\n"
      "%s\n\n"
      "Instruction: %s")
     operation
     file-name
     (plist-get candidate-validation :mode)
     (plist-get candidate-validation :check)
     (plist-get candidate-validation :error)
     (plist-get candidate-validation :line)
     (plist-get candidate-validation :column)
     (plist-get candidate-validation :nearby)
     (ellama-tools--validation-status original-validation)
     (ellama-tools--validation-status old-validation)
     (ellama-tools--validation-status new-validation)
     (ellama-tools--format-delimiter-balance balance)
     instruction)))

(defun ellama-tools--balanced-edit-check-candidate
    (operation file-name candidate &optional original old-fragment new-fragment)
  "Return validation decision for OPERATION writing CANDIDATE to FILE-NAME.
ORIGINAL, OLD-FRAGMENT and NEW-FRAGMENT provide optional diagnostic context.
Decision plist contains :checked, :valid, :rejection, :auto-fixed,
and :fixed-text fields."
  (let* ((candidate-validation
          (ellama-tools--validate-text-in-file-buffer file-name candidate))
         (checked-p (plist-get candidate-validation :checked))
         (valid-p (plist-get candidate-validation :valid))
         (original-validation
          (when original
            (ellama-tools--validate-text-in-file-buffer file-name original)))
         (old-validation
          (when old-fragment
            (ellama-tools--validate-text-in-file-buffer file-name
                                                        old-fragment)))
         (new-validation
          (when new-fragment
            (ellama-tools--validate-text-in-file-buffer file-name
                                                        new-fragment)))
         (fix-result nil)
         (auto-fixed nil)
         (fixed-text nil))
    (when (and checked-p (not valid-p))
      (setq fix-result
            (ellama-tools--try-fix-unexpected-closers candidate file-name))
      (setq auto-fixed (plist-get fix-result :auto-fixed))
      (setq fixed-text (plist-get fix-result :text))
      (setq valid-p (plist-get (plist-get fix-result :validation) :valid))
      (when auto-fixed
        (setq candidate-validation (plist-get fix-result :validation))))
    (list
     :checked checked-p
     :valid valid-p
     :auto-fixed auto-fixed
     :fixed-text (and auto-fixed fixed-text)
     :rejection
     (when (and checked-p (not valid-p))
       (ellama-tools--format-balanced-edit-rejection
        operation file-name candidate-validation
        original-validation old-validation new-validation)))))

(defun ellama-tools--balanced-edit-success-suffix (decision)
  "Return success message suffix for validation DECISION."
  (if (plist-get decision :auto-fixed)
      " after syntax validation (auto-fixed unexpected closers)"
    (if (plist-get decision :checked)
        " after syntax validation"
      "")))

(defun ellama-tools--edit-shell-hooks-buffer (file-name)
  "Return buffer used to read edit shell hooks for FILE-NAME."
  (ellama-tools--find-file-noselect-fresh file-name))

(defun ellama-tools--edit-shell-hooks-for-file (file-name phase)
  "Return configured edit shell hooks for FILE-NAME and PHASE."
  (with-current-buffer (ellama-tools--edit-shell-hooks-buffer file-name)
    (if (eq phase 'before)
        ellama-tools-edit-before-shell-commands
      ellama-tools-edit-after-shell-commands)))

(defun ellama-tools--edit-project-root (file-name)
  "Return project root used for edit shell hooks on FILE-NAME."
  (let* ((expanded (expand-file-name file-name))
         (dir (or (file-name-directory expanded) default-directory))
         (default-directory (file-name-as-directory dir)))
    (if-let* ((project (project-current nil)))
        (project-root project)
      default-directory)))

(defun ellama-tools--edit-shell-hook-normalize (spec)
  "Return normalized edit shell hook SPEC."
  (cond
   ((stringp spec)
    (list :command spec :show-output nil))
   ((and (plistp spec)
         (stringp (plist-get spec :command)))
    spec)
   (t
    (list :error
          (format "Invalid edit shell hook configuration: %S" spec)))))

(defun ellama-tools--edit-shell-hook-env
    (phase file-name operation tool-name root spec)
  "Return process environment for edit shell hook SPEC.
PHASE is `before' or `after'.  FILE-NAME, OPERATION, TOOL-NAME and ROOT
describe the edit."
  (append
   (list
    (format "ELLAMA_HOOK_PHASE=%s" phase)
    (format "ELLAMA_EDIT_OPERATION=%s" operation)
    (format "ELLAMA_TOOL_NAME=%s" tool-name)
    (format "ELLAMA_FILE_NAME=%s" (expand-file-name file-name))
    (format "ELLAMA_PROJECT_ROOT=%s" root)
    (format "ELLAMA_HOOK_NAME=%s" (or (plist-get spec :name) "")))
   (ellama-tools--process-environment-with-cat-pager)))

(defun ellama-tools--edit-shell-hook-result
    (phase command name status output show-output)
  "Return edit shell hook result plist.
PHASE, COMMAND, NAME, STATUS, OUTPUT and SHOW-OUTPUT describe one hook run."
  (list :phase phase
        :command command
        :name name
        :status status
        :output output
        :show-output show-output))

(defun ellama-tools--run-edit-shell-hook
    (phase file-name operation tool-name spec callback)
  "Run edit shell hook SPEC asynchronously and call CALLBACK with result.
PHASE, FILE-NAME, OPERATION and TOOL-NAME describe the edit."
  (let* ((hook (ellama-tools--edit-shell-hook-normalize spec))
         (command (plist-get hook :command))
         (error-message (plist-get hook :error))
         (name (plist-get hook :name))
         (show-output (plist-get hook :show-output))
         (root (ellama-tools--edit-project-root file-name)))
    (if error-message
        (funcall callback
                 (ellama-tools--edit-shell-hook-result
                  phase nil nil 1 error-message t))
      (let* ((default-directory (file-name-as-directory root))
             (process-environment
              (ellama-tools--edit-shell-hook-env
               phase file-name operation tool-name root hook))
             (argv (ellama-tools--command-argv
                    shell-file-name
                    shell-command-switch
                    (concat "exec 2>&1; " command)))
             (buffer (generate-new-buffer " *ellama-edit-hook*"))
             process)
        (condition-case err
            (progn
              (setq process
                    (make-process
                     :name "ellama-edit-hook"
                     :buffer buffer
                     :command argv
                     :noquery t
                     :sentinel
                     (lambda (proc _event)
                       (when (memq (process-status proc) '(exit signal))
                         (let* ((status (process-exit-status proc))
                                (output
                                 (if (buffer-live-p buffer)
                                     (with-current-buffer buffer
                                       (string-trim-right
                                        (buffer-string) "\n"))
                                   "")))
                           (when (buffer-live-p buffer)
                             (kill-buffer buffer))
                           (funcall
                            callback
                            (ellama-tools--edit-shell-hook-result
                             phase command name status output
                             show-output)))))))
              (set-process-query-on-exit-flag process nil))
          (error
           (when (buffer-live-p buffer)
             (kill-buffer buffer))
           (funcall
            callback
            (ellama-tools--edit-shell-hook-result
             phase command name 1
             (format "Failed to run edit shell hook: %s"
                     (error-message-string err))
             show-output))))))))

(defun ellama-tools--edit-shell-hook-failed-p (result)
  "Return non-nil when edit shell hook RESULT fail."
  (not (equal (plist-get result :status) 0)))

(defun ellama-tools--format-edit-shell-hook-result (result)
  "Return user-facing text for edit shell hook RESULT."
  (let* ((phase (if (eq (plist-get result :phase) 'before)
                    "Before"
                  "After"))
         (name (plist-get result :name))
         (command (plist-get result :command))
         (status (plist-get result :status))
         (output (or (plist-get result :output) ""))
         (failed-p (ellama-tools--edit-shell-hook-failed-p result))
         (subject (if (and (stringp name) (not (string-empty-p name)))
                      (format "%s edit hook `%s`" phase name)
                    (format "%s edit hook" phase))))
    (string-join
     (delq nil
           (list
            (if failed-p
                (format "%s failed with exit status %s:" subject status)
              (format "%s completed:" subject))
            (when command
              (format "Command: %s" command))
            (unless (string-empty-p output)
              output)))
     "\n\n")))

(defun ellama-tools--edit-shell-hook-visible-p (result)
  "Return non-nil when edit shell hook RESULT should be returned."
  (or (ellama-tools--edit-shell-hook-failed-p result)
      (and (plist-get result :show-output)
           (not (string-empty-p (or (plist-get result :output) ""))))))

(defun ellama-tools--edit-shell-hook-section (_tool-name result)
  "Return output section for edit shell hook RESULT."
  (ellama-tools--make-output-section
   (if (eq (plist-get result :phase) 'before)
       'edit-before-hook
     'edit-after-hook)
   (ellama-tools--format-edit-shell-hook-result result)
   nil))

(defun ellama-tools--run-edit-shell-hooks
    (phase file-name operation tool-name callback)
  "Run edit shell hooks asynchronously and call CALLBACK with result.
PHASE, FILE-NAME, OPERATION and TOOL-NAME describe the edit.  Before hooks
stop on the first failure.  After hooks run all commands."
  (let ((hooks (ellama-tools--edit-shell-hooks-for-file file-name phase)))
    (cl-labels
        ((run
           (remaining sections failed)
           (if (not remaining)
               (funcall callback
                        (list :failed failed
                              :sections (nreverse sections)))
             (ellama-tools--run-edit-shell-hook
              phase file-name operation tool-name (car remaining)
              (lambda (result)
                (let ((next-sections sections)
                      (next-failed failed))
                  (when (ellama-tools--edit-shell-hook-visible-p result)
                    (push (ellama-tools--edit-shell-hook-section
                           tool-name result)
                          next-sections))
                  (when (ellama-tools--edit-shell-hook-failed-p result)
                    (setq next-failed t))
                  (if (and next-failed (eq phase 'before))
                      (funcall callback
                               (list :failed t
                                     :sections (nreverse next-sections)))
                    (run (cdr remaining)
                         next-sections
                         next-failed))))))))
      (run hooks nil nil))))

(defun ellama-tools--refresh-file-buffer-after-hooks (file-name)
  "Refresh visiting buffer for FILE-NAME after shell hooks.
Return a warning string when it cannot be refreshed safely, or nil."
  (let ((expanded (expand-file-name file-name)))
    (when-let* ((buffer (get-file-buffer expanded)))
      (ellama-tools--refresh-file-buffer-if-stale buffer))))

(defun ellama-tools--edit-output
    (main-message before-sections after-sections)
  "Return edit output with MAIN-MESSAGE and hook sections.
BEFORE-SECTIONS and AFTER-SECTIONS are visible shell hook output sections."
  (let ((sections
         (append
          before-sections
          (list (ellama-tools--make-output-section
                 'tool-result main-message t))
          after-sections)))
    (if (or before-sections after-sections)
        (ellama-tools--sectioned-output sections)
      main-message)))

(defun ellama-tools--refresh-session-write-after-hooks (session origin)
  "Refresh SESSION write stamp for ORIGIN after `after' edit shell hooks."
  (condition-case nil
      (when-let* ((session)
                  (origin)
                  (file (ellama-tools--local-write-path (plist-get origin :path)))
                  (stamp (ellama-tools--write-fingerprint file)))
        (let ((files (or (gethash session ellama-tools--session-file-writes)
                         (puthash session (make-hash-table :test 'equal)
                                  ellama-tools--session-file-writes))))
          (puthash file (list :stamp stamp :backup (plist-get origin :backup)) files)))
    (error nil)))

(defun ellama-tools--run-edit-with-shell-hooks
    (tool-name operation file-name edit-fn success-message callback)
  "Run edit shell hooks asynchronously and call CALLBACK with result.
TOOL-NAME, OPERATION, FILE-NAME, EDIT-FN and SUCCESS-MESSAGE describe the
edit.  CALLBACK receives the final tool output after all relevant hooks finish."
  (let ((session (ellama-tools--active-session))
        (evidence ellama-tools--overwrite-evidence))
    (ellama-tools--run-edit-shell-hooks
     'before file-name operation tool-name
     (lambda (before)
       (let ((before-sections (plist-get before :sections)))
         (cond
          ((plist-get before :failed)
           (funcall callback (ellama-tools--sectioned-output before-sections)))
          ((not (ellama-tools--overwrite-evidence-current-p evidence file-name session))
           (funcall callback (concat "Ellama could not reverify the overwrite target."
                                     ellama-tools--overwrite-retry-hint)))
          (t
           (let ((origin (ellama-tools--session-write-origin session file-name))
                 (after-hooks (ellama-tools--edit-shell-hooks-for-file
                               file-name 'after)))
             (let ((ellama-tools--write-session session))
               (funcall edit-fn))
             (ellama-tools--run-edit-shell-hooks
              'after file-name operation tool-name
              (lambda (after)
                (when (and after-hooks origin (not (plist-get after :failed)))
                  (ellama-tools--refresh-session-write-after-hooks
                   session origin))
                (let* ((after-sections (plist-get after :sections))
                       (refresh-warning
                        (ellama-tools--refresh-file-buffer-after-hooks file-name))
                       (after-sections
                        (if refresh-warning
                            (append
                             after-sections
                             (list (ellama-tools--make-output-section
                                    'buffer-refresh-warning
                                    refresh-warning
                                    nil)))
                          after-sections)))
                  (funcall
                   callback
                   (ellama-tools--edit-output
                    success-message before-sections after-sections)))))))))))))

(defun ellama-tools--current-file-content (file-name)
  "Return current FILE-NAME content, or an empty string when missing.
Prefer an existing visiting buffer so append and prepend preserve unsaved
buffer contents, matching their historical behavior."
  (if-let* ((buffer (get-file-buffer (expand-file-name file-name))))
      (with-current-buffer buffer
        (buffer-string))
    (if (file-exists-p file-name)
        (with-temp-buffer
          (insert-file-contents file-name)
          (buffer-string))
      "")))

(defun ellama-tools-write-file-tool (callback file-name content)
  "Write CONTENT to FILE-NAME and call CALLBACK with the result."
  (let ((result
         (or (ellama-tools--tool-check-file-access file-name 'write)
             (ellama-tools--file-parent-directory-error-message
              "write" file-name)
             (when (file-directory-p file-name)
               (format "Cannot write %s: path is a directory." file-name))
             (ellama-tools--read-before-write-check "Write" file-name)
             (condition-case err
                 (let* ((original (when (file-exists-p file-name)
                                    (ellama-tools--current-file-content
                                     file-name)))
                        (decision
                         (ellama-tools--balanced-edit-check-candidate
                          "Write" file-name content original nil content))
                        (rejection (plist-get decision :rejection))
                        (auto-fixed (plist-get decision :auto-fixed))
                        (fixed-text (plist-get decision :fixed-text))
                        (text-to-write (if (and auto-fixed fixed-text)
                                           fixed-text
                                         content)))
                   (if rejection
                       rejection
                     (ellama-tools--run-edit-with-shell-hooks
                      "write_file" "write" file-name
                      (lambda ()
                        (ellama-tools--write-file-buffer-content
                         file-name text-to-write))
                      (format "Wrote %d characters to %s%s."
                              (length content)
                              file-name
                              (ellama-tools--balanced-edit-success-suffix
                               decision))
                      callback)
                     nil))
               (file-error
                (format "Cannot write %s: %s"
                        file-name
                        (error-message-string err)))))))
    (when result
      (funcall callback result)))
  nil)

(ellama-tools-define-tool
 '(:function
   ellama-tools-write-file-tool
   :name
   "write_file"
   :async
   t
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Name of the file.")
    (:name
     "content"
     :type
     string
     :description
     "Content to write to the file."))
   :description
   "Write CONTENT to the file FILE_NAME."))

(defun ellama-tools-append-file-tool (callback file-name content)
  "Append CONTENT to FILE-NAME and call CALLBACK with the result."
  (let ((result
         (or (ellama-tools--tool-check-file-access file-name 'write)
             (ellama-tools--file-parent-directory-error-message
              "append to" file-name)
             (when (file-directory-p file-name)
               (format "Cannot append to %s: path is a directory." file-name))
             (ellama-tools--read-before-write-check "Append" file-name)
             (condition-case err
                 (let* ((original
                         (ellama-tools--current-file-content file-name))
                        (candidate (concat original content))
                        (decision
                         (ellama-tools--balanced-edit-check-candidate
                          "Append" file-name candidate original nil content))
                        (rejection (plist-get decision :rejection))
                        (auto-fixed (plist-get decision :auto-fixed))
                        (fixed-text (plist-get decision :fixed-text))
                        (text-to-write (if (and auto-fixed fixed-text)
                                           fixed-text
                                         candidate)))
                   (if rejection
                       rejection
                     (ellama-tools--run-edit-with-shell-hooks
                      "append_file" "append" file-name
                      (lambda ()
                        (ellama-tools--write-file-buffer-content
                         file-name text-to-write))
                      (format "Appended %d characters to %s%s."
                              (length content)
                              file-name
                              (ellama-tools--balanced-edit-success-suffix
                               decision))
                      callback)
                     nil))
               (file-error
                (format "Cannot append to %s: %s"
                        file-name
                        (error-message-string err)))))))
    (when result
      (funcall callback result)))
  nil)

(ellama-tools-define-tool
 '(:function
   ellama-tools-append-file-tool
   :name
   "append_file"
   :async
   t
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Name of the file.")
    (:name
     "content"
     :type
     string
     :description
     "Content to append to the file."))
   :description
   "Append CONTENT to the file FILE-NAME."))

(defun ellama-tools-prepend-file-tool (callback file-name content)
  "Prepend CONTENT to FILE-NAME and call CALLBACK with the result."
  (let ((result
         (or (ellama-tools--tool-check-file-access file-name 'write)
             (ellama-tools--file-parent-directory-error-message
              "prepend to" file-name)
             (when (file-directory-p file-name)
               (format "Cannot prepend to %s: path is a directory."
                       file-name))
             (ellama-tools--read-before-write-check "Prepend" file-name)
             (condition-case err
                 (let* ((original
                         (ellama-tools--current-file-content file-name))
                        (candidate (concat content original))
                        (decision
                         (ellama-tools--balanced-edit-check-candidate
                          "Prepend" file-name candidate original nil content))
                        (rejection (plist-get decision :rejection))
                        (auto-fixed (plist-get decision :auto-fixed))
                        (fixed-text (plist-get decision :fixed-text))
                        (text-to-write (if (and auto-fixed fixed-text)
                                           fixed-text
                                         candidate)))
                   (if rejection
                       rejection
                     (ellama-tools--run-edit-with-shell-hooks
                      "prepend_file" "prepend" file-name
                      (lambda ()
                        (ellama-tools--write-file-buffer-content
                         file-name text-to-write))
                      (format "Prepended %d characters to %s%s."
                              (length content)
                              file-name
                              (ellama-tools--balanced-edit-success-suffix
                               decision))
                      callback)
                     nil))
               (file-error
                (format "Cannot prepend to %s: %s"
                        file-name
                        (error-message-string err)))))))
    (when result
      (funcall callback result)))
  nil)

(ellama-tools-define-tool
 '(:function
   ellama-tools-prepend-file-tool
   :name
   "prepend_file"
   :async
   t
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Name of the file.")
    (:name
     "content"
     :type
     string
     :description
     "Content to prepend to the file."))
   :description
   "Prepend CONTENT to the file FILE_NAME."))

(defun ellama-tools--directory-tree-timeout-output (timeout output)
  "Return diagnostic text for `directory_tree' timeout after TIMEOUT.
OUTPUT is the partial directory tree collected before the timeout."
  (if (string-empty-p output)
      (format "directory_tree timed out after %s seconds." timeout)
    (format "directory_tree timed out after %s seconds.\n%s"
            timeout output)))

(defvar ellama-tools--directory-tree-max-depth nil
  "Dynamic maximum depth bound for `ellama-tools--directory-tree'.")

(defvar ellama-tools--directory-tree-include-hidden nil
  "Dynamic hidden-entry flag for `ellama-tools--directory-tree'.")

(defun ellama-tools--json-truthy-p (value)
  "Return non-nil when JSON boolean VALUE is truthy."
  (and value (not (memq value '(:false :json-false)))))

(defun ellama-tools--directory-tree (dir depth deadline &optional visited)
  "Return directory tree under DIR at DEPTH until DEADLINE.
VISITED tracks canonical directory paths to avoid symlink cycles."
  (let* ((visited (or visited (make-hash-table :test #'equal)))
         (canon (file-truename (file-name-as-directory dir)))
         (cur-depth (or depth 0))
         (indent (make-string (* cur-depth 2) ? ))
         (include-hidden ellama-tools--directory-tree-include-hidden)
         (max-depth ellama-tools--directory-tree-max-depth)
         (entries
          (sort (cl-remove-if
                 (lambda (f)
                   (or (member f '("." ".." ".git"))
                       (and (not include-hidden)
                            (string-prefix-p "." f))))
                 (directory-files dir))
                #'string-lessp))
         visible
         chunks
         timed-out)
    (puthash canon t visited)
    (catch 'done
      (dolist (f entries)
        (when (>= (float-time) deadline)
          (setq timed-out t)
          (throw 'done nil))
        (let* ((full (expand-file-name f dir))
               (is-dir (file-directory-p full))
               (ignored-dir
                (and is-dir
                     (member f ellama-tools-directory-tree-ignore-dirs)))
               (denied (and is-dir
                            (not ignored-dir)
                            (ellama-tools--tool-check-file-access full 'list))))
          (unless (or ignored-dir denied)
            (push (list f full is-dir) visible))))
      (setq visible (nreverse visible))
      (let ((single-entry-p (= (length visible) 1))
            (rest visible))
        (while rest
          (when (>= (float-time) deadline)
            (setq timed-out t)
            (throw 'done nil))
          (let* ((item (car rest))
                 (f (nth 0 item))
                 (full (nth 1 item))
                 (is-dir (nth 2 item))
                 (last-p (null (cdr rest)))
                 (name (file-name-nondirectory f))
                 (prefix (cond
                          (single-entry-p "")
                          (last-p "└─ ")
                          (t "├─ ")))
                 (display-name (if is-dir (concat name "/") name))
                 (line (concat indent prefix display-name "\n")))
            (push line chunks)
            (when (and is-dir
                       (or (not (and (integerp max-depth) (> max-depth 0)))
                           (< (1+ cur-depth) max-depth)))
              (let ((child-canon (file-truename (file-name-as-directory full))))
                (unless (gethash child-canon visited)
                  (let ((child (ellama-tools--directory-tree
                                full
                                (1+ cur-depth)
                                deadline
                                visited)))
                    (push (car child) chunks)
                    (when (cdr child)
                      (setq timed-out t)
                      (throw 'done nil)))))))
          (setq rest (cdr rest)))))
    (cons (apply #'concat (nreverse chunks)) timed-out)))

(defun ellama-tools-directory-tree-tool
    (dir &optional timeout max-depth include-hidden)
  "Return a string representing the directory tree under DIR.
TIMEOUT is the optional command timeout in seconds.
MAX-DEPTH optionally limits recursion depth (1 shows immediate children).
When INCLUDE-HIDDEN is non-nil, include hidden entries except `.git'."
  (or (ellama-tools--tool-check-file-access dir 'list)
      (if (not (file-exists-p dir))
          (format "Directory %s does not exist." dir)
        (if (not (file-directory-p dir))
            (format "%s is not a directory." dir)
          (let* ((timeout (ellama-tools--shell-command-timeout timeout))
                 (ellama-tools--directory-tree-max-depth
                  (when (and (numberp max-depth) (> max-depth 0))
                    (truncate max-depth)))
                 (ellama-tools--directory-tree-include-hidden
                  (ellama-tools--json-truthy-p include-hidden))
                 (result (ellama-tools--directory-tree
                          dir
                          0
                          (+ (float-time) timeout)))
                 (tree (car result)))
            (if (cdr result)
                (ellama-tools--directory-tree-timeout-output timeout tree)
              tree))))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-directory-tree-tool
   :name
   "directory_tree"
   :args
   ((:name
     "dir"
     :type
     string
     :description
     "Directory path to generate tree for.")
    (:name
     "timeout"
     :type
     number
     :optional
     t
     :description
     "Command timeout in seconds. Defaults to 5.")
    (:name
     "max_depth"
     :type
     integer
     :optional
     t
     :description
     "Optional maximum recursion depth (1 shows only immediate children). Omit for unlimited depth.")
    (:name
     "include_hidden"
     :type
     boolean
     :optional
     t
     :description
     "When true, include hidden files and directories (except .git). Defaults to false."))
   :description
   "Return a string representing the directory tree under DIR, skipping .git and common build/dependency directories."))

(defun ellama-tools-move-file-tool (file-name new-file-name)
  "Move the file from the specified FILE-NAME to the NEW-FILE-NAME."
  (let* ((expanded-file-name (expand-file-name file-name))
         (expanded-new-file-name (expand-file-name new-file-name))
         (source-buffer (get-file-buffer expanded-file-name))
         (destination-buffer (get-file-buffer expanded-new-file-name)))
    (or (ellama-tools--tool-check-file-access file-name 'read)
        (ellama-tools--tool-check-file-access file-name 'write)
        (ellama-tools--tool-check-file-access new-file-name 'write)
        (ellama-tools--read-before-write-check "Move" file-name)
        (cond
         ((not (file-exists-p file-name))
          (format "Cannot move file: source file does not exist: %s."
                  file-name))
         ((file-exists-p new-file-name)
          (format "Cannot move file: destination already exists: %s."
                  new-file-name))
         ((and destination-buffer
               (not (eq destination-buffer source-buffer)))
          (format
           "Cannot move file: destination is visited by another buffer: %s."
           new-file-name))
         (t
          (condition-case err
              (progn
                (rename-file file-name new-file-name)
                (if (not (buffer-live-p source-buffer))
                    (format "Moved %s to %s." file-name new-file-name)
                  (condition-case buffer-err
                      (with-current-buffer source-buffer
                        (set-visited-file-name expanded-new-file-name t t)
                        (format "Moved %s to %s." file-name new-file-name))
                    (error
                     (format
                      (concat
                       "Moved %s to %s, but could not update its visiting "
                       "buffer: %s")
                      file-name
                      new-file-name
                      (error-message-string buffer-err))))))
            (file-error
             (format "Cannot move %s to %s: %s"
                     file-name
                     new-file-name
                     (error-message-string err)))))))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-move-file-tool
   :name
   "move_file"
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Current name of the file.")
    (:name
     "new_file_name"
     :type
     string
     :description
     "New name of the file."))
   :description
   "Move the file from the specified FILE_NAME to the NEW_FILE_NAME."))

(defun ellama-tools--edit-file-closest-line-hint (content oldcontent)
  "Return a closest trimmed-line hint for OLDCONTENT in CONTENT, or nil."
  (let* ((first-non-empty
          (cl-find-if
           (lambda (line) (not (string-empty-p (string-trim line))))
           (split-string (or oldcontent "") "\n")))
         (needle (when first-non-empty
                   (downcase (string-trim first-non-empty)))))
    (when (and needle (>= (length needle) 3))
      (let ((lines (split-string content "\n"))
            (idx 1)
            found)
        (while (and lines (not found))
          (let* ((raw (car lines))
                 (trimmed (downcase (string-trim raw))))
            (when (or (string= trimmed needle)
                      (and (>= (length needle) 6)
                           (string-search needle trimmed)))
              (setq found (cons idx raw))))
          (setq lines (cdr lines)
                idx (1+ idx)))
        (when found
          (format " Closest line match at line %d: %S."
                  (car found)
                  (string-truncate-left (cdr found) 120)))))))

(defun ellama-tools--edit-file-old-content-not-found-message
    (file-name &optional content oldcontent)
  "Return edit failure message for missing OLDCONTENT in FILE-NAME.
When CONTENT and OLDCONTENT are supplied, append a closest-line hint if
a trimmed line match exists."
  (let ((base
         (format
          (concat
           "No replacement made: old content was not found in %s. "
           "Ensure oldcontent matches the file text exactly (including "
           "case and whitespace) and uses actual newline characters rather "
           "than escaped \\n sequences.")
          file-name))
        (hint (when (and content oldcontent)
                (ellama-tools--edit-file-closest-line-hint content oldcontent))))
    (if hint (concat base hint) base)))

(defun ellama-tools--edit-file-find-matches (content oldcontent)
  "Return list of (POS . LINE-NUM) for exact case-sensitive OLDCONTENT in CONTENT."
  (let ((case-fold-search nil)
        (step (max 1 (length oldcontent)))
        (pos 0)
        (len (length content))
        matches)
    (with-temp-buffer
      (insert content)
      (while (and (<= pos len)
                  (setq pos (string-search oldcontent content pos)))
        (let ((line-num (line-number-at-pos (1+ pos))))
          (push (cons pos line-num) matches))
        (setq pos (+ pos step))))
    (nreverse matches)))

(defun ellama-tools--edit-file-apply-replacement
    (content oldcontent newcontent replace-all)
  "Return CONTENT with exact case-sensitive OLDCONTENT replaced by NEWCONTENT.
When REPLACE-ALL is non-nil, replace every occurrence; otherwise replace
only the single match."
  (with-temp-buffer
    (insert content)
    (goto-char (point-min))
    (let ((case-fold-search nil))
      (if replace-all
          (while (search-forward oldcontent nil t)
            (replace-match newcontent t t))
        (when (search-forward oldcontent nil t)
          (replace-match newcontent t t))))
    (buffer-string)))

(defun ellama-tools--write-file-buffer-content (file-name content)
  "Write CONTENT to FILE-NAME and update any visiting buffer."
  (let ((origin (ellama-tools--session-write-origin ellama-tools--write-session file-name))
        (buffer (ellama-tools--find-file-noselect-fresh file-name)))
    (with-temp-buffer
      (insert content)
      (let ((source (current-buffer)))
        (with-current-buffer buffer
          (let ((coding-system-for-write
                 (if (multibyte-string-p content)
                     (or buffer-file-coding-system 'utf-8-unix)
                   'raw-text))
                (buffer-undo-list t)
                (inhibit-read-only t))
            (save-restriction
              (widen)
              (if (>= emacs-major-version 31)
                  (replace-region-contents (point-min) (point-max) source)
                (funcall (symbol-function 'replace-buffer-contents) source)))
            (save-buffer)
            (ellama-tools--mark-file-read file-name)
            (when origin
              (let* ((saved-text (save-restriction (widen) (buffer-string)))
                     (saved-coding (or buffer-file-coding-system
                                       coding-system-for-write
                                       last-coding-system-used
                                       'utf-8-unix))
                     (saved-bytes (if (multibyte-string-p saved-text)
                                      (encode-coding-string saved-text saved-coding)
                                    saved-text)))
                (ellama-tools--record-session-write
                 ellama-tools--write-session origin
                 (secure-hash 'sha256 saved-bytes))))
            ;; Revert the buffer silently to avoid user prompts when
            ;; Emacs detects that the visited file has changed on disk.
            ;; Best-effort: save-buffer has already succeeded, so a
            ;; major-mode or tree-sitter error during revert must not
            ;; fail the write/edit tool call.
            (condition-case err
                (revert-buffer t t t)
              (error
               (message "Ellama: unable to revert %s after save: %s"
                        file-name (error-message-string err))))))))))

(defun ellama-tools-edit-file-tool
    (callback file-name oldcontent newcontent &optional replace-all)
  "Edit FILE-NAME and call CALLBACK with the result.
Replace exact, case-sensitive OLDCONTENT with NEWCONTENT.
When REPLACE-ALL is non-nil, replace every occurrence; otherwise reject
ambiguous edits that match more than once."
  (let* ((do-replace-all (ellama-tools--json-truthy-p replace-all))
         (result
          (or (ellama-tools--tool-check-file-access file-name 'read)
              (ellama-tools--tool-check-file-access file-name 'write)
              (when (not (file-exists-p file-name))
                (format "Cannot edit %s: file does not exist." file-name))
              (when (file-directory-p file-name)
                (format "Cannot edit %s: path is a directory." file-name))
              (when (or (not (stringp oldcontent)) (string-empty-p oldcontent))
                (concat
                 "No replacement made: oldcontent must not be empty. "
                 "Use `prepend_file', `append_file', or `write_file' instead."))
              (condition-case err
                  (let* ((content (with-temp-buffer
                                    (insert-file-contents file-name)
                                    (buffer-string)))
                         (matches (ellama-tools--edit-file-find-matches
                                   content oldcontent))
                         (match-count (length matches)))
                    (cond
                     ((zerop match-count)
                      (ellama-tools--edit-file-old-content-not-found-message
                       file-name content oldcontent))
                     ((and (> match-count 1) (not do-replace-all))
                      (let* ((line-nums (mapcar (lambda (m)
                                                  (number-to-string (cdr m)))
                                                matches))
                             (shown (if (> (length line-nums) 10)
                                        (concat
                                         (mapconcat #'identity
                                                    (seq-take line-nums 10)
                                                    ", ")
                                         ", ...")
                                      (mapconcat #'identity line-nums ", "))))
                        (format
                         (concat
                          "No replacement made: oldcontent matched %d times in %s "
                          "(lines %s). Include more surrounding context to make "
                          "the match unique, or pass replace_all=true.")
                         match-count file-name shown)))
                     (t
                      (ellama-tools--mark-file-read file-name)
                      (let* ((candidate
                              (ellama-tools--edit-file-apply-replacement
                               content oldcontent newcontent do-replace-all))
                             (decision
                              (ellama-tools--balanced-edit-check-candidate
                               "Edit" file-name candidate content oldcontent
                               newcontent))
                             (rejection (plist-get decision :rejection))
                             (auto-fixed (plist-get decision :auto-fixed))
                             (fixed-text (plist-get decision :fixed-text))
                             (text-to-write (if (and auto-fixed fixed-text)
                                                fixed-text
                                              candidate)))
                        (if rejection
                            rejection
                          (ellama-tools--run-edit-with-shell-hooks
                           "edit_file" "edit" file-name
                           (lambda ()
                             (ellama-tools--write-file-buffer-content
                              file-name text-to-write))
                           (format "Edited %s%s%s."
                                   file-name
                                   (if (> match-count 1)
                                       (format " (%d replacements)" match-count)
                                     "")
                                   (ellama-tools--balanced-edit-success-suffix
                                    decision))
                           callback)
                          nil)))))
                (file-error
                 (format "Cannot edit %s: %s"
                         file-name
                         (error-message-string err)))))))
    (when result
      (funcall callback result)))
  nil)

(ellama-tools-define-tool
 '(:function ellama-tools-backup-file-tool
             :name "backup_file"
             :args ((:name "source" :type string :description "Path to the local file on disk.")
                    (:name "destination" :type string :description "A new path for the backup copy."))
             :description "Copy a local file of up to 1 MiB to a new path and verify the backup for this session."))

(ellama-tools-define-tool
 '(:function
   ellama-tools-edit-file-tool
   :name
   "edit_file"
   :async
   t
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Name of the file.")
    (:name
     "oldcontent"
     :type
     string
     :description
     "Old content to be replaced.")
    (:name
     "newcontent"
     :type
     string
     :description
     "New content to replace with.")
    (:name
     "replace_all"
     :type
     boolean
     :optional
     t
     :description
     "When true, replace every exact occurrence of oldcontent. When false or omitted, fail if oldcontent matches more than once."))
   :description
   "Edit file FILE_NAME by replacing exact, case-sensitive OLDCONTENT with NEWCONTENT. Fails on empty or ambiguous matches unless replace_all is true."))

(defvar ellama-tools--processes (make-hash-table :test 'equal)
  "Hash table mapping managed background process IDs to state plists.")

(defvar ellama-tools--active-shell-commands nil
  "List of currently running foreground `shell_command' process plists.")

(defvar ellama-tools--next-process-id 0
  "Monotonic counter for managed background process IDs.")

(defun ellama-tools--normalize-process-output (text)
  "Strip ANSI escapes and resolve carriage-return overwrites in TEXT."
  (let* ((no-osc (replace-regexp-in-string
                  "\e\\][^\a\e]*\\(?:\a\\|\e\\\\\\)" "" text))
         (no-ansi (ansi-color-filter-apply no-osc))
         (no-crlf (replace-regexp-in-string "\r\n" "\n" no-ansi))
         (lines (split-string no-crlf "\n")))
    (mapconcat
     (lambda (line)
       (if (string-match-p "\r" line)
           (let ((parts (split-string line "\r")))
             (or (car (last (cl-remove-if #'string-empty-p parts)))
                 ""))
         line))
     lines
     "\n")))

(defun ellama-tools--process-session-key (&optional session)
  "Return a stable session key string for SESSION, or \"global\"."
  (let ((sess (or session (ellama-tools--active-session))))
    (or (and sess (ellama--session-uid sess))
        "global")))

(defun ellama-tools--process-entry-live-p (entry)
  "Return non-nil when managed process ENTRY is still live."
  (let ((proc (plist-get entry :process)))
    (and (processp proc) (process-live-p proc))))

(defun ellama-tools--process-trim-buffer (entry)
  "Trim oldest bytes in ENTRY buffer when exceeding the configured cap."
  (let ((buf (plist-get entry :buffer))
        (limit (max 4096 (or ellama-tools-process-max-output-bytes 524288))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (let ((excess (- (point-max) (point-min) limit)))
          (when (> excess 0)
            (let* ((cut (+ (point-min) excess))
                   (cut-end (save-excursion
                              (goto-char cut)
                              (if (search-forward "\n" nil t)
                                  (point)
                                cut)))
                   (removed (- cut-end (point-min)))
                   (read-pos (or (plist-get entry :read-pos) (point-min))))
              (delete-region (point-min) cut-end)
              (plist-put entry :read-pos
                         (max (point-min) (- read-pos removed))))))))))

(defun ellama-tools--process-raw-output (entry &optional since-last tail-lines)
  "Read output from managed process ENTRY.
When SINCE-LAST is non-nil, return only output added since the previous
read and advance the read cursor.  Otherwise return all buffered output.
When TAIL-LINES is a positive integer, return only the last TAIL-LINES
lines of the selected output."
  (let ((buf (plist-get entry :buffer)))
    (if (not (buffer-live-p buf))
        ""
      (with-current-buffer buf
        (let* ((start (if since-last
                          (min (point-max)
                               (max (point-min)
                                    (or (plist-get entry :read-pos)
                                        (point-min))))
                        (point-min)))
               (end (point-max))
               (before-start
                (when (> start (point-min))
                  (buffer-substring-no-properties
                   (max (point-min) (- start 32768)) start)))
               (raw (buffer-substring-no-properties start end)))
          (when since-last
            (plist-put entry :read-pos end))
          (let* ((norm (ellama-tools--normalize-process-output raw))
                 (trimmed (string-trim-right norm "\n"))
                 (dropped-prefix nil)
                 (result
                  (if (and (integerp tail-lines)
                           (> tail-lines 0)
                           (not (string-empty-p trimmed)))
                      (let* ((lines (split-string trimmed "\n"))
                             (count (length lines)))
                        (if (> count tail-lines)
                            (progn
                              (setq dropped-prefix
                                    (mapconcat #'identity
                                               (cl-subseq lines 0
                                                          (- count tail-lines))
                                               "\n"))
                              (mapconcat #'identity
                                         (nthcdr (- count tail-lines) lines)
                                         "\n"))
                          trimmed))
                    trimmed))
                 (prefix-context
                  (cond
                   ((and before-start dropped-prefix)
                    (concat before-start "\n" dropped-prefix))
                   (dropped-prefix dropped-prefix)
                   (t before-start))))
            (when (and (> (length result) 0)
                       prefix-context
                       (fboundp 'ellama-tools-dlp--unclosed-pem-prefix-p)
                       (ellama-tools-dlp--unclosed-pem-prefix-p prefix-context))
              (setq result (copy-sequence result))
              (put-text-property 0 1 ellama-tools--dlp-pem-open-before-property
                                 t result))
            result))))))

(defun ellama-tools--process-peek-output (entry &optional since-last)
  "Return normalized output from ENTRY without advancing the read cursor.
When SINCE-LAST is non-nil, inspect only unread output."
  (let ((buf (plist-get entry :buffer)))
    (if (not (buffer-live-p buf))
        ""
      (with-current-buffer buf
        (let* ((start (if since-last
                          (min (point-max)
                               (max (point-min)
                                    (or (plist-get entry :read-pos)
                                        (point-min))))
                        (point-min)))
               (raw (buffer-substring-no-properties start (point-max))))
          (ellama-tools--normalize-process-output raw))))))

(defun ellama-tools--process-format-read-result
    (entry output &optional matched timed-out hint)
  "Format a `shell_process' read response for ENTRY and OUTPUT.
MATCHED and TIMED-OUT describe optional wait results.
Optional HINT appends an actionable guidance line."
  (let* ((id (plist-get entry :id))
         (live (ellama-tools--process-entry-live-p entry))
         (status (if live "running" (symbol-name (or (plist-get entry :status) 'exited))))
         (exit-code (plist-get entry :exit-code))
         (idle (max 0.0 (- (float-time)
                           (or (plist-get entry :last-output-at)
                               (plist-get entry :started-at)
                               (float-time)))))
         (safe-output (ellama-tools--sanitize-tool-text-output
                       output
                       (format "Process %s output" id)))
         (header
          (concat
           (format "Process %s (%s%s, idle %.1fs)"
                   id
                   status
                   (if (and (not live) (integerp exit-code))
                       (format ", exit code %d" exit-code)
                     "")
                   idle)
           (cond
            (matched " [wait condition matched]")
            (timed-out " [wait timed out]")
            (t ""))))
         (body (if (string-empty-p safe-output)
                   (concat header "\n(no new output)")
                 (concat header "\n" safe-output)))
         (formatted (if (and (stringp hint) (not (string-empty-p hint)))
                        (concat body "\n" hint)
                      body)))
    (when (and (stringp output)
               (> (length output) 0)
               (get-text-property 0 ellama-tools--dlp-pem-open-before-property
                                  output)
               (> (length formatted) 0))
      (put-text-property 0 1 ellama-tools--dlp-pem-open-before-property
                         t formatted))
    formatted))

(defun ellama-tools--process-check-waiters (entry)
  "Check and wake any pending waiters on managed process ENTRY."
  (let ((waiters (plist-get entry :waiters))
        remaining)
    (dolist (waiter waiters)
      (let* ((done (plist-get waiter :done))
             (pattern (plist-get waiter :pattern))
             (wait-exit (plist-get waiter :wait-exit))
             (since-last (plist-get waiter :since-last))
             (live (ellama-tools--process-entry-live-p entry))
             (peek (when (not done)
                     (ellama-tools--process-peek-output entry since-last)))
             (pattern-hit
              (and (stringp pattern)
                   (not (string-empty-p pattern))
                   (stringp peek)
                   (string-match-p pattern peek)))
             (should-wake
              (and (not done)
                   (cond
                    (pattern (or pattern-hit (not live)))
                    (wait-exit (not live))
                    (t (or (not live)
                           (and (stringp peek) (not (string-empty-p peek)))))))))
        (if should-wake
            (progn
              (plist-put waiter :done t)
              (when-let* ((timer (plist-get waiter :timer)))
                (cancel-timer timer))
              (let ((output (ellama-tools--process-raw-output
                             entry since-last (plist-get waiter :tail-lines))))
                (funcall (plist-get waiter :callback)
                         (ellama-tools--process-format-read-result
                          entry output (or pattern-hit (and wait-exit (not live)))
                          nil))))
          (unless done
            (push waiter remaining)))))
    (plist-put entry :waiters (nreverse remaining))))

(defun ellama-tools--process-signal-group (proc signal)
  "Send SIGNAL to PROC and its process group when possible."
  (when (and (processp proc) (process-live-p proc))
    (let ((pid (process-id proc)))
      (pcase signal
        ('SIGINT
         (condition-case nil
             (interrupt-process proc t)
           (error
            (when (integerp pid)
              (condition-case nil
                  (signal-process (- pid) 'SIGINT)
                (error (interrupt-process proc)))))))
        ('SIGTERM
         (if (and (integerp pid) (not (eq system-type 'windows-nt)))
             (condition-case nil
                 (signal-process (- pid) 'SIGTERM)
               (error (signal-process proc 'SIGTERM)))
           (delete-process proc)))
        ('SIGKILL
         (when (and (integerp pid) (not (eq system-type 'windows-nt)))
           (condition-case nil
               (signal-process (- pid) 'SIGKILL)
             (error nil)))
         (delete-process proc))
        (_
         (delete-process proc))))))

(defun ellama-tools--process-parent-session-key (&optional session)
  "Return parent session key for subagent SESSION, or nil."
  (when-let* ((sess (or session (ellama-tools--active-session)))
              ((ellama-session-p sess))
              (extra (ellama-session-extra sess))
              ((plistp extra))
              ((plist-get extra :subagent))
              (parent-id (plist-get extra :parent-session)))
    (let ((parent-sess
           (or (and (fboundp 'ellama--active-session-by-uid)
                    (ellama--active-session-by-uid parent-id))
               (and (fboundp 'ellama--active-session-by-id)
                    (ellama--active-session-by-id parent-id)))))
      (or (and (ellama-session-p parent-sess)
               (fboundp 'ellama--session-uid)
               (ellama--session-uid parent-sess))
          parent-id))))

(defun ellama-tools--process-accessible-p (entry caller-key)
  "Return non-nil when CALLER-KEY may access managed process ENTRY.
Access is granted to the owning session, its parent session (so a parent
can inspect or clean up subagent processes), and global callers."
  (or (equal caller-key "global")
      (equal (plist-get entry :session-key) caller-key)
      (and (stringp (plist-get entry :parent-session-key))
           (equal (plist-get entry :parent-session-key) caller-key))))

(defun ellama-tools--cancel-process-stop-timers (entry)
  "Cancel and clear any pending stop-escalation timers on ENTRY."
  (when (plistp entry)
    (dolist (tm (plist-get entry :stop-timers))
      (when (timerp tm)
        (cancel-timer tm)))
    (plist-put entry :stop-timers nil)))

(defun ellama-tools--evict-finished-processes ()
  "Evict oldest exited processes beyond `ellama-tools-process-max-finished'."
  (let ((limit (max 0 (or ellama-tools-process-max-finished 0)))
        finished)
    (maphash
     (lambda (id entry)
       (when (and (not (ellama-tools--process-entry-live-p entry))
                  (null (plist-get entry :waiters)))
         (push (cons (or (plist-get entry :finished-at)
                         (plist-get entry :last-output-at)
                         (plist-get entry :started-at)
                         0.0)
                     id)
               finished)))
     ellama-tools--processes)
    (when (> (length finished) limit)
      (setq finished (sort finished (lambda (a b) (< (car a) (car b)))))
      (let ((to-drop (- (length finished) limit)))
        (dotimes (_ to-drop)
          (let* ((id (cdr (pop finished)))
                 (entry (gethash id ellama-tools--processes)))
            (when entry
              (ellama-tools--cancel-process-stop-timers entry)
              (remhash id ellama-tools--processes)
              (let ((buf (plist-get entry :buffer)))
                (when (buffer-live-p buf)
                  (kill-buffer buf))))))))))

(defun ellama-tools--stop-process-entry (entry &optional signal)
  "Stop managed process ENTRY using SIGNAL (default `SIGINT').
Escalates to `SIGTERM' and `SIGKILL' if the process stays alive."
  (ellama-tools--cancel-process-stop-timers entry)
  (let ((proc (plist-get entry :process))
        (sig (or signal 'SIGINT)))
    (when (and (processp proc) (process-live-p proc))
      (ellama-tools--process-signal-group proc sig)
      (unless (eq sig 'SIGKILL)
        (let (t1)
          (setq
           t1
           (run-at-time
            1.0 nil
            (lambda ()
              (when (and (processp proc) (process-live-p proc))
                (ellama-tools--process-signal-group proc 'SIGTERM)
                (let ((t2
                       (run-at-time
                        1.0 nil
                        (lambda ()
                          (when (and (processp proc) (process-live-p proc))
                            (ellama-tools--process-signal-group proc 'SIGKILL))))))
                  (when (plistp entry)
                    (plist-put entry :stop-timers
                               (cons t2 (plist-get entry :stop-timers)))))))))
          (when (plistp entry)
            (plist-put entry :stop-timers (list t1))))))))

(defun ellama-tools--cleanup-session-processes (session-key)
  "Stop all active and managed processes owned by SESSION-KEY or its subagents."
  (when (and (stringp session-key) (not (equal session-key "global")))
    (dolist (entry ellama-tools--active-shell-commands)
      (when (and (or (equal (plist-get entry :session-key) session-key)
                     (equal (plist-get entry :parent-session-key) session-key))
                 (ellama-tools--process-entry-live-p entry))
        (ellama-tools--stop-process-entry entry 'SIGTERM))))
  (let (to-evict)
    (maphash
     (lambda (id entry)
       (when (or (equal (plist-get entry :session-key) session-key)
                 (equal (plist-get entry :parent-session-key) session-key))
         (if (ellama-tools--process-entry-live-p entry)
             (ellama-tools--stop-process-entry entry 'SIGTERM)
           (when (null (plist-get entry :waiters))
             (push id to-evict)))))
     ellama-tools--processes)
    (dolist (id to-evict)
      (when-let* ((entry (gethash id ellama-tools--processes)))
        (ellama-tools--cancel-process-stop-timers entry)
        (remhash id ellama-tools--processes)
        (let ((buf (plist-get entry :buffer)))
          (when (buffer-live-p buf)
            (kill-buffer buf)))))))

(defun ellama-tools--cleanup-all-processes ()
  "Stop all managed background processes across all sessions."
  (maphash
   (lambda (_id entry)
     (ellama-tools--stop-process-entry entry 'SIGTERM))
   ellama-tools--processes))

(defun ellama-tools--stop-process-entry-immediately (entry)
  "Stop process ENTRY synchronously without firing sentinels or timers."
  (ellama-tools--cancel-process-stop-timers entry)
  (when (plistp entry)
    (dolist (waiter (plist-get entry :waiters))
      (when (plistp waiter)
        (plist-put waiter :done t)
        (when-let* ((timer (plist-get waiter :timer)))
          (condition-case nil
              (cancel-timer timer)
            (error nil)))))
    (plist-put entry :waiters nil))
  (let ((proc (plist-get entry :process)))
    (when (and (processp proc) (process-live-p proc))
      (condition-case nil
          (set-process-sentinel proc nil)
        (error nil))
      (condition-case nil
          (set-process-filter proc nil)
        (error nil))
      (condition-case nil
          (ellama-tools--process-signal-group proc 'SIGTERM)
        (error nil))
      (when (process-live-p proc)
        (condition-case nil
            (delete-process proc)
          (error nil))))))

(defun ellama-tools--cleanup-all-processes-on-exit ()
  "Stop all active and managed processes synchronously on Emacs exit."
  (let ((fg-entries (copy-sequence ellama-tools--active-shell-commands))
        (bg-entries nil))
    (maphash (lambda (_id entry) (push entry bg-entries))
             ellama-tools--processes)
    (dolist (entry fg-entries)
      (ellama-tools--stop-process-entry-immediately entry))
    (dolist (entry bg-entries)
      (ellama-tools--stop-process-entry-immediately entry))))

(add-hook 'kill-emacs-hook #'ellama-tools--cleanup-all-processes-on-exit)

(defun ellama-tools--cleanup-current-buffer-processes ()
  "Stop managed processes owned by the current Ellama session buffer."
  (when-let* ((sess (and (boundp 'ellama--current-session)
                         (ellama-session-p ellama--current-session)
                         ellama--current-session))
              (key (ellama-tools--process-session-key sess)))
    (ellama-tools--cleanup-session-processes key)))

(defun ellama-tools--register-background-process
    (proc buf cmd directory session &optional unsandboxed evidence)
  "Register live PROC with output BUF, CMD, DIRECTORY, and SESSION.
When UNSANDBOXED is non-nil, record that this process runs outside `srt'.
Optional EVIDENCE plist may carry `:write-origin', `:tracked-digest',
and `:backup-plan' to record on exit status 0.
Return the new process registry entry plist."
  (setq ellama-tools--next-process-id (1+ ellama-tools--next-process-id))
  (let* ((id (format "p%d" ellama-tools--next-process-id))
         (session-key (ellama-tools--process-session-key session))
         (parent-session-key (ellama-tools--process-parent-session-key session))
         (now (float-time))
         (entry (list :id id
                      :cmd cmd
                      :directory directory
                      :process proc
                      :buffer buf
                      :session-key session-key
                      :parent-session-key parent-session-key
                      :unsandboxed (and unsandboxed t)
                      :sandboxed (and ellama-tools-use-srt (not unsandboxed) t)
                      :started-at now
                      :last-output-at now
                      :finished-at nil
                      :read-pos (with-current-buffer buf (point-min))
                      :status 'running
                      :exit-code nil
                      :stop-timers nil
                      :waiters nil)))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (rename-buffer (generate-new-buffer-name
                        (format "*ellama-process: %s*" id)))))
    (puthash id entry ellama-tools--processes)
    (set-process-filter
     proc
     (lambda (_p chunk)
       (when (buffer-live-p buf)
         (with-current-buffer buf
           (save-excursion
             (goto-char (point-max))
             (insert chunk)))
         (plist-put entry :last-output-at (float-time))
         (ellama-tools--process-trim-buffer entry)
         (ellama-tools--process-check-waiters entry))))
    (set-process-sentinel
     proc
     (lambda (p _event)
       (unless (process-live-p p)
         (let ((exit-code (process-exit-status p))
               (done-at (float-time)))
           (ellama-tools--cancel-process-stop-timers entry)
           (plist-put entry :status (process-status p))
           (plist-put entry :exit-code exit-code)
           (plist-put entry :last-output-at done-at)
           (plist-put entry :finished-at done-at)
           (when (and (zerop exit-code) evidence)
             (let ((ev-session (or (plist-get evidence :session) session))
                   (write-origin (plist-get evidence :write-origin))
                   (tracked-digest (plist-get evidence :tracked-digest))
                   (backup-plan (plist-get evidence :backup-plan)))
               (when (and ev-session write-origin)
                 (ellama-tools--record-session-write
                  ev-session write-origin tracked-digest))
               (when (and ev-session backup-plan)
                 (ellama-tools--record-file-backup ev-session backup-plan))))
           (ellama-tools--process-check-waiters entry)
           (ellama-tools--evict-finished-processes)))))
    (when-let* ((sess (or session (ellama-tools--active-session)))
                (uid (ellama--session-uid sess))
                (sbuf (ellama-get-session-buffer uid))
                ((buffer-live-p sbuf)))
      (with-current-buffer sbuf
        (add-hook 'kill-buffer-hook
                  #'ellama-tools--cleanup-current-buffer-processes
                  nil t)))
    (when-let* ((parent-session-key)
                (pbuf (ellama-tools--resolve-parent-session-buffer
                       parent-session-key))
                ((buffer-live-p pbuf)))
      (with-current-buffer pbuf
        (add-hook 'kill-buffer-hook
                  #'ellama-tools--cleanup-current-buffer-processes
                  nil t)))
    (ellama-tools--evict-finished-processes)
    entry))

(defun ellama-tools--approve-unsandboxed-command (cmd directory background reason)
  "Request mandatory fail-closed approval to run CMD outside `srt'.
DIRECTORY, BACKGROUND, and REASON are shown in the confirmation details.
Return symbol `approved', `disabled', `rejected', or `timed-out'."
  (if (not ellama-tools-allow-unsandboxed-commands)
      'disabled
    (let* ((timeout-s (ellama-tools--mandatory-effective-timeout
                       ellama-tools-unsandboxed-confirm-timeout))
           (cmd-short (string-truncate-left
                       (replace-regexp-in-string "[\n\r\t]+" " " (or cmd ""))
                       ellama-tools-argument-max-length))
           (reason-str (if (and (stringp reason) (not (string-empty-p (string-trim reason))))
                           (string-trim reason)
                         "(none provided)"))
           (prompt (format "[UNSANDBOXED] Run OUTSIDE srt sandbox: %s?" cmd-short))
           (details
            (concat
             "WARNING: This command will run directly on the host WITHOUT\n"
             "`srt' sandbox restrictions.  Other commands and running background\n"
             "processes remain unaffected and will not be interrupted.\n"
             (if background
                 "Note: If promoted to background, sending further stdin via\n\
`shell_process' will also require mandatory confirmation.\n\n"
               "\n")
             (format "Command:    %s\n" (or cmd ""))
             (format "Directory:  %s\n" (or directory ""))
             (format "Background: %s\n" (if background "yes" "no"))
             (format "Reason:     %s\n" reason-str)
             (format "Timeout:    %gs (fail-closed: auto-denied on timeout)\n"
                     timeout-s))))
      (ellama-tools--confirm-mandatory-detailed prompt details timeout-s))))

(defun ellama-tools--approve-unsandboxed-send (entry payload send-eof)
  "Request mandatory fail-closed approval to send PAYLOAD/SEND-EOF to ENTRY.
Return symbol `approved', `disabled', `rejected', or `timed-out'."
  (if (not ellama-tools-allow-unsandboxed-commands)
      'disabled
    (let* ((timeout-s (ellama-tools--mandatory-effective-timeout
                       ellama-tools-unsandboxed-confirm-timeout))
           (id (or (plist-get entry :id) "?"))
           (preview (cond
                     ((and payload send-eof)
                      (format "%s (+EOF)"
                              (ellama-tools--format-single-line-preview
                               payload ellama-tools-argument-max-length)))
                     (payload
                      (ellama-tools--format-single-line-preview
                       payload ellama-tools-argument-max-length))
                     (send-eof "EOF")
                     (t "(empty)")))
           (prompt (format "[UNSANDBOXED] Send stdin to host process %s: %s?"
                           id preview))
           (details
            (concat
             "WARNING: Process " id " is running directly on the host WITHOUT\n"
             "`srt' sandbox restrictions.\n\n"
             (format "Process ID: %s\n" id)
             (format "Command:    %s\n" (or (plist-get entry :cmd) ""))
             (format "Directory:  %s\n" (or (plist-get entry :directory) ""))
             (format "Input:      %s\n" (or payload "(none)"))
             (format "Send EOF:   %s\n" (if send-eof "yes" "no"))
             (format "Timeout:    %gs (fail-closed: auto-denied on timeout)\n"
                     timeout-s))))
      (ellama-tools--confirm-mandatory-detailed prompt details timeout-s))))

(defun ellama-tools-shell-command-tool
    (callback cmd &optional timeout background no-sandbox reason)
  "Execute shell command CMD.
CALLBACK – function called once with the result string.
TIMEOUT is the optional command timeout in seconds.
When BACKGROUND is non-nil (or nil while
`ellama-tools-shell-command-timeout-action' is `background'), a process
still running after TIMEOUT is promoted to a managed background process
instead of being killed.  An explicit false (`:json-false') disables
background promotion even when the global timeout action is `background'.
When NO-SANDBOX is non-nil and `ellama-tools-use-srt' is enabled, request
explicit mandatory user approval (with a fail-closed timeout) to run ONLY
this command outside `srt', displaying optional REASON."
  (let* ((want-unsandboxed (and ellama-tools-use-srt
                                (ellama-tools--json-truthy-p no-sandbox)))
         (explicit-bg (ellama-tools--json-truthy-p background))
         (explicit-no-bg (eq background :json-false))
         (promote-to-bg
          (cond
           (explicit-bg t)
           (explicit-no-bg nil)
           (t (eq ellama-tools-shell-command-timeout-action 'background))))
         (workdir default-directory)
         (approval
          (if want-unsandboxed
              (ellama-tools--approve-unsandboxed-command
               cmd workdir promote-to-bg reason)
            'not-needed)))
    (if (and want-unsandboxed (not (eq approval 'approved)))
        (funcall
         callback
         (pcase approval
           ('disabled
            "Unsandboxed execution is disabled (`ellama-tools-allow-unsandboxed-commands' is nil).")
           ('timed-out
            (format
             "Timed out after %gs waiting for mandatory user approval to run outside the sandbox (fail-closed: denied)."
             (ellama-tools--mandatory-effective-timeout
              ellama-tools-unsandboxed-confirm-timeout)))
           (_
            "Unsandboxed execution was denied by the user.")))
      (let* ((argv (let ((ellama-tools-use-srt (and ellama-tools-use-srt
                                                    (not want-unsandboxed))))
                     (ellama-tools--command-argv
                      shell-file-name shell-command-switch cmd)))
             (timeout (ellama-tools--shell-command-timeout timeout))
             (default-wait (ellama-tools--shell-command-timeout nil))
             (wait-timeout (if explicit-bg
                               (min timeout default-wait)
                             timeout))
             (process-environment
              (ellama-tools--shell-command-process-environment))
             (session (ellama-tools--active-session))
             (file-buffers
              (ellama-tools--prepare-shell-command-file-buffers
               workdir)))
        (condition-case err
            (let ((buf (get-buffer-create
                        (concat (make-temp-name " *ellama shell command") "*")))
                  process fg-entry timer done timed-out promoted write-origin tracked-digest backup-plan)
              (cl-labels
                  ((command-output ()
                     ;; trim trailing newline to reduce noisy tool output
                     (ellama-tools--sanitize-tool-text-output
                      (string-trim-right
                       (with-current-buffer buf (buffer-string))
                       "\n")
                      "Command output"))
                   (timeout-result ()
                     (let ((output (command-output)))
                       (if (string-empty-p output)
                           (format "Command timed out after %s seconds."
                                   wait-timeout)
                         (format "Command timed out after %s seconds.\n%s"
                                 wait-timeout output))))
                   (finish (result &optional keep-buffer)
                     (unless done
                       (setq done t)
                       (when fg-entry
                         (setq ellama-tools--active-shell-commands
                               (delq fg-entry ellama-tools--active-shell-commands))
                         (setq fg-entry nil))
                       (when timer
                         (cancel-timer timer))
                       (unwind-protect
                           (let ((warnings
                                  (ellama-tools--restore-shell-command-file-buffers
                                   file-buffers)))
                             (funcall
                              callback
                              (ellama-tools--shell-command-result-with-buffer-warnings
                               result warnings)))
                         (when (and (not keep-buffer) (buffer-live-p buf))
                           (kill-buffer buf)))))
                   (finish-process (proc)
                     (unless promoted
                       (if timed-out
                           (finish (timeout-result))
                         (let* ((output (command-output))
                                (exit-code (process-exit-status proc))
                                (result
                                 (cond
                                  ((and (string= output "") (zerop exit-code))
                                   "Command completed successfully with no output.")
                                  ((string= output "")
                                   (format
                                    "Command failed with exit code %d and no output."
                                    exit-code))
                                  ((zerop exit-code)
                                   output)
                                  (t
                                   (format "Command failed with exit code %d.\n%s"
                                           exit-code output)))))
                           (when (zerop exit-code)
                             (when write-origin
                               (ellama-tools--record-session-write session write-origin tracked-digest))
                             (when backup-plan
                               (ellama-tools--record-file-backup session backup-plan)))
                           (finish result))))))
                (when-let* ((session)
                            (overwrite (ellama-tools--literal-overwrite cmd))
                            (digest (ellama-tools--literal-writer-digest (cdr overwrite))))
                  (setq write-origin (ellama-tools--session-write-origin session (car overwrite))
                        tracked-digest digest))
                (when session
                  (setq backup-plan (ellama-tools--shell-backup-plan cmd)))
                (when (and ellama-tools--confirmed-rm-git-evidence
                           (not (equal ellama-tools--confirmed-rm-git-evidence
                                       (ellama-tools--rm-git-commit cmd))))
                  (kill-buffer buf)
                  (user-error
                   (concat "Ellama could not reverify the file against Git "
                           "before execution. Submit the tool call again.")))
                (when (and ellama-tools--shell-deletion-recovery
                           (not (equal ellama-tools--shell-deletion-recovery
                                       (ellama-tools--shell-deletion-evidence cmd))))
                  (kill-buffer buf)
                  (user-error (concat "Ellama could not reverify deletion recovery.  "
                                      "Submit the call again or use trash_files")))
                (when (and ellama-tools--overwrite-evidence
                           (not (ellama-tools--shell-overwrite-evidence-current-p
                                 cmd ellama-tools--overwrite-evidence session)))
                  (kill-buffer buf)
                  (user-error "%s"
                              (if (eq (plist-get ellama-tools--overwrite-evidence :source)
                                      'shell-no-outputs)
                                  "Ellama could not reverify the shell command. Submit it again."
                                (concat "Ellama could not reverify the overwrite target."
                                        ellama-tools--overwrite-retry-hint))))
                (setq process
                      (apply #'start-file-process
                             "*ellama-shell-command*" buf
                             (car argv) (cdr argv)))
                (setq fg-entry
                      (list :process process
                            :buffer buf
                            :cmd cmd
                            :directory workdir
                            :session-key (ellama-tools--process-session-key session)
                            :parent-session-key (ellama-tools--process-parent-session-key session)
                            :unsandboxed (and want-unsandboxed t)
                            :sandboxed (and ellama-tools-use-srt (not want-unsandboxed) t)
                            :started-at (float-time)))
                (push fg-entry ellama-tools--active-shell-commands)
                (set-process-sentinel
                 process
                 (lambda (proc _)
                   (when (not (process-live-p proc))
                     (finish-process proc))))
                (setq timer
                      (run-at-time
                       wait-timeout nil
                       (lambda ()
                         (when (and process (process-live-p process))
                           (if promote-to-bg
                               (progn
                                 (setq promoted t)
                                 (when fg-entry
                                   (setq ellama-tools--active-shell-commands
                                         (delq fg-entry ellama-tools--active-shell-commands))
                                   (setq fg-entry nil))
                                 (let* ((entry (ellama-tools--register-background-process
                                                process buf cmd workdir session want-unsandboxed
                                                (when (or write-origin backup-plan)
                                                  (list :session session
                                                        :write-origin write-origin
                                                        :tracked-digest tracked-digest
                                                        :backup-plan backup-plan))))
                                        (id (plist-get entry :id))
                                        (initial (ellama-tools--process-raw-output entry t))
                                        (safe (ellama-tools--sanitize-tool-text-output
                                               initial
                                               (format "Process %s output" id)))
                                        (summary
                                         (concat
                                          (format "Process %s is still running in the background after %s seconds.\n"
                                                  id wait-timeout)
                                          (format "Command: %s\n" cmd)
                                          (format "Use `shell_process' with id %S to read output, wait for a pattern/exit, send input, or stop it."
                                                  id)
                                          (if (string-empty-p safe)
                                              ""
                                            (concat "\n\nInitial output:\n" safe)))))
                                   (finish summary t)))
                             (setq timed-out t)
                             (let ((result (timeout-result)))
                               (ellama-tools--process-signal-group process 'SIGTERM)
                               (delete-process process)
                               (finish result)))))))))
          (error
           (let ((warnings
                  (ellama-tools--restore-shell-command-file-buffers file-buffers)))
             (funcall
              callback
              (ellama-tools--shell-command-result-with-buffer-warnings
               (format "Failed to start shell command: %s"
                       (error-message-string err))
               warnings))))))))
  ;; async tool should always return nil
  ;; to work properly with the llm library
  nil)

(ellama-tools-define-tool
 '(:function
   ellama-tools-shell-command-tool
   :name
   "shell_command"
   :async t
   :args
   ((:name
     "cmd"
     :type
     string
     :description
     "Shell command to execute. Quote file paths containing spaces and preserve the exact characters in each path.")
    (:name
     "timeout"
     :type
     number
     :optional
     t
     :description
     "Wait timeout in seconds. Defaults to 5.")
    (:name
     "background"
     :type
     boolean
     :optional
     t
     :description
     "When true, promote the command to a managed background process if still running after a short initial wait (at most min(timeout, default timeout)), returning its process id for `shell_process'. When omitted, follows `ellama-tools-shell-command-timeout-action' (default: background). When false, kill on timeout instead of promoting.")
    (:name
     "no_sandbox"
     :type
     boolean
     :optional
     t
     :description
     "When true, request explicit mandatory user approval (fail-closed on timeout) to run ONLY this single command outside the `srt' sandbox without affecting other commands or running background processes. Also supports opening an unsandboxed `ixtty' session via `ixtty open --unsandboxed -- ...'.")
    (:name
     "reason"
     :type
     string
     :optional
     t
     :description
     "Short explanation shown to the user for why `no_sandbox' is required."))
   :description
   "Execute shell command CMD."))

(defun ellama-tools--parse-process-signal (signal-name)
  "Normalize SIGNAL-NAME string into a signal symbol, or nil if invalid."
  (pcase (upcase (string-trim (or signal-name "SIGINT")))
    ((or "SIGINT" "INT") 'SIGINT)
    ((or "SIGTERM" "TERM") 'SIGTERM)
    ((or "SIGKILL" "KILL") 'SIGKILL)
    (_ nil)))

(defun ellama-tools-shell-process-tool
    (callback action &optional id since-last tail-lines wait-seconds
              wait-pattern wait-exit input eof signal newline)
  "Manage background shell processes created by `shell_command'.
CALLBACK is called once with the result string.
ACTION is one of \"list\", \"read\", \"send\", or \"stop\".
ID identifies the target process (for example \"p1\").
SINCE-LAST, TAIL-LINES, WAIT-SECONDS, WAIT-PATTERN, and WAIT-EXIT control
output reading and waiting.  INPUT, EOF, and NEWLINE send stdin data.
SIGNAL selects the stop signal (\"SIGINT\", \"SIGTERM\", or \"SIGKILL\")."
  (let* ((act (downcase (string-trim (or action ""))))
         (session-key (ellama-tools--process-session-key))
         (immediate
          (pcase act
            ("list"
             (let (rows)
               (maphash
                (lambda (_k entry)
                  (when (ellama-tools--process-accessible-p entry session-key)
                    (let* ((live (ellama-tools--process-entry-live-p entry))
                           (status (if live
                                       "running"
                                     (symbol-name (or (plist-get entry :status) 'exited))))
                           (code (plist-get entry :exit-code))
                           (idle (max 0.0 (- (float-time)
                                             (or (plist-get entry :last-output-at)
                                                 (plist-get entry :started-at)
                                                 (float-time))))))
                      (push (format "%s  %-8s%s  %s  idle=%.1fs  cmd=%s"
                                    (plist-get entry :id)
                                    status
                                    (if (and (not live) (integerp code))
                                        (format "(%d)" code)
                                      "")
                                    (cond
                                     ((plist-get entry :unsandboxed) "sandbox=none")
                                     ((plist-get entry :sandboxed) "sandbox=srt")
                                     (t "sandbox=off"))
                                    idle
                                    (plist-get entry :cmd))
                            rows))))
                ellama-tools--processes)
               (if rows
                   (mapconcat #'identity (sort rows #'string<) "\n")
                 "No managed background processes.")))
            ("read"
             (if (not (and (stringp id) (not (string-empty-p id))))
                 "Missing required `id' for action \"read\"."
               (let ((entry (gethash id ellama-tools--processes)))
                 (if (or (not entry)
                         (not (ellama-tools--process-accessible-p entry session-key)))
                     (format "Unknown process id %S.  Use action \"list\" to inspect managed processes." id)
                   (let* ((tail (when (and (numberp tail-lines) (> tail-lines 0))
                                  (truncate tail-lines)))
                          (incremental (if (null since-last)
                                           (not tail)
                                         (ellama-tools--json-truthy-p since-last)))
                          (wait-s (if (and (numberp wait-seconds) (> wait-seconds 0))
                                      (min 120.0 (float wait-seconds))
                                    0.0))
                          (want-exit (ellama-tools--json-truthy-p wait-exit))
                          (pat (when (and (stringp wait-pattern)
                                          (not (string-empty-p wait-pattern)))
                                 wait-pattern))
                          (live (ellama-tools--process-entry-live-p entry))
                          (peek (ellama-tools--process-peek-output entry incremental))
                          (pat-hit (and pat (string-match-p pat peek)))
                          (ready-now
                           (or (<= wait-s 0.0)
                               (not live)
                               pat-hit
                               (and (not pat) (not want-exit)
                                    (not (string-empty-p peek))))))
                     (if ready-now
                         (let ((out (ellama-tools--process-raw-output
                                     entry incremental tail)))
                           (ellama-tools--process-format-read-result
                            entry out (or pat-hit (and want-exit (not live))) nil))
                       (let* ((waiter (list :done nil
                                            :pattern pat
                                            :wait-exit want-exit
                                            :since-last incremental
                                            :tail-lines tail
                                            :callback callback
                                            :timer nil))
                              (tm (run-at-time
                                   wait-s nil
                                   (lambda ()
                                     (unless (plist-get waiter :done)
                                       (plist-put waiter :done t)
                                       (plist-put entry :waiters
                                                  (delq waiter (plist-get entry :waiters)))
                                       (let* ((out (ellama-tools--process-raw-output
                                                    entry incremental tail))
                                              (hint
                                               (when (and incremental pat
                                                          (string-match-p
                                                           pat
                                                           (ellama-tools--process-peek-output
                                                            entry nil)))
                                                 "Note: wait_pattern already matches earlier output; pass since_last=false to inspect the full buffer.")))
                                         (funcall callback
                                                  (ellama-tools--process-format-read-result
                                                   entry out nil t hint))))))))
                         (plist-put waiter :timer tm)
                         (plist-put entry :waiters
                                    (append (plist-get entry :waiters) (list waiter)))
                         nil)))))))
            ("send"
             (if (not (and (stringp id) (not (string-empty-p id))))
                 "Missing required `id' for action \"send\"."
               (let ((entry (gethash id ellama-tools--processes)))
                 (cond
                  ((or (not entry)
                       (not (ellama-tools--process-accessible-p entry session-key)))
                   (format "Unknown process id %S.  Use action \"list\" to inspect managed processes." id))
                  ((not (ellama-tools--process-entry-live-p entry))
                   (format "Process %s is no longer running." id))
                  (t
                   (let* ((proc (plist-get entry :process))
                          (send-eof (ellama-tools--json-truthy-p eof))
                          (append-nl (if (null newline)
                                         t
                                       (ellama-tools--json-truthy-p newline)))
                          (payload
                           (when (and (stringp input) (> (length input) 0))
                             (if (and append-nl (not (string-suffix-p "\n" input)))
                                 (concat input "\n")
                               input)))
                          (approval
                           (if (and ellama-tools-use-srt
                                    (plist-get entry :unsandboxed))
                               (ellama-tools--approve-unsandboxed-send
                                entry payload send-eof)
                             'not-needed)))
                     (if (and ellama-tools-use-srt
                              (plist-get entry :unsandboxed)
                              (not (eq approval 'approved)))
                         (pcase approval
                           ('disabled
                            "Sending stdin to unsandboxed processes is disabled (`ellama-tools-allow-unsandboxed-commands' is nil).")
                           ('timed-out
                            (format
                             "Timed out after %gs waiting for mandatory user approval to send stdin to unsandboxed process %s (fail-closed: denied)."
                             (ellama-tools--mandatory-effective-timeout
                              ellama-tools-unsandboxed-confirm-timeout)
                             id))
                           (_
                            (format "Sending stdin to unsandboxed process %s was denied by the user." id)))
                       (condition-case err
                           (progn
                             (when payload
                               (process-send-string proc payload))
                             (when send-eof
                               (process-send-eof proc))
                             (format "Sent %s to process %s."
                                     (cond
                                      ((and payload send-eof)
                                       (format "%d bytes and EOF" (string-bytes payload)))
                                      (payload
                                       (format "%d bytes" (string-bytes payload)))
                                      (send-eof "EOF")
                                      (t "nothing"))
                                     id))
                         (error
                          (format "Failed to send input to process %s: %s"
                                  id (error-message-string err)))))))))))
            ("stop"
             (if (not (and (stringp id) (not (string-empty-p id))))
                 "Missing required `id' for action \"stop\"."
               (let ((entry (gethash id ellama-tools--processes))
                     (sig (ellama-tools--parse-process-signal signal)))
                 (cond
                  ((or (not entry)
                       (not (ellama-tools--process-accessible-p entry session-key)))
                   (format "Unknown process id %S.  Use action \"list\" to inspect managed processes." id))
                  ((not sig)
                   (format "Invalid signal %S (expected SIGINT, SIGTERM, or SIGKILL)." signal))
                  ((not (ellama-tools--process-entry-live-p entry))
                   (format "Process %s has already stopped (exit code %s)."
                           id (or (plist-get entry :exit-code) "unknown")))
                  (t
                   (ellama-tools--stop-process-entry entry sig)
                   (format "Sent %s to process %s (and its process group)."
                           (symbol-name sig) id))))))
            (_
             (format "Unknown action %S (expected \"list\", \"read\", \"send\", or \"stop\")."
                     action)))))
    (when immediate
      (funcall callback immediate)))
  nil)

(ellama-tools-define-tool
 '(:function
   ellama-tools-shell-process-tool
   :name
   "shell_process"
   :async t
   :args
   ((:name
     "action"
     :type
     string
     :description
     "Operation to perform: \"list\", \"read\", \"send\", or \"stop\".")
    (:name
     "id"
     :type
     string
     :optional
     t
     :description
     "Managed process ID returned by `shell_command' (for example \"p1\").")
    (:name
     "since_last"
     :type
     boolean
     :optional
     t
     :description
     "For \"read\": return only unread output since the previous read (defaults to true, or false when tail_lines is specified without since_last).")
    (:name
     "tail_lines"
     :type
     number
     :optional
     t
     :description
     "For \"read\": return only the last N lines (reads from full buffer unless since_last is explicitly true).")
    (:name
     "wait_seconds"
     :type
     number
     :optional
     t
     :description
     "For \"read\": asynchronously wait up to N seconds (max 120) for new output, wait_pattern, or exit.")
    (:name
     "wait_pattern"
     :type
     string
     :optional
     t
     :description
     "For \"read\": Emacs regexp to wait for in normalized output.")
    (:name
     "wait_exit"
     :type
     boolean
     :optional
     t
     :description
     "For \"read\": wait until the process exits (up to wait_seconds).")
    (:name
     "input"
     :type
     string
     :optional
     t
     :description
     "For \"send\": text to write to the process stdin. A trailing newline is appended automatically unless newline is false.")
    (:name
     "eof"
     :type
     boolean
     :optional
     t
     :description
     "For \"send\": send EOF to close the process stdin.")
    (:name
     "signal"
     :type
     string
     :optional
     t
     :description
     "For \"stop\": signal to send (\"SIGINT\", \"SIGTERM\", or \"SIGKILL\").")
    (:name
     "newline"
     :type
     boolean
     :optional
     t
     :description
     "For \"send\": append a trailing newline if input does not already end with one (default true). Set to false to send raw bytes."))
   :description
   "Inspect, wait for output from, send stdin to, or stop managed background shell processes."))

(defun ellama-tools--display-list-buffer (buf display-fn)
  "Display list buffer BUF via DISPLAY-FN, defaulting to `pop-to-buffer'."
  (let ((fn (or display-fn #'pop-to-buffer)))
    (if (and (functionp fn)
             (eq (car-safe (func-arity fn)) 2))
        (pop-to-buffer buf (list fn))
      (funcall fn buf))))

(defun ellama-tools--format-single-line-preview (text max-len)
  "Collapse whitespace in TEXT into one line truncated to MAX-LEN chars."
  (let ((clean (string-trim
                (replace-regexp-in-string "[ \t\n\r]+" " " (or text "")))))
    (if (> (length clean) max-len)
        (concat (substring clean 0 (max 0 (- max-len 3))) "...")
      clean)))

(defun ellama-tools--status-face (status)
  "Return face symbol appropriate for process or subagent STATUS."
  (cond
   ((equal status "running") 'success)
   ((equal status "queued") 'warning)
   ((or (equal status "done")
        (equal status "exited")
        (equal status "exited(0)"))
    'shadow)
   (t 'error)))

(defun ellama-tools--sandbox-face (sandbox)
  "Return face symbol appropriate for SANDBOX label."
  (cond
   ((equal sandbox "none") 'warning)
   ((equal sandbox "srt") 'font-lock-type-face)
   (t 'shadow)))

(defvar-local ellama-tools--output-list-command nil
  "Interactive command to return from an output buffer to its list buffer.")

(defun ellama-tools--output-back-to-list ()
  "Return from an Ellama output buffer to its originating list buffer."
  (interactive)
  (let ((cmd ellama-tools--output-list-command))
    (unless (functionp cmd)
      (user-error "No originating list buffer"))
    (let ((ellama-tools-process-list-display-function #'switch-to-buffer)
          (ellama-tools-subagent-list-display-function #'switch-to-buffer))
      (funcall cmd))))

(defvar ellama-tools-output-font-lock-keywords
  '(("^\\(ID\\|Session ID\\|Status\\|Sandbox\\|Directory\\|Command\\|Role\\|Steps\\|Parent\\|Buffer\\|Task\\):"
     1 font-lock-keyword-face)
    ("^Status:[ \t]+\\(running\\)$" 1 'success)
    ("^Status:[ \t]+\\(queued\\)$" 1 'warning)
    ("^Status:[ \t]+\\(done\\|exited\\(?: (exit code 0)\\)?\\)$" 1 'shadow)
    ("^Status:[ \t]+\\(killed\\|stopped\\|cancelled\\|exited (exit code -?[1-9][0-9]*)\\)$"
     1 'error)
    ("^Sandbox:[ \t]+\\(none\\)$" 1 'warning)
    ("^Sandbox:[ \t]+\\(srt\\)$" 1 'font-lock-type-face)
    ("^Sandbox:[ \t]+\\(off\\)$" 1 'shadow)
    ("^\\(-\\{72\\}\\)$" 1 'shadow))
  "Font-lock keywords for `ellama-tools-output-mode'.")

(defvar ellama-tools-output-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map special-mode-map)
    (define-key map (kbd "l") #'ellama-tools--output-back-to-list)
    (define-key map (kbd "^") #'ellama-tools-switch-to-parent-session)
    map)
  "Keymap for `ellama-tools-output-mode'.")

(define-derived-mode ellama-tools-output-mode special-mode
  "Ellama-Output"
  "Major mode for inspecting Ellama process and subagent output buffers.
Use `g' to refresh, `l' to return to the originating list, `^' to jump
to the parent session when available, or `q' to quit."
  (setq-local font-lock-defaults '(ellama-tools-output-font-lock-keywords t)))

(defun ellama-tools--render-process-output-buffer (entry out-buf)
  "Render read-only normalized output of process ENTRY into OUT-BUF."
  (let* ((id (or (plist-get entry :id) "fg"))
         (live (ellama-tools--process-entry-live-p entry))
         (status (if live
                     "running"
                   (symbol-name (or (plist-get entry :status) 'exited))))
         (code (plist-get entry :exit-code))
         (sandbox (cond
                   ((plist-get entry :unsandboxed) "none")
                   ((plist-get entry :sandboxed) "srt")
                   (t "off")))
         (pbuf (plist-get entry :buffer))
         (output
          (if (buffer-live-p pbuf)
              (with-current-buffer pbuf
                (ellama-tools--normalize-process-output
                 (buffer-substring-no-properties (point-min) (point-max))))
            "(process output buffer is no longer available)")))
    (with-current-buffer out-buf
      (unless (derived-mode-p 'ellama-tools-output-mode)
        (ellama-tools-output-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "ID:        %s\n" id))
        (insert (format "Status:    %s%s\n"
                        status
                        (if (and (not live) (integerp code))
                            (format " (exit code %d)" code)
                          "")))
        (insert (format "Sandbox:   %s\n" sandbox))
        (when-let* ((dir (plist-get entry :directory)))
          (insert (format "Directory: %s\n" dir)))
        (insert (format "Command:   %s\n" (or (plist-get entry :cmd) "")))
        (insert (make-string 72 ?-) "\n")
        (insert (if (string-empty-p output) "(no output yet)\n" output))
        (unless (bolp) (insert "\n"))
        (goto-char (point-max)))
      (setq-local ellama-tools--output-list-command #'ellama-tools-list-processes)
      (setq-local revert-buffer-function
                  (lambda (_ignore-auto _noconfirm)
                    (ellama-tools--render-process-output-buffer
                     entry (current-buffer))))
      (font-lock-ensure))))

(defun ellama-tools--processes-view-output ()
  "Display read-only normalized output for the process at point in this window."
  (interactive)
  (let ((entry (tabulated-list-get-id)))
    (unless entry
      (user-error "No process on this line"))
    (let* ((id (or (plist-get entry :id) "fg"))
           (out-buf (get-buffer-create
                     (format "*Ellama Process Output: %s*" id))))
      (ellama-tools--render-process-output-buffer entry out-buf)
      (switch-to-buffer out-buf))))

(defun ellama-tools--processes-stop-at-point ()
  "Stop the running Ellama shell process at point."
  (interactive)
  (let ((entry (tabulated-list-get-id)))
    (unless entry
      (user-error "No process on this line"))
    (let ((id (or (plist-get entry :id) "fg")))
      (unless (ellama-tools--process-entry-live-p entry)
        (user-error "Process %s is not running" id))
      (ellama-tools--stop-process-entry entry 'SIGTERM)
      (tabulated-list-revert)
      (message "Ellama: sent SIGTERM to process %s." id))))

(defun ellama-tools--processes-tabulated-entries ()
  "Return `tabulated-list-entries' for `*Ellama Processes*'."
  (setq ellama-tools--active-shell-commands
        (cl-remove-if-not #'ellama-tools--process-entry-live-p
                          ellama-tools--active-shell-commands))
  (let (fg-rows bg-rows)
    (dolist (entry ellama-tools--active-shell-commands)
      (let* ((pbuf (plist-get entry :buffer))
             (buf-label (if (buffer-live-p pbuf)
                            (string-trim (buffer-name pbuf))
                          "(killed)"))
             (sandbox (cond
                       ((plist-get entry :unsandboxed) "none")
                       ((plist-get entry :sandboxed) "srt")
                       (t "off")))
             (cmd-preview (ellama-tools--format-single-line-preview
                           (plist-get entry :cmd) 120)))
        (push (list entry
                    (vector
                     (propertize "fg" 'face 'font-lock-constant-face)
                     (propertize "running" 'face 'success)
                     (propertize sandbox 'face (ellama-tools--sandbox-face sandbox))
                     (propertize buf-label
                                 'face (if (buffer-live-p pbuf)
                                           'font-lock-variable-name-face
                                         'shadow))
                     cmd-preview))
              fg-rows)))
    (maphash
     (lambda (_id entry)
       (let* ((live (ellama-tools--process-entry-live-p entry))
              (status (if live
                          "running"
                        (symbol-name (or (plist-get entry :status) 'exited))))
              (code (plist-get entry :exit-code))
              (status-label (if (and (not live) (integerp code))
                                (format "%s(%d)" status code)
                              status))
              (pbuf (plist-get entry :buffer))
              (buf-label (if (buffer-live-p pbuf)
                             (string-trim (buffer-name pbuf))
                           "(killed)"))
              (sandbox (cond
                        ((plist-get entry :unsandboxed) "none")
                        ((plist-get entry :sandboxed) "srt")
                        (t "off")))
              (cmd-preview (ellama-tools--format-single-line-preview
                            (plist-get entry :cmd) 120))
              (id (or (plist-get entry :id) "")))
         (push (cons id
                     (list entry
                           (vector
                            (propertize id 'face 'font-lock-constant-face)
                            (propertize status-label
                                        'face (ellama-tools--status-face status-label))
                            (propertize sandbox
                                        'face (ellama-tools--sandbox-face sandbox))
                            (propertize buf-label
                                        'face (if (buffer-live-p pbuf)
                                                  'font-lock-variable-name-face
                                                'shadow))
                            cmd-preview)))
               bg-rows)))
     ellama-tools--processes)
    (append (nreverse fg-rows)
            (mapcar #'cdr
                    (sort bg-rows (lambda (a b) (string< (car a) (car b))))))))

(defvar ellama-tools-processes-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "RET") #'ellama-tools--processes-view-output)
    (define-key map (kbd "<return>") #'ellama-tools--processes-view-output)
    (define-key map (kbd "k") #'ellama-tools--processes-stop-at-point)
    map)
  "Keymap for `ellama-tools-processes-mode'.")

(define-derived-mode ellama-tools-processes-mode tabulated-list-mode
  "Ellama-Processes"
  "Major mode for inspecting active and managed Ellama shell processes.
Use `n' and `p' to move between rows, RET to inspect process output, `k'
to stop a running process, `S' to sort by column, `g' to refresh, or `q'
to quit."
  (setq tabulated-list-format
        [("ID" 6 t)
         ("STATUS" 12 t)
         ("SANDBOX" 9 t)
         ("BUFFER" 28 t)
         ("COMMAND" 0 t)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-entries #'ellama-tools--processes-tabulated-entries)
  (tabulated-list-init-header)
  (hl-line-mode 1))

;;;###autoload
(defun ellama-tools-list-processes ()
  "Display active and managed Ellama shell processes in a buffer.
Press RET on a process line to inspect its output in a read-only buffer,
or `k' to stop a running process."
  (interactive)
  (let ((buf (get-buffer-create "*Ellama Processes*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'ellama-tools-processes-mode)
        (ellama-tools-processes-mode))
      (tabulated-list-revert))
    (ellama-tools--display-list-buffer
     buf ellama-tools-process-list-display-function)))

;;;###autoload
(defun ellama-tools-stop-all-processes ()
  "Stop all managed Ellama background shell processes."
  (interactive)
  (let ((stopped 0))
    (maphash
     (lambda (_id entry)
       (when (ellama-tools--process-entry-live-p entry)
         (ellama-tools--stop-process-entry entry 'SIGTERM)
         (setq stopped (1+ stopped))))
     ellama-tools--processes)
    (message "Ellama: stopped %d managed background process(es)." stopped)))

(defun ellama-tools--trash-file-paths (file-names)
  "Validate FILE-NAMES and return their absolute local paths.
Check every source write permission before moving any files."
  (unless (and (or (listp file-names) (vectorp file-names))
               (> (length file-names) 0))
    (error "Provide a nonempty array of file names"))
  (let (paths)
    (dolist (file-name (seq--into-list file-names))
      (unless (and (stringp file-name) (not (string-empty-p file-name)))
        (error "Each file name must be a nonempty string"))
      (let ((path (expand-file-name file-name)))
        (when (file-remote-p path)
          (error "Trash supports local paths only: %s" file-name))
        (unless (or (file-exists-p path) (file-symlink-p path))
          (error "Path does not exist: %s" file-name))
        (when-let* ((denial (ellama-tools--tool-check-file-access path 'write)))
          (error "%s" denial))
        (push path paths)))
    (nreverse paths)))

(defun ellama-tools--trash-command-argv (file-names)
  "Build the configured external trash command for FILE-NAMES.
Return an argv list; signal an error for invalid configuration or paths."
  (let* ((command ellama-tools-trash-command)
         (argv (if (stringp command) (list command) command)))
    (unless (and (consp argv) (cl-every #'stringp argv)
                 (not (string-empty-p (car argv))))
      (error "Configure `ellama-tools-trash-command' with a trash executable"))
    (let ((paths (ellama-tools--trash-file-paths file-names))
          (program (executable-find (car argv))))
      (unless program
        (error (concat "Trash executable `%s' was not found. Install it or "
                       "configure `ellama-tools-trash-command'")
               (car argv)))
      (append (list program) (cdr argv) paths))))

(defun ellama-tools-trash-files-tool (callback file-names)
  "Move FILE-NAMES to the trash and call CALLBACK with the result.
Use `ellama-tools-trash-command'.  Never fall back to permanent deletion."
  (let ((moved 0))
    (condition-case err
        (if (eq ellama-tools-trash-command 'emacs)
            (progn
              (when (eq system-type 'windows-nt)
                (error (concat "Built-in Windows trash cannot guarantee recycling. "
                               "Configure an external trash command that "
                               "refuses permanent deletion")))
              (when ellama-tools-use-srt
                (error (concat "Built-in Emacs trash cannot run inside SRT. "
                               "Configure `ellama-tools-trash-command' with "
                               "an external trash executable")))
              (dolist (path (ellama-tools--trash-file-paths file-names))
                (move-file-to-trash path)
                (cl-incf moved))
              (funcall callback (format "Moved %d path(s) to trash using Emacs."
                                        moved)))
          (let ((argv (ellama-tools--trash-command-argv file-names)))
            (ellama-tools-shell-command-tool
             callback (ellama-tools--shell-quote-command (car argv) (cdr argv)))))
      (error
       (funcall callback
                (format "Cannot move files to trash (%d moved by Emacs): %s"
                        moved (error-message-string err))))))
  nil)

(ellama-tools-define-tool
 '(:function ellama-tools-trash-files-tool
             :name "trash_files"
             :async t
             :args ((:name "file_names"
                           :type array
                           :items (:type string)
                           :description "Local file or directory paths to move to the trash."))
             :description
             "Move local files or directories to the operating system trash for recovery.
Prefer this tool to permanent deletion when removing valuable or uncertain
files. Uses the user-configured trash command; reports an error if unavailable.
Paths are literal; glob patterns are not expanded. Never empties the trash."))

(defun ellama-tools--grep-resolve-backend ()
  "Return effective search backend symbol (`rg' or `grep')."
  (pcase ellama-tools-grep-backend
    ('rg 'rg)
    ('grep 'grep)
    (_ (if (executable-find "rg") 'rg 'grep))))

(defun ellama-tools--grep-case-args (case-sensitive)
  "Return grep/rg arguments for CASE-SENSITIVE matching."
  (unless (ellama-tools--json-truthy-p case-sensitive)
    '("-i")))

(defun ellama-tools--grep-context-args (context-lines)
  "Return `-C' arguments for CONTEXT-LINES (clamped to 0..5)."
  (when (and (numberp context-lines) (> context-lines 0))
    (list "-C" (number-to-string (min 5 (truncate context-lines))))))

(defun ellama-tools--grep-search-args (case-sensitive &optional regex backend)
  "Return backend arguments for CASE-SENSITIVE and REGEX matching.
BACKEND is `rg' or `grep' (defaults to `grep')."
  (let ((use-regex (ellama-tools--json-truthy-p regex)))
    (append
     (ellama-tools--grep-case-args case-sensitive)
     (cond
      ((not use-regex) '("-F"))
      ((eq backend 'rg) nil)
      (t '("-E"))))))

(defun ellama-tools--pattern-looks-like-regex-p (pattern)
  "Return non-nil when PATTERN has common regular expression syntax."
  (and (stringp pattern)
       (> (length pattern) 1)
       (let ((case-fold-search nil))
         (or (string-match-p (rx (or ".*" ".+" "(?" "[^")) pattern)
             (string-match-p
              (rx "[" (any "a-zA-Z0-9") "-" (any "a-zA-Z0-9") "]")
              pattern)
             (string-match-p (rx "\\" (any "dDwWsSbB")) pattern)
             (string-match-p (rx "{" (+ digit) "," (* digit) "}") pattern)
             (string-match-p (rx (not (any "\\")) "|") pattern)
             (and (string-prefix-p "^" pattern)
                  (not (string-prefix-p "^ " pattern)))
             (and (string-suffix-p "$" pattern)
                  (not (string-suffix-p "\\$" pattern)))))))

(defun ellama-tools--grep-no-matches-message (search-string target regex)
  "Return no-matches diagnostic for SEARCH-STRING in TARGET.
When REGEX is nil and SEARCH-STRING looks like a regular expression,
append a hint suggesting `regex=true'."
  (let ((base (format "No matches for %S in %s." search-string target)))
    (if (and (not regex)
             (ellama-tools--pattern-looks-like-regex-p search-string))
        (concat
         base
         " Note: searched as literal text (regex=false); pass regex=true "
         "if you intended a regular expression.")
      base)))

(defun ellama-tools--grep-dir-command
    (backend search-string case-sensitive regex file-glob context-lines)
  "Build directory search command argv for BACKEND.
SEARCH-STRING, CASE-SENSITIVE, REGEX, FILE-GLOB, and CONTEXT-LINES
control the search behavior."
  (let ((glob (when (and (stringp file-glob)
                         (not (string-empty-p (string-trim file-glob))))
                (string-trim file-glob)))
        (ctx (ellama-tools--grep-context-args context-lines)))
    (if (eq backend 'rg)
        (append
         (list "rg" "--color=never" "--no-heading" "--with-filename"
               "--line-number" "--hidden" "--no-ignore-parent"
               "--glob" "!.git")
         (ellama-tools--grep-search-args case-sensitive regex 'rg)
         ctx
         (when glob (list "--glob" glob))
         (list "-e" search-string "--" "."))
      (append
       (list "grep" "-r" "-I" "--color=never"
             "--exclude-dir=.git"
             "--exclude-dir=node_modules"
             "--exclude-dir=_build"
             "--exclude-dir=target")
       (when glob (list (concat "--include=" glob)))
       (ellama-tools--grep-search-args case-sensitive regex 'grep)
       ctx
       (list "-nH" "-e" search-string "--" ".")))))

(defun ellama-tools--grep-file-command
    (backend search-string truename case-sensitive regex context-lines)
  "Build single-file search command argv for BACKEND on TRUENAME.
SEARCH-STRING, CASE-SENSITIVE, REGEX, and CONTEXT-LINES control the
search behavior."
  (let ((ctx (ellama-tools--grep-context-args context-lines)))
    (if (eq backend 'rg)
        (append
         (list "rg" "--color=never" "--no-heading" "--no-filename"
               "--line-number")
         (ellama-tools--grep-search-args case-sensitive regex 'rg)
         ctx
         (list "-e" search-string "--" truename))
      (append
       (list "grep" "--color=never")
       (ellama-tools--grep-search-args case-sensitive regex 'grep)
       ctx
       (list "-nh" "-e" search-string "--" truename)))))

(defun ellama-tools-grep-tool
    (dir search-string &optional case-sensitive timeout regex file-glob
         context-lines)
  "Search for SEARCH-STRING in DIR files.
Matches as a literal string by default; pass REGEX non-nil for regular
expression matching.  Match case-insensitively unless CASE-SENSITIVE is
non-nil.  TIMEOUT is the optional command timeout in seconds.  FILE-GLOB
optionally restricts searched files (for example \"*.el\").
CONTEXT-LINES optionally includes up to 5 lines of surrounding context."
  (let ((search-dir (expand-file-name dir))
        (timeout (ellama-tools--shell-command-timeout timeout))
        (use-regex (ellama-tools--json-truthy-p regex)))
    (or (ellama-tools--tool-check-file-access search-dir 'list)
        (json-encode
         (cond
          ((not (file-exists-p search-dir))
           (format "Directory %s does not exist." search-dir))
          ((not (file-directory-p search-dir))
           (format "%s is not a directory." search-dir))
          (t
           (let* ((default-directory (file-name-as-directory search-dir))
                  (backend (ellama-tools--grep-resolve-backend))
                  (cmd (ellama-tools--grep-dir-command
                        backend search-string case-sensitive use-regex
                        file-glob context-lines)))
             (ellama-tools--grep-output
              (apply #'ellama-tools--call-command-with-timeout timeout cmd)
              (ellama-tools--grep-no-matches-message
               search-string search-dir use-regex)
              timeout
              use-regex))))))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-grep-tool
   :name
   "grep"
   :args
   ((:name
     "dir"
     :type
     string
     :description
     "Directory to search in.")
    (:name
     "search_string"
     :type
     string
     :description
     "Literal text to search for by default, or a regular expression when `regex' is true.")
    (:name
     "case_sensitive"
     :type
     boolean
     :optional
     t
     :description
     "When true, match case sensitively. Defaults to false.")
    (:name
     "timeout"
     :type
     number
     :optional
     t
     :description
     "Command timeout in seconds. Defaults to 5.")
    (:name
     "regex"
     :type
     boolean
     :optional
     t
     :description
     "When true, interpret `search_string' as a regular expression. When false or omitted, search for a literal fixed string.")
    (:name
     "file_glob"
     :type
     string
     :optional
     t
     :description
     "Optional glob pattern to filter files (for example \"*.el\" or \"tests/*\").")
    (:name
     "context_lines"
     :type
     integer
     :optional
     t
     :description
     "Optional number of surrounding context lines (0-5) to show before and after each match."))
   :description
   "Search directory files for a literal string (default) or a regular expression (when regex=true). Case-insensitive by default; respects .gitignore when ripgrep is available and skips .git and binary files."))

(defun ellama-tools-grep-in-file-tool
    (search-string file &optional case-sensitive regex context-lines)
  "Search for SEARCH-STRING in FILE.
Matches as a literal string by default; pass REGEX non-nil for regular
expression matching.  Match case-insensitively unless CASE-SENSITIVE is
non-nil.  CONTEXT-LINES optionally includes up to 5 lines of surrounding
context."
  (setq file (ellama-tools--resolve-read-file-name file))
  (let ((use-regex (ellama-tools--json-truthy-p regex)))
    (or (ellama-tools--tool-check-file-access file 'read)
        (json-encode
         (cond
          ((not (file-exists-p file))
           (format "File %s does not exist." file))
          ((file-directory-p file)
           (format "%s is a directory, not a file." file))
          (t
           (let* ((truename (file-truename file))
                  (backend (ellama-tools--grep-resolve-backend))
                  (cmd (ellama-tools--grep-file-command
                        backend search-string truename case-sensitive
                        use-regex context-lines)))
             (ellama-tools--grep-output
              (apply #'ellama-tools--call-command cmd)
              (ellama-tools--grep-no-matches-message
               search-string truename use-regex)
              nil
              use-regex))))))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-grep-in-file-tool
   :name "grep_in_file"
   :args ((:name "search_string" :type string
                 :description
                 "Literal text to search for by default, or a regular expression when `regex' is true.")
          (:name "file" :type string :description "File to search in.")
          (:name "case_sensitive" :type boolean :optional t
                 :description
                 "When true, match case sensitively. Defaults to false.")
          (:name "regex" :type boolean :optional t
                 :description
                 "When true, interpret `search_string' as a regular expression. When false or omitted, search for a literal fixed string.")
          (:name "context_lines" :type integer :optional t
                 :description
                 "Optional number of surrounding context lines (0-5) to show before and after each match."))
   :description
   "Search FILE for a literal string (default) or a regular expression (when regex=true). Case-insensitive by default."))

(defun ellama-tools-now-tool ()
  "Return current date, time and timezone."
  (format-time-string "%Y-%m-%d %H:%M:%S %Z"))

(ellama-tools-define-tool
 '(:function
   ellama-tools-now-tool
   :name
   "now"
   :args
   nil
   :description
   "Return current date, time and timezone."))

(defun ellama-tools-project-root-tool ()
  "Return current project root directory."
  (if-let* ((project (project-current nil)))
      (project-root project)
    (expand-file-name default-directory)))

(ellama-tools-define-tool
 '(:function
   ellama-tools-project-root-tool
   :name
   "project_root"
   :args
   nil
   :description
   "Return current project root directory."))

(defun ellama-tools-ask-user-tool (question &optional answer-variant-list)
  "Ask user a QUESTION to receive a clarification.
ANSWER-VARIANT-LIST is an optional list of possible answer variants."
  (if noninteractive
      (format
       (concat "Cannot prompt user interactively in noninteractive mode "
               "(question: %s).  Proceed with available information or stop "
               "and report the blocker.")
       question)
    (let ((variants
           (cond
            ((null answer-variant-list) nil)
            ((stringp answer-variant-list)
             (let ((trimmed (string-trim answer-variant-list)))
               (unless (string-empty-p trimmed)
                 (condition-case nil
                     (let ((parsed (json-parse-string trimmed)))
                       (if (sequencep parsed)
                           (seq--into-list parsed)
                         (list trimmed)))
                   (error (list trimmed))))))
            ((sequencep answer-variant-list)
             (seq--into-list answer-variant-list))
            (t nil))))
      (condition-case nil
          (if variants
              (completing-read (concat question " ") variants)
            (read-string (concat question " ")))
        (quit "User cancelled the question.")))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-ask-user-tool
   :name
   "ask_user"
   :args
   ((:name
     "question"
     :type
     string
     :description
     "Question to ask user for clarification.")
    (:name
     "answer_variant_list"
     :type array
     :optional t
     :description
     "Optional list of possible answer variants. Omit for free-form input."
     :items (:type string)))
   :description
   "Ask user a QUESTION to receive a clarification.
ANSWER-VARIANT-LIST is an optional list of possible answer variants."))

(defun ellama-tools-count-lines-tool (file-name)
  "Count lines in file FILE-NAME."
  (setq file-name (ellama-tools--resolve-read-file-name file-name))
  (or (ellama-tools--tool-check-file-access file-name 'read)
      (if (not (file-exists-p file-name))
          (format "File %s does not exist." file-name)
        (if (file-directory-p file-name)
            (format "%s is a directory, not a file." file-name)
          (with-temp-buffer
            (insert-file-contents file-name)
            (count-lines (point-min) (point-max)))))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-count-lines-tool
   :name
   "count_lines"
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Name of the file to count lines in."))
   :description
   "Count lines in file FILE_NAME."))

(defun ellama-tools--number-lines-from (text start-line)
  "Prefix each line in TEXT with its 1-based line number from START-LINE."
  (let ((idx start-line)
        numbered)
    (dolist (line (split-string text "\n"))
      (push (format "%d: %s" idx line) numbered)
      (setq idx (1+ idx)))
    (mapconcat #'identity (nreverse numbered) "\n")))

(defun ellama-tools-lines-range-tool
    (file-name from to &optional with-line-numbers)
  "Return content of file FILE-NAME lines in range FROM TO.
When WITH-LINE-NUMBERS is non-nil, prefix each line with its line number."
  (setq file-name (ellama-tools--resolve-read-file-name file-name))
  (let ((from (if (numberp from) (truncate from) from))
        (to (if (numberp to) (truncate to) to))
        (number-lines (ellama-tools--json-truthy-p with-line-numbers)))
    (or (ellama-tools--tool-check-file-access file-name 'read)
        (json-encode
         (cond
          ((not (file-exists-p file-name))
           (format "File %s does not exist." file-name))
          ((file-directory-p file-name)
           (format "%s is a directory, not a file." file-name))
          ((> from to)
           (format "Invalid line range for %s: from (%s) is greater than to (%s)."
                   file-name
                   from
                   to))
          ((< from 1)
           (format "Invalid line range for %s: from (%s) must be at least 1."
                   file-name
                   from))
          (t
           (with-temp-buffer
             (insert-file-contents file-name)
             (let ((line-count (count-lines (point-min) (point-max))))
               (cond
                ((zerop line-count)
                 (ellama-tools--mark-file-read file-name)
                 (format "File %s is empty (0 lines)." file-name))
                ((> from line-count)
                 (format
                  "Invalid line range for %s: from (%s) exceeds line count (%s)."
                  file-name
                  from
                  line-count))
                (t
                 (let* ((actual-to (min to line-count))
                        (start (progn
                                 (goto-char (point-min))
                                 (forward-line (1- from))
                                 (beginning-of-line)
                                 (point)))
                        (end (progn
                               (goto-char (point-min))
                               (forward-line (1- actual-to))
                               (end-of-line)
                               (point)))
                        (raw (buffer-substring-no-properties start end))
                        (body (if number-lines
                                  (ellama-tools--number-lines-from raw from)
                                raw))
                        (warning
                         (when (> to line-count)
                           (format
                            (concat
                             "Warning: file %s contains only %s lines; "
                             "requested range ends at line %s.\n\n")
                            file-name
                            line-count
                            to))))
                   (prog1
                       (concat
                        warning
                        (ellama-tools--sanitize-tool-text-output
                         body
                         (format "File %s" file-name)))
                     (ellama-tools--mark-file-read file-name)))))))))))))

(ellama-tools-define-tool
 '(:function
   ellama-tools-lines-range-tool
   :name
   "lines_range"
   :args
   ((:name
     "file_name"
     :type
     string
     :description
     "Name of the file to get lines from.")
    (:name
     "from"
     :type
     number
     :description
     "Starting line number.")
    (:name
     "to"
     :type
     number
     :description
     "Ending line number.")
    (:name
     "with_line_numbers"
     :type
     boolean
     :optional
     t
     :description
     "When true, prefix each returned line with its 1-based line number. Defaults to false."))
   :description
   "Return content of file FILE_NAME lines in range FROM TO."))

(defun ellama-tools--task-template-placeholder-names (template)
  "Return placeholder names used by TEMPLATE."
  (let ((start 0)
        names)
    (while (string-match "{\\([[:alnum:]_-]+\\)}" template start)
      (push (match-string 1 template) names)
      (setq start (match-end 0)))
    (sort (delete-dups names) #'string<)))

(defun ellama-tools--task-template-argument-name (key)
  "Return string name for template argument KEY."
  (cond
   ((stringp key)
    key)
   ((keywordp key)
    (substring (symbol-name key) 1))
   ((symbolp key)
    (symbol-name key))
   (t
    (format "%s" key))))

(defun ellama-tools--task-template-arguments-alist (arguments)
  "Return normalized alist from template ARGUMENTS."
  (cond
   ((null arguments)
    nil)
   ((hash-table-p arguments)
    (let (result)
      (maphash
       (lambda (key value)
         (push (cons (ellama-tools--task-template-argument-name key)
                     (format "%s" value))
               result))
       arguments)
      result))
   ((and (listp arguments)
         (cl-every
          (lambda (item)
            (and (consp item)
                 (not (keywordp (car item)))))
          arguments))
    (mapcar
     (lambda (item)
       (cons (ellama-tools--task-template-argument-name (car item))
             (format "%s" (cdr item))))
     arguments))
   ((and (listp arguments)
         (zerop (mod (length arguments) 2)))
    (let (result)
      (while arguments
        (push (cons (ellama-tools--task-template-argument-name
                     (pop arguments))
                    (format "%s" (pop arguments)))
              result))
      result))
   (t
    (error "Task template arguments must be an object"))))

(defun ellama-tools--task-template-bullet-list (items)
  "Return ITEMS formatted as a bullet list."
  (if items
      (mapconcat (lambda (item) (format "- %s" item)) items "\n")
    "- none"))

(defun ellama-tools--task-template-example (template template-base role names)
  "Return example task call for TEMPLATE, TEMPLATE-BASE, ROLE and NAMES."
  (format
   "{\n  \"template\": %S,%s\n  \"arguments\": {%s\n  },\n  \"role\": %S\n}"
   template
   (if template-base
       (format "\n  \"template_base\": %S," template-base)
     "")
   (if names
       (concat
        "\n"
        (mapconcat
         (lambda (name)
           (format "    %S: \"...\"" name))
         names
         ",\n"))
     "")
   (or role "general")))

(defun ellama-tools--task-template-validation-error
    (template template-base role required supplied missing unused)
  "Return task template validation message.
TEMPLATE, TEMPLATE-BASE and ROLE describe the failed call.  REQUIRED,
SUPPLIED, MISSING and UNUSED are lists of argument names."
  (concat
   "Task template validation failed. No subagent was started.\n\n"
   (format "Template: %s\n" template)
   (when template-base
     (format "Template base: %s\n" template-base))
   "\nRequired arguments:\n"
   (ellama-tools--task-template-bullet-list required)
   "\n\nSupplied arguments:\n"
   (ellama-tools--task-template-bullet-list supplied)
   "\n\nMissing arguments:\n"
   (ellama-tools--task-template-bullet-list missing)
   (when unused
     (concat
      "\n\nUnused arguments:\n"
      (ellama-tools--task-template-bullet-list unused)
      "\n\nThese were ignored. Use only the required argument names above."))
   "\n\nRetry the task_from_template call using this shape:\n"
   (ellama-tools--task-template-example
    template template-base role required)))

(defun ellama-tools--task-template-error (message)
  "Return task template error MESSAGE."
  (format "Task template error. No subagent was started.\n\n%s" message))

(defun ellama-tools--task-template-readable-file (file base)
  "Return FILE when it is a readable regular file under BASE."
  (cond
   ((when-let* ((denied (ellama-tools--tool-check-file-access base 'list)))
      (error "%s" (ellama-tools--task-template-error denied))))
   ((when-let* ((denied (ellama-tools--tool-check-file-access file 'read)))
      (error "%s" (ellama-tools--task-template-error denied))))
   ((not (file-directory-p base))
    (error "%s" (ellama-tools--task-template-error
                 (format "Template base is not a directory: %s"
                         base))))
   ((not (file-exists-p file))
    (error "%s" (ellama-tools--task-template-error
                 (format "Template does not exist: %s"
                         file))))
   (t
    (let* ((base-name (file-truename (file-name-as-directory base)))
           (file-name (file-truename file)))
      (cond
       ((not (file-in-directory-p file-name base-name))
        (error "%s" (ellama-tools--task-template-error
                     (format "Template path escapes base directory: %s"
                             file))))
       ((not (file-regular-p file-name))
        (error "%s" (ellama-tools--task-template-error
                     (format "Template is not a regular file: %s"
                             file))))
       ((not (file-readable-p file-name))
        (error "%s" (ellama-tools--task-template-error
                     (format "Template is not readable: %s"
                             file))))
       ((when-let* ((denied (ellama-tools--tool-check-file-access
                             file-name 'read)))
          (error "%s" (ellama-tools--task-template-error denied))))
       (t
        file-name))))))

(defun ellama-tools--resolve-task-template (template template-base)
  "Resolve TEMPLATE using TEMPLATE-BASE or configured template directories."
  (cond
   ((or (null template) (string= template ""))
    (error "%s" (ellama-tools--task-template-error
                 "Template name is empty")))
   ((file-name-absolute-p template)
    (if (not ellama-tools-task-template-allow-absolute-paths)
        (error "%s" (ellama-tools--task-template-error
                     "Absolute template paths are disabled.  Use a relative \
template with template_base"))
      (let ((dir (file-name-directory template)))
        (ellama-tools--task-template-readable-file template dir))))
   (template-base
    (ellama-tools--task-template-readable-file
     (expand-file-name template template-base)
     template-base))
   (t
    (let ((dirs ellama-tools-task-template-dirs)
          resolved)
      (while (and dirs (not resolved))
        (let* ((base (expand-file-name (car dirs)))
               (file (expand-file-name template base)))
          (when (file-exists-p file)
            (setq resolved
                  (ellama-tools--task-template-readable-file file base))))
        (setq dirs (cdr dirs)))
      (or resolved
          (error "%s" (ellama-tools--task-template-error
                       (format "Template was not found in configured \
template directories: %s"
                               template))))))))

(defun ellama-tools--render-task-template
    (template-text template template-base role arguments)
  "Render TEMPLATE-TEXT with ARGUMENTS.
TEMPLATE, TEMPLATE-BASE and ROLE are used for validation hints."
  (let* ((required (ellama-tools--task-template-placeholder-names
                    template-text))
         (alist (ellama-tools--task-template-arguments-alist arguments))
         (supplied (sort (delete-dups (mapcar #'car alist)) #'string<))
         (missing (cl-set-difference required supplied :test #'string=))
         (unused (cl-set-difference supplied required :test #'string=))
         (rendered template-text))
    (when missing
      (error "%s" (ellama-tools--task-template-validation-error
                   template template-base role required supplied
                   (sort missing #'string<) (sort unused #'string<))))
    (dolist (item alist)
      (setq rendered
            (replace-regexp-in-string
             (regexp-quote (format "{%s}" (car item)))
             (cdr item)
             rendered t t)))
    rendered))

(defun ellama-tools--task-description
    (description template template-base role arguments)
  "Return task DESCRIPTION or render TEMPLATE.
TEMPLATE-BASE, ROLE and ARGUMENTS are used for template rendering and hints."
  (if (and template (not (string= template "")))
      (let* ((file-name (ellama-tools--resolve-task-template
                         template template-base))
             (raw-text
              (with-temp-buffer
                (insert-file-contents file-name)
                (buffer-string)))
             (template-text
              (if (and ellama-tools-dlp-enabled
                       (not (ellama-tools--dlp-safe-read-file-p file-name)))
                  (let* ((scan (ellama-tools-dlp--scan-text
                                raw-text
                                (ellama-tools--dlp-make-scan-context
                                 'output "task_from_template" nil
                                 '(:tool-origin builtin
                                                :tool-identity "task_from_template"))))
                         (verdict (plist-get scan :verdict))
                         (findings (plist-get scan :findings))
                         (action (plist-get verdict :action)))
                    (pcase action
                      ('block
                       (error "%s"
                              (ellama-tools--task-template-error
                               (or (plist-get verdict :message)
                                   "DLP blocked task template content"))))
                      ('redact
                       (or (plist-get verdict :redacted-text)
                           (error "%s"
                                  (ellama-tools--task-template-error
                                   "DLP blocked task template content"))))
                      ((or 'warn 'warn-strong)
                       (pcase ellama-tools-dlp-output-warn-behavior
                         ('allow
                          (if (and (eq ellama-tools-dlp-mode 'enforce)
                                   (plist-get (plist-get scan :context) :truncated))
                              (or (ellama-tools-dlp--safe-truncated-redaction
                                   (or (plist-get scan :prepared-text) raw-text)
                                   (plist-get scan :context)
                                   nil)
                                  (error "%s"
                                         (ellama-tools--task-template-error
                                          (or (plist-get verdict :message)
                                              "DLP blocked task template content"))))
                            raw-text))
                         ('redact
                          (or (ellama-tools--dlp-try-redact-from-scan scan raw-text)
                              (error "%s"
                                     (ellama-tools--task-template-error
                                      (or (plist-get verdict :message)
                                          "DLP blocked task template content")))))
                         ('block
                          (error "%s"
                                 (ellama-tools--task-template-error
                                  (or (plist-get verdict :message)
                                      "DLP blocked task template content"))))
                         (_
                          (pcase (ellama-tools--dlp-output-warn-choice
                                  "task_from_template"
                                  (plist-get verdict :message)
                                  raw-text
                                  findings)
                            ('allow
                             (if (and (eq ellama-tools-dlp-mode 'enforce)
                                      (plist-get (plist-get scan :context) :truncated))
                                 (or (ellama-tools-dlp--safe-truncated-redaction
                                      (or (plist-get scan :prepared-text) raw-text)
                                      (plist-get scan :context)
                                      nil)
                                     (error "%s"
                                            (ellama-tools--task-template-error
                                             (or (plist-get verdict :message)
                                                 "DLP blocked task template content"))))
                               raw-text))
                            ('redact
                             (or (ellama-tools--dlp-try-redact-from-scan scan raw-text)
                                 (error "%s"
                                        (ellama-tools--task-template-error
                                         (or (plist-get verdict :message)
                                             "DLP blocked task template content")))))
                            (_
                             (error "%s"
                                    (ellama-tools--task-template-error
                                     (or (plist-get verdict :message)
                                         "DLP warning denied task template content"))))))))
                      (_ raw-text)))
                raw-text)))
        (ellama-tools--render-task-template
         template-text template template-base role arguments))
    (or description
        (error "%s" (ellama-tools--task-template-error
                     "Either description or template is required")))))

(defconst ellama-tools--agent-state-begin "BEGIN_ELLAMA_AGENT_STATE"
  "Marker starting a fallback plan-and-act state block.")

(defconst ellama-tools--agent-state-end "END_ELLAMA_AGENT_STATE"
  "Marker ending a fallback plan-and-act state block.")

(defun ellama-tools--agent-state (session)
  "Return plan-and-act state from SESSION."
  (when-let* (((ellama-session-p session))
              (extra (ellama-session-extra session)))
    (plist-get extra :agent-loop)))

(defun ellama-tools--agent-put-state (session state)
  "Store plan-and-act STATE in SESSION."
  (ellama-tools--set-session-extra
   session
   (ellama-tools--session-extra-with session :agent-loop state)))

(defun ellama-tools--agent-state-put (state key value)
  "Return STATE with KEY set to VALUE."
  (plist-put (copy-sequence state) key value))

(defun ellama-tools--agent-session-buffer (session &optional buffer)
  "Return live chat BUFFER for SESSION."
  (or (and (buffer-live-p buffer) buffer)
      (when-let* (((ellama-session-p session))
                  (extra (ellama-session-extra session))
                  (uid (plist-get extra :uid))
                  (session-buffer (ellama-get-session-buffer uid)))
        (and (buffer-live-p session-buffer) session-buffer))
      (when-let* (((ellama-session-p session))
                  (session-buffer
                   (ellama-get-session-buffer (ellama-session-id session))))
        (and (buffer-live-p session-buffer) session-buffer))))

(defun ellama-tools--agent-step-status (step)
  "Return STEP status."
  (or (plist-get step :status) 'pending))

(defun ellama-tools--agent-step-done-p (step)
  "Return non-nil when STEP is done."
  (eq (ellama-tools--agent-step-status step) 'done))

(defun ellama-tools--agent-next-step (state)
  "Return first pending step in STATE."
  (seq-find (lambda (step)
              (not (ellama-tools--agent-step-done-p step)))
            (plist-get state :plan)))

(defun ellama-tools--agent-plan-complete-p (state)
  "Return non-nil when STATE plan is fully done."
  (let ((plan (plist-get state :plan)))
    (and plan (seq-every-p #'ellama-tools--agent-step-done-p plan))))

(defun ellama-tools--agent-clean-step-title (line)
  "Return checklist step title parsed from LINE."
  (let ((title (string-trim line)))
    (setq title
          (replace-regexp-in-string
           "\\`[-+*][[:space:]]+\\(?:\\[[ Xx-]\\][[:space:]]+\\)?"
           "" title))
    (setq title
          (replace-regexp-in-string
           "\\`[0-9]+[.)][[:space:]]+\\(?:\\[[ Xx-]\\][[:space:]]+\\)?"
           "" title))
    (string-trim title)))

(defun ellama-tools--agent-status-from-line (line)
  "Return checklist status parsed from LINE."
  (cond
   ((string-match-p "\\[[Xx]\\]" line) 'done)
   ((string-match-p "\\[-\\]" line) 'in-progress)
   (t 'pending)))

(defun ellama-tools--agent-parse-plan (text)
  "Return checklist entries parsed from TEXT."
  (let ((id 0)
        steps)
    (dolist (line (split-string (or text "") "\n"))
      (let ((trimmed (string-trim line)))
        (when (string-match-p
               "\\`\\(?:[-+*][[:space:]]+\\|[0-9]+[.)][[:space:]]+\\)"
               trimmed)
          (let ((title (ellama-tools--agent-clean-step-title trimmed)))
            (unless (string-empty-p title)
              (push (list :id (cl-incf id)
                          :title title
                          :status (ellama-tools--agent-status-from-line
                                   trimmed))
                    steps))))))
    (nreverse steps)))

(defun ellama-tools--agent-state-block (text)
  "Return fallback state block from TEXT, or nil."
  (when (and (stringp text)
             (string-match
              (concat (regexp-quote ellama-tools--agent-state-begin)
                      "\\(?:.\\|\n\\)*?"
                      (regexp-quote ellama-tools--agent-state-end))
              text))
    (match-string 0 text)))

(defun ellama-tools--agent-parse-phase (text)
  "Return plan-and-act phase parsed from TEXT."
  (when (and (stringp text)
             (string-match
              "^phase:[[:space:]]*\\([[:alpha:]-]+\\)[[:space:]]*$"
              text))
    (intern (match-string 1 text))))

(defun ellama-tools--agent-parse-field (field text)
  "Return FIELD value parsed from TEXT."
  (when (and (stringp text)
             (string-match
              (format "^%s:[[:space:]]*\\(.+\\)[[:space:]]*$"
                      (regexp-quote field))
              text))
    (string-trim (match-string 1 text))))

(defun ellama-tools--agent-state-from-text (text)
  "Return plan-and-act state update parsed from TEXT."
  (when-let* ((block (ellama-tools--agent-state-block text)))
    (let ((plan (ellama-tools--agent-parse-plan block))
          (phase (ellama-tools--agent-parse-phase block))
          (result (ellama-tools--agent-parse-field "result" block))
          (blocked (ellama-tools--agent-parse-field "blocked" block)))
      (when (or plan phase result blocked)
        (list :phase phase
              :plan plan
              :result result
              :blocked blocked)))))

(defun ellama-tools--agent-merge-state-update (state update)
  "Return STATE merged with parsed UPDATE."
  (let ((state (copy-sequence state)))
    (when-let* ((phase (plist-get update :phase)))
      (setq state (plist-put state :phase phase)))
    (when-let* ((plan (plist-get update :plan)))
      (setq state (plist-put state :plan plan)))
    (when-let* ((result (plist-get update :result)))
      (setq state (plist-put state :result result)))
    (when-let* ((blocked (plist-get update :blocked)))
      (setq state (plist-put state :blocked blocked)
            state (plist-put state :phase 'blocked)))
    (when (eq (plist-get state :phase) 'done)
      (setq state (plist-put state :completed t)))
    state))

(defun ellama-tools--agent-checkbox (status)
  "Return Org checkbox string for STATUS."
  (pcase status
    ('done "[X]")
    ((or 'in-progress 'blocked) "[-]")
    (_ "[ ]")))

(defun ellama-tools--agent-render-plan (state)
  "Return Org text rendering plan in STATE."
  (mapconcat
   (lambda (step)
     (format "- %s %s"
             (ellama-tools--agent-checkbox
              (ellama-tools--agent-step-status step))
             (plist-get step :title)))
   (plist-get state :plan)
   "\n"))

(defun ellama-tools--agent-insert-note (buffer title body)
  "Insert visible plan-and-act note with TITLE and BODY into BUFFER."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((should-scroll
             (ellama--window-following-p buffer (point-max)))
            scroll-point)
        (save-excursion
          (goto-char (point-max))
          (unless (bobp)
            (unless (bolp)
              (insert "\n"))
            (unless (save-excursion
                      (forward-line -1)
                      (looking-at-p "[[:space:]]*$"))
              (insert "\n")))
          (insert (ellama-get-nick-prefix-for-mode)
                  " Ellama Agent " title ":\n"
                  (or body "")
                  "\n\n")
          (setq scroll-point (point)))
        (when should-scroll
          (ellama--scroll buffer scroll-point))))))

(defun ellama-tools--agent-insert-state (session buffer title)
  "Insert SESSION plan-and-act state into BUFFER with TITLE."
  (when-let* ((state (ellama-tools--agent-state session)))
    (let ((plan (ellama-tools--agent-render-plan state))
          (phase (plist-get state :phase))
          (status (plist-get state :status))
          (result (plist-get state :result))
          (blocked (plist-get state :blocked)))
      (ellama-tools--agent-insert-note
       (ellama-tools--agent-session-buffer session buffer)
       title
       (string-join
        (delq nil
              (list (format "Phase: %s" phase)
                    (when status (format "Status: %s" status))
                    (unless (string-empty-p plan) plan)
                    (when blocked (format "Blocked: %s" blocked))
                    (when result (format "Result: %s" result))))
        "\n")))))

(defun ellama-tools--agent-controller-tools ()
  "Return plan-and-act controller tools."
  (list
   (llm-make-tool
    :function #'ellama-tools-agent-submit-plan-tool
    :name "agent_submit_plan"
    :description "Submit the checklist plan before acting."
    :args '((:name "plan" :type string
                   :description "Org-style checklist or numbered plan.")))
   (llm-make-tool
    :function #'ellama-tools-agent-update-plan-tool
    :name "agent_update_plan"
    :description "Update checklist status after making progress."
    :args '((:name "plan" :type string
                   :description "Full updated Org-style checklist.")
            (:name "status" :type string
                   :description "Short status summary.")))
   (llm-make-tool
    :function #'ellama-tools-agent-report-result-tool
    :name "agent_report_result"
    :description "Report final result and terminate the plan-and-act loop."
    :args '((:name "result" :type string)))))

(defun ellama-tools--agent-tool-name-p (name)
  "Return non-nil when NAME is a plan-and-act controller tool."
  (member name '("agent_submit_plan"
                 "agent_update_plan"
                 "agent_report_result")))

(defun ellama-tools--agent-combine-tools (tools)
  "Return TOOLS plus plan-and-act controller tools."
  (let ((base (seq-remove
               (lambda (tool)
                 (ellama-tools--agent-tool-name-p (llm-tool-name tool)))
               tools)))
    (append (ellama-tools--agent-controller-tools) base)))

(defun ellama-tools--agent-restore-tools (session)
  "Restore SESSION tools saved before plan-and-act started."
  (let* ((state (ellama-tools--agent-state session))
         (had-tools (plist-get state :had-original-tools))
         (tools (plist-get state :original-tools)))
    (ellama-tools--set-session-extra
     session
     (ellama-tools--session-extra-with
      session :tools (and had-tools tools)))))

(defun ellama-tools--agent-append-user-header (buffer)
  "Append user heading to BUFFER after a finished plan-and-act loop."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((header
             (concat (ellama-get-nick-prefix-for-mode)
                     " " ellama-user-nick ":")))
        (unless (save-excursion
                  (goto-char (point-max))
                  (skip-chars-backward " \t\n")
                  (beginning-of-line)
                  (looking-at-p (regexp-quote header)))
          (save-excursion
            (goto-char (point-max))
            (unless (bobp)
              (unless (bolp)
                (insert "\n"))
              (unless (save-excursion
                        (forward-line -1)
                        (looking-at-p "[[:space:]]*$"))
                (insert "\n")))
            (insert header "\n")))))))

(defun ellama-tools--agent-finish (session buffer)
  "Restore SESSION tools and append a user heading in BUFFER."
  (ellama-tools--agent-restore-tools session)
  (ellama-tools--agent-append-user-header
   (ellama-tools--agent-session-buffer session buffer)))

(defun ellama-tools-agent-active-p (session)
  "Return non-nil when SESSION has a running plan-and-act loop."
  (when-let* ((state (ellama-tools--agent-state session)))
    (and (not (plist-get state :completed))
         (not (memq (plist-get state :phase) '(done blocked))))))

(defun ellama-tools--agent-active-session ()
  "Return active session for plan-and-act controller tools."
  (or (ellama-tools--active-session)
      ellama--current-session))

(defun ellama-tools-agent-submit-plan-tool (plan)
  "Submit plan-and-act PLAN."
  (let* ((session (ellama-tools--agent-active-session))
         (state (ellama-tools--agent-state session))
         (steps (ellama-tools--agent-parse-plan plan)))
    (unless (and (ellama-session-p session) state)
      (error "No active plan-and-act session"))
    (unless steps
      (error "Plan must contain at least one checklist or numbered item"))
    ;; Append "Check yourself" at the end without reversing user steps.
    (nconc steps
           (list (list :id (1+ (cl-loop for s in steps
                                        maximize (plist-get s :id)))
                       :title "Check yourself"
                       :status nil)))
    (setq state (ellama-tools--agent-state-put state :plan steps))
    (setq state (ellama-tools--agent-state-put state :phase 'acting))
    (ellama-tools--agent-put-state session state)
    (ellama-tools--agent-insert-state session nil "Plan")
    "Plan accepted. Continue with the first pending item."))

(defun ellama-tools-agent-update-plan-tool (plan &optional status)
  "Update current plan-and-act PLAN with optional STATUS."
  (let* ((session (ellama-tools--agent-active-session))
         (state (ellama-tools--agent-state session))
         (steps (ellama-tools--agent-parse-plan plan)))
    (unless (and (ellama-session-p session) state)
      (error "No active plan-and-act session"))
    (unless steps
      (error "Plan update must contain at least one checklist or numbered item"))
    (setq state (ellama-tools--agent-state-put state :plan steps))
    (setq state (ellama-tools--agent-state-put state :phase 'acting))
    (when status
      (setq state (ellama-tools--agent-state-put state :status status)))
    (ellama-tools--agent-put-state session state)
    (ellama-tools--agent-insert-state session nil "Status")
    "Plan updated."))

(defun ellama-tools-agent-report-result-tool (result)
  "Report final plan-and-act RESULT."
  (let* ((session (ellama-tools--agent-active-session))
         (state (ellama-tools--agent-state session)))
    (unless (and (ellama-session-p session) state)
      (error "No active plan-and-act session"))
    (setq state (ellama-tools--agent-state-put state :phase 'done))
    (setq state (ellama-tools--agent-state-put state :completed t))
    (setq state (ellama-tools--agent-state-put state :result result))
    (ellama-tools--agent-put-state session state)
    (ellama-tools--agent-insert-state session nil "Done")
    (ellama-tools--agent-finish session nil)
    "Result received. Plan-and-act loop completed."))

(defun ellama-tools--agent-system-message (system)
  "Return plan-and-act system message appended to SYSTEM."
  (format
   "%s\n\nPLAN AND ACT INSTRUCTIONS:\n\
You are running inside Ellama's plan-and-act controller. The controller gives \
you three extra tools for this session:

- `agent_submit_plan`: call this once after you have a concrete checklist. Do \
not start making changes before submitting a plan unless you need read-only \
inspection to craft it.
- `agent_update_plan`: call this after meaningful progress, especially when a \
checklist item moves to in-progress or done.
- `agent_report_result`: call this exactly once when the task is complete.

Do not ask the user unless you are truly blocked. Execute the checklist step by \
step and keep it current. If the provider or model cannot use tools, emit \
exactly one BEGIN_ELLAMA_AGENT_STATE block with phase, plan, and optional \
result/blocked fields instead."
   (or system "")))

(defun ellama-tools--agent-prompt (state)
  "Return controller prompt for plan-and-act STATE."
  (let ((plan (ellama-tools--agent-render-plan state))
        (next (ellama-tools--agent-next-step state)))
    (string-join
     (delq nil
           (list
            (if (plist-get state :plan)
                ellama-tools-agent-continue-prompt
              ellama-tools-agent-planning-prompt)
            (unless (string-empty-p plan)
              (concat "Current plan state:\n" plan))
            (when next
              (format "Next pending item: %s" (plist-get next :title)))))
     "\n\n")))

(defun ellama-tools--insert-agent-prompt (buffer prompt)
  "Insert controller PROMPT into BUFFER and return insertion point."
  (with-current-buffer buffer
    (let* ((should-scroll
            (ellama--window-following-p buffer (point-max)))
           (insert-point
            (save-excursion
              (goto-char (point-max))
              (unless (bobp)
                (unless (bolp)
                  (insert "\n"))
                (unless (save-excursion
                          (forward-line -1)
                          (looking-at-p "[[:space:]]*$"))
                  (insert "\n")))
              (insert (ellama-get-nick-prefix-for-mode)
                      " Agent controller:\n"
                      (ellama--fill-long-lines prompt)
                      "\n\n"
                      (ellama-get-nick-prefix-for-mode)
                      " " ellama-assistant-nick ":\n")
              (point))))
      (when should-scroll
        (ellama--scroll buffer insert-point))
      insert-point)))

(defun ellama-tools--agent-apply-text-update (session text)
  "Apply fallback state update parsed from TEXT to SESSION."
  (when-let* ((state (ellama-tools--agent-state session))
              (update (ellama-tools--agent-state-from-text text)))
    (let ((merged (ellama-tools--agent-merge-state-update state update)))
      (ellama-tools--agent-put-state session merged)
      merged)))

(defun ellama-tools--agent-loop-handler (text &optional session buffer system error-cb)
  "Continue plan-and-act SESSION loop after TEXT in BUFFER with SYSTEM message.
ERROR-CB is called on non-tool LLM errors to track consecutive failures."
  (let* ((session (or session ellama--current-session))
         (parsed (and (ellama-session-p session)
                      (ellama-tools--agent-apply-text-update session text)))
         (state (and (ellama-session-p session)
                     (ellama-tools--agent-state session)))
         (buffer (ellama-tools--agent-session-buffer session buffer))
         (done (plist-get state :completed))
         (phase (plist-get state :phase))
         (steps (or (plist-get state :step-count) 0))
         (max (or (plist-get state :max-steps)
                  ellama-tools-agent-default-max-steps))
         (tools (and (ellama-session-p session)
                     (plist-get (ellama-session-extra session) :tools)))
         (system (or system (plist-get state :system))))
    (when parsed
      (ellama-tools--agent-insert-state
       session buffer (if (plist-get parsed :plan) "Plan" "Status")))
    (when (and (stringp text)
               (plist-get state :consecutive-error-count))
      (setq state
            (ellama-tools--agent-state-put
             state :consecutive-error-count 0))
      (ellama-tools--agent-put-state session state))
    (cond
     ((not (ellama-session-p session))
      (message "Plan-and-act session is not available."))
     (done
      (message "Plan-and-act loop finished.")
      (ellama-tools--agent-finish session buffer))
     ((eq phase 'done)
      (setq state (ellama-tools--agent-state-put state :completed t))
      (ellama-tools--agent-put-state session state)
      (ellama-tools--agent-insert-state session buffer "Done")
      (ellama-tools--agent-finish session buffer))
     ((eq phase 'blocked)
      (ellama-tools--agent-insert-state session buffer "Blocked")
      (ellama-tools--agent-finish session buffer))
     ((>= steps max)
      (setq state (ellama-tools--agent-state-put state :phase 'blocked))
      (setq state (ellama-tools--agent-state-put
                   state :blocked (format "Max steps (%d) reached." max)))
      (ellama-tools--agent-put-state session state)
      (ellama-tools--agent-insert-state session buffer "Blocked")
      (ellama-tools--agent-finish session buffer))
     ((ellama-tools--agent-plan-complete-p state)
      (setq state (ellama-tools--agent-state-put state :phase 'done))
      (setq state (ellama-tools--agent-state-put state :completed t))
      (ellama-tools--agent-put-state session state)
      (ellama-tools--agent-insert-state session buffer "Done")
      (ellama-tools--agent-finish session buffer))
     (t
      (setq state (ellama-tools--agent-state-put state :step-count (1+ steps)))
      (ellama-tools--agent-put-state session state)
      (let* ((prompt (ellama-tools--agent-prompt state))
             (point (when (buffer-live-p buffer)
                      (ellama-tools--insert-agent-prompt buffer prompt))))
        (apply
         #'ellama-stream
         prompt
         (append
          (list :buffer buffer
                :session session
                :tools tools
                :system system
                :on-error error-cb
                :on-done
                (ellama-tools--make-agent-loop-handler
                 session buffer system))
          (when point
            (list :point point)))))))))

(defun ellama-tools--make-agent-loop-handler (session &optional buffer system)
  "Return plan-and-act loop handler for SESSION, BUFFER and SYSTEM."
  (let ((session session))
    (lambda (text)
      (ellama-tools--agent-loop-handler
       text session buffer system
       (ellama-tools--make-agent-error-callback session)))))

(declare-function ellama--session-compact "ellama" (session &rest args))
(declare-function ellama--session-extra-get "ellama" (session key))

(defun ellama-tools--agent-error-message (err)
  "Return human-readable message for agent loop ERR."
  (cond
   ((stringp err) err)
   ((and (consp err) (symbolp (car err)))
    (error-message-string err))
   (t (format "%s" err))))

(defun ellama-tools--continue-agent-after-error (session)
  "Continue plan-and-act SESSION after an LLM error."
  (ellama-tools--agent-loop-handler
   nil session nil nil
   (ellama-tools--make-agent-error-callback session)))

(defun ellama-tools--compact-and-continue-agent (session)
  "Compact plan-and-act SESSION and continue the loop."
  (let (continued)
    (cl-labels
        ((continue ()
           (unless continued
             (setq continued t)
             (if (ellama--session-extra-get
                  session :auto-compact-last-error)
                 (let* ((error (ellama--session-extra-get
                                session :auto-compact-last-error))
                        (state (ellama-tools--agent-state session))
                        (buffer (ellama-tools--agent-session-buffer
                                 session nil)))
                   (message "Agent loop stopped after compaction error: %s"
                            error)
                   (when state
                     (setq state
                           (ellama-tools--agent-state-put
                            state :phase 'blocked))
                     (setq state
                           (ellama-tools--agent-state-put
                            state :blocked
                            (format "Context compaction failed: %s" error)))
                     (ellama-tools--agent-put-state session state)
                     (ellama-tools--agent-insert-state
                      session buffer "Blocked"))
                   (ellama-tools--agent-finish session buffer))
               (ellama-tools--continue-agent-after-error session)))))
      (unless (ellama--session-compact
               session :automatic t :on-done #'continue)
        (when (ellama--session-extra-get
               session :auto-compact-last-error)
          (continue))))))

(defun ellama-tools--make-agent-error-callback (session)
  "Return error callback for plan-and-act loop of SESSION.
Increments consecutive-error-count; if it reaches 2, compacts the session
and restarts the loop."
  (let ((session session))
    (lambda (err)
      (let* ((extra (ellama-session-extra session))
             (state (plist-get extra :agent-loop))
             (message (ellama-tools--agent-error-message err)))
        (unless (and state (plist-get state :completed))
          (let* ((count (or (plist-get state :consecutive-error-count) 0))
                 (new-count (1+ count)))
            (message "Agent loop error: %s (consecutive: %d)"
                     message new-count)
            (if (>= new-count 2)
                (progn
                  (message "Compacting session after repeated errors...")
                  (setq state
                        (ellama-tools--agent-state-put
                         state :consecutive-error-count new-count))
                  (ellama-tools--agent-put-state session state)
                  (ellama-tools--compact-and-continue-agent session))
              (setq state
                    (ellama-tools--agent-state-put
                     state :consecutive-error-count new-count))
              (ellama-tools--agent-put-state session state)
              (ellama-tools--continue-agent-after-error session))))))))

(defun ellama-tools-start-plan-and-act
    (session buffer prompt &optional system tools max-steps)
  "Initialize plan-and-act state for SESSION in BUFFER.
PROMPT is the original user task.  SYSTEM is the base system message.
TOOLS is the tool list to extend with controller tools.  MAX-STEPS limits
automatic continuations."
  (unless (ellama-session-p session)
    (error "No session for plan-and-act loop"))
  (let* ((extra (ellama-session-extra session))
         (had-tools (and (plistp extra) (plist-member extra :tools)))
         (original-tools (and (plistp extra) (plist-get extra :tools)))
         (combined-tools
          (ellama-tools--agent-combine-tools
           (or tools original-tools ellama-tools-enabled)))
         (agent-system (ellama-tools--agent-system-message system))
         (state (list :phase 'planning
                      :plan nil
                      :task prompt
                      :step-count 0
                      :consecutive-error-count 0
                      :max-steps (or max-steps
                                     ellama-tools-agent-default-max-steps)
                      :completed nil
                      :system agent-system
                      :had-original-tools had-tools
                      :original-tools original-tools)))
    (ellama-tools--set-session-extra
     session
     (ellama-tools--session-extra-with
      session
      :agent-loop state
      :tools combined-tools))
    (ellama-tools--agent-insert-note
     buffer "Status" "Planning started.")
    (list :system agent-system
          :tools combined-tools
          :on-error (ellama-tools--make-agent-error-callback session)
          :on-done (ellama-tools--make-agent-loop-handler
                    session buffer agent-system))))

(defun ellama-tools-resume-plan-and-act
    (session buffer &optional system tools)
  "Return stream args needed to resume SESSION plan-and-act loop in BUFFER.
SYSTEM and TOOLS can override the stored runtime values."
  (unless (ellama-tools-agent-active-p session)
    (error "No active plan-and-act loop"))
  (let* ((state (ellama-tools--agent-state session))
         (agent-system (or system
                           (plist-get state :system)
                           (ellama-tools--agent-system-message nil)))
         (combined-tools
          (ellama-tools--agent-combine-tools
           (or tools
               (plist-get (ellama-session-extra session) :tools)
               ellama-tools-enabled))))
    (setq state (ellama-tools--agent-state-put state :system agent-system))
    (ellama-tools--agent-put-state session state)
    (ellama-tools--set-session-extra
     session
     (ellama-tools--session-extra-with session :tools combined-tools))
    (list :system agent-system
          :tools combined-tools
          :on-error (ellama-tools--make-agent-error-callback session)
          :on-done (ellama-tools--make-agent-loop-handler
                    session buffer agent-system))))

(defun ellama-tools--insert-subagent-prompt (buffer description)
  "Insert sub-agent DESCRIPTION into BUFFER as a main-agent turn.
Return insertion point for sub-agent response."
  (with-current-buffer buffer
    (let* ((should-scroll
            (ellama--window-following-p buffer (point-max)))
           (insert-point
            (save-excursion
              (goto-char (point-max))
              (let ((prefix (ellama-get-nick-prefix-for-mode)))
                (unless (bobp)
                  (unless (bolp)
                    (insert "\n"))
                  (unless (save-excursion
                            (forward-line -1)
                            (looking-at-p "[[:space:]]*$"))
                    (insert "\n")))
                (insert prefix " Main agent:\n"
                        (ellama--fill-long-lines description) "\n\n"
                        prefix " " ellama-assistant-nick ":\n")
                (point)))))
      (when should-scroll
        (ellama--scroll buffer insert-point))
      insert-point)))

(defun ellama-tools--subagent-session-id (session)
  "Return stable identifier for sub-agent SESSION.
Prefer the runtime session uid, falling back to the display session id."
  (when (ellama-session-p session)
    (let* ((extra (ellama-session-extra session))
           (uid (or (and (fboundp 'ellama--session-uid)
                         (ellama--session-uid session))
                    (and (plistp extra) (plist-get extra :uid))))
           (id (ellama-session-id session)))
      (cond
       ((and (stringp uid) (not (string-empty-p uid))) uid)
       ((and (stringp id) (not (string-empty-p id))) id)
       (t nil)))))

(defun ellama-tools--format-subagent-result (session result)
  "Format sub-agent RESULT with SESSION uid metadata for follow-up requests."
  (let* ((session-id (ellama-tools--subagent-session-id session))
         (text (cond
                ((stringp result) result)
                ((null result) "")
                (t (format "%s" result)))))
    (if session-id
        (format "Subagent session_id: %s\n\n%s" session-id text)
      text)))

(defun ellama-tools--strip-subagent-result-metadata (result)
  "Return sub-agent RESULT without leading `Subagent session_id:' metadata."
  (if (and (stringp result)
           (string-match "\\`Subagent session_id: [^\n]+\n\n" result))
      (substring result (match-end 0))
    result))

(defvar ellama-tools--subagents (make-hash-table :test 'equal)
  "Hash table mapping subagent registry IDs to state plists.")

(defvar ellama-tools--next-subagent-id 0
  "Monotonic counter for subagent registry IDs.")

(defun ellama-tools--find-subagent-entry (session)
  "Find registry entry plist for subagent SESSION, or nil."
  (let ((sid (ellama-tools--subagent-session-id session))
        found)
    (maphash
     (lambda (_id entry)
       (when (and (not found)
                  (or (eq (plist-get entry :session) session)
                      (and sid (equal (plist-get entry :session-id) sid))))
         (setq found entry)))
     ellama-tools--subagents)
    found))

(defun ellama-tools--register-subagent (session buffer role parent-id description)
  "Register or update subagent SESSION with BUFFER, ROLE, PARENT-ID, DESCRIPTION."
  (let ((existing (ellama-tools--find-subagent-entry session))
        (sid (ellama-tools--subagent-session-id session)))
    (if existing
        (progn
          (plist-put existing :session session)
          (plist-put existing :session-id (or sid (plist-get existing :session-id)))
          (plist-put existing :buffer buffer)
          (when role (plist-put existing :role role))
          (when description (plist-put existing :description description))
          existing)
      (setq ellama-tools--next-subagent-id (1+ ellama-tools--next-subagent-id))
      (let* ((id (format "s%d" ellama-tools--next-subagent-id))
             (entry (list :id id
                          :session session
                          :session-id sid
                          :buffer buffer
                          :role (or role "general")
                          :parent-session parent-id
                          :description (or description "")
                          :started-at (float-time)
                          :last-result nil)))
        (puthash id entry ellama-tools--subagents)
        entry))))

(defun ellama-tools--subagent-entry-status (entry)
  "Return status string for subagent registry ENTRY."
  (let* ((session (plist-get entry :session))
         (extra (and (ellama-session-p session)
                     (ellama-session-extra session)))
         (buf (or (and (ellama-session-p session)
                       (ellama-tools--subagent-buffer session (plist-get entry :buffer)))
                  (plist-get entry :buffer))))
    (cond
     ((not (ellama-session-p session)) "unknown")
     ((plist-get extra :cancelled) "cancelled")
     ((plist-get extra :pending-follow-up) "queued")
     ((plist-get extra :task-completed) "done")
     ((buffer-live-p buf) "running")
     (t "stopped"))))

(defun ellama-tools--subagent-entry-steps (entry)
  "Return formatted `STEP/MAX' string for subagent registry ENTRY."
  (let* ((session (plist-get entry :session))
         (extra (and (ellama-session-p session)
                     (ellama-session-extra session)))
         (steps (or (plist-get extra :step-count) 0))
         (max (or (plist-get extra :max-steps)
                  ellama-tools-subagent-default-max-steps)))
    (format "%d/%d" steps max)))

(defvar-local ellama-tools--subagent-output-entry nil
  "Subagent registry entry plist displayed in a subagent output buffer.")

(defun ellama-tools--parent-session-id-for-current-buffer ()
  "Return parent session ID for the current subagent or inspector buffer."
  (or (when-let* ((entry (or ellama-tools--subagent-output-entry
                             (and (derived-mode-p 'ellama-tools-subagents-mode)
                                  (tabulated-list-get-id)))))
        (plist-get entry :parent-session))
      (when-let* ((sess (and (boundp 'ellama--current-session)
                             (ellama-session-p ellama--current-session)
                             ellama--current-session))
                  (extra (ellama-session-extra sess)))
        (plist-get extra :parent-session))
      (when-let* ((sess (and (boundp 'ellama--current-session)
                             (ellama-session-p ellama--current-session)
                             ellama--current-session))
                  (entry (ellama-tools--find-subagent-entry sess)))
        (plist-get entry :parent-session))))

(defun ellama-tools--resolve-parent-session-buffer (parent-id)
  "Return live Emacs buffer for PARENT-ID session, or nil."
  (when (and (stringp parent-id) (not (string-empty-p parent-id)))
    (or (when-let* ((buf (ellama-get-session-buffer parent-id)))
          (and (buffer-live-p buf) buf))
        (when-let* ((sess (or (and (fboundp 'ellama--active-session-by-uid)
                                   (ellama--active-session-by-uid parent-id))
                              (and (fboundp 'ellama--active-session-by-id)
                                   (ellama--active-session-by-id parent-id))))
                    (uid (ellama-tools--subagent-session-id sess))
                    (buf (ellama-get-session-buffer uid)))
          (and (buffer-live-p buf) buf)))))

;;;###autoload
(defun ellama-tools-switch-to-parent-session ()
  "Switch from a subagent or subagent-output buffer to its parent session."
  (interactive)
  (let ((parent-id (ellama-tools--parent-session-id-for-current-buffer)))
    (unless parent-id
      (user-error "Current buffer has no parent Ellama session"))
    (let ((parent-buf (ellama-tools--resolve-parent-session-buffer parent-id)))
      (unless (buffer-live-p parent-buf)
        (user-error "Parent Ellama session buffer (%s) is no longer live"
                    parent-id))
      (pop-to-buffer parent-buf))))

(defun ellama-tools--render-subagent-output-buffer (entry out-buf)
  "Render read-only output of subagent ENTRY into OUT-BUF."
  (let* ((id (or (plist-get entry :id) "s?"))
         (session (plist-get entry :session))
         (sid (or (and (ellama-session-p session)
                       (ellama-tools--subagent-session-id session))
                  (plist-get entry :session-id)
                  "(unknown)"))
         (status (ellama-tools--subagent-entry-status entry))
         (role (or (plist-get entry :role) "general"))
         (steps (ellama-tools--subagent-entry-steps entry))
         (parent (plist-get entry :parent-session))
         (buf (or (and (ellama-session-p session)
                       (ellama-tools--subagent-buffer session (plist-get entry :buffer)))
                  (plist-get entry :buffer)))
         (desc (replace-regexp-in-string
                "[\n\r\t]+" " " (or (plist-get entry :description) "")))
         (last-result (plist-get entry :last-result))
         (body
          (cond
           ((buffer-live-p buf)
            (with-current-buffer buf
              (buffer-substring-no-properties (point-min) (point-max))))
           ((and (stringp last-result) (not (string-empty-p last-result)))
            (concat "(subagent buffer is no longer live; showing last reported result)\n\n"
                    last-result))
           (t "(subagent buffer is no longer available)"))))
    (with-current-buffer out-buf
      (unless (derived-mode-p 'ellama-tools-output-mode)
        (ellama-tools-output-mode))
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "ID:         %s\n" id))
        (insert (format "Session ID: %s\n" sid))
        (insert (format "Status:     %s\n" status))
        (insert (format "Role:       %s\n" role))
        (insert (format "Steps:      %s\n" steps))
        (when parent
          (insert (format "Parent:     %s\n" parent)))
        (insert (format "Buffer:     %s\n"
                        (if (buffer-live-p buf) (buffer-name buf) "(killed)")))
        (insert (format "Task:       %s\n" (string-truncate-left desc 120)))
        (insert (make-string 72 ?-) "\n")
        (insert (if (string-empty-p body) "(no output yet)\n" body))
        (unless (bolp) (insert "\n"))
        (goto-char (point-max)))
      (setq-local ellama-tools--subagent-output-entry entry)
      (setq-local ellama-tools--output-list-command #'ellama-tools-list-subagents)
      (setq-local revert-buffer-function
                  (lambda (_ignore-auto _noconfirm)
                    (ellama-tools--render-subagent-output-buffer
                     entry (current-buffer))))
      (font-lock-ensure))))

(defun ellama-tools--subagents-view-output ()
  "Open the subagent session buffer at point in the current window.
Falls back to a read-only output buffer when the session buffer is no
longer live."
  (interactive)
  (let ((entry (tabulated-list-get-id)))
    (unless entry
      (user-error "No subagent on this line"))
    (let* ((session (plist-get entry :session))
           (buf (or (and (ellama-session-p session)
                         (ellama-tools--subagent-buffer
                          session (plist-get entry :buffer)))
                    (plist-get entry :buffer))))
      (if (buffer-live-p buf)
          (progn
            (switch-to-buffer buf)
            (when (bobp)
              (goto-char (point-max))))
        (let* ((id (or (plist-get entry :id) "s?"))
               (out-buf (get-buffer-create
                         (format "*Ellama Subagent Output: %s*" id))))
          (ellama-tools--render-subagent-output-buffer entry out-buf)
          (switch-to-buffer out-buf))))))

(defun ellama-tools--sync-active-subagents ()
  "Register live subagent sessions not yet in `ellama-tools--subagents'."
  (when (and (boundp 'ellama--active-session-states)
             (hash-table-p ellama--active-session-states))
    (maphash
     (lambda (_uid session)
       (when (ellama-session-p session)
         (let ((extra (ellama-session-extra session)))
           (when (and (plistp extra)
                      (plist-get extra :subagent)
                      (not (ellama-tools--find-subagent-entry session)))
             (ellama-tools--register-subagent
              session
              (ellama-tools--subagent-buffer session)
              (plist-get extra :role)
              (plist-get extra :parent-session)
              (or (ellama-session-id session) ""))))))
     ellama--active-session-states))
  (when (boundp 'ellama--current-session)
    (dolist (buf (buffer-list))
      (when (buffer-live-p buf)
        (let ((session (buffer-local-value 'ellama--current-session buf)))
          (when (ellama-session-p session)
            (let ((extra (ellama-session-extra session)))
              (when (and (plistp extra)
                         (plist-get extra :subagent)
                         (not (ellama-tools--find-subagent-entry session)))
                (ellama-tools--register-subagent
                 session
                 buf
                 (plist-get extra :role)
                 (plist-get extra :parent-session)
                 (or (ellama-session-id session) ""))))))))))

(defvar-local ellama-tools--subagents-filter-parent-ids nil
  "List of parent session IDs used when filtering `*Ellama Subagents*'.")

(defvar-local ellama-tools--subagents-filter-active nil
  "When non-nil, `*Ellama Subagents*' only shows the filtered session.")

(defun ellama-tools--parent-session-ids-for-id (parent-id)
  "Return list of identifiers (raw, uid, display id) for PARENT-ID."
  (when (and (stringp parent-id) (not (string-empty-p parent-id)))
    (let* ((sess (or (and (fboundp 'ellama--active-session-by-uid)
                          (ellama--active-session-by-uid parent-id))
                     (and (fboundp 'ellama--active-session-by-id)
                          (ellama--active-session-by-id parent-id))))
           (uid (and (ellama-session-p sess)
                     (ellama-tools--subagent-session-id sess)))
           (id (and (ellama-session-p sess)
                    (ellama-session-id sess))))
      (delete-dups
       (cl-remove-if-not
        (lambda (v) (and (stringp v) (not (string-empty-p v))))
        (list parent-id uid id))))))

(defun ellama-tools--parent-session-label (parent-id)
  "Return human-readable label for PARENT-ID session."
  (if (and (stringp parent-id) (not (string-empty-p parent-id)))
      (let* ((sess (or (and (fboundp 'ellama--active-session-by-uid)
                            (ellama--active-session-by-uid parent-id))
                       (and (fboundp 'ellama--active-session-by-id)
                            (ellama--active-session-by-id parent-id))))
             (raw (or (and (ellama-session-p sess)
                           (ellama-session-id sess))
                      parent-id)))
        (ellama-tools--format-single-line-preview raw 22))
    "-"))

(defun ellama-tools--subagents-capture-filter-ids ()
  "Capture parent session IDs from the calling buffer for optional filtering."
  (cond
   ((derived-mode-p 'ellama-tools-subagents-mode)
    ellama-tools--subagents-filter-parent-ids)
   (ellama-tools--subagent-output-entry
    (ellama-tools--parent-session-ids-for-id
     (plist-get ellama-tools--subagent-output-entry :parent-session)))
   ((and (boundp 'ellama--current-session)
         (ellama-session-p ellama--current-session))
    (let ((extra (ellama-session-extra ellama--current-session)))
      (if (and (plistp extra) (plist-get extra :subagent))
          (ellama-tools--parent-session-ids-for-id
           (plist-get extra :parent-session))
        (ellama-tools--current-parent-session-ids))))
   (t
    (ellama-tools--current-parent-session-ids))))

(defun ellama-tools--subagent-matches-parent-ids-p (entry parent-ids)
  "Return non-nil when subagent ENTRY belongs to one of PARENT-IDS."
  (when-let* ((parent (plist-get entry :parent-session)))
    (let ((entry-ids (ellama-tools--parent-session-ids-for-id parent)))
      (cl-some (lambda (id) (member id parent-ids)) entry-ids))))

(defun ellama-tools--subagents-show-all ()
  "Clear any session filter in `*Ellama Subagents*' and show all subagents."
  (interactive)
  (unless (derived-mode-p 'ellama-tools-subagents-mode)
    (user-error "Not in an Ellama subagents buffer"))
  (setq ellama-tools--subagents-filter-active nil
        mode-name "Ellama-Subagents")
  (tabulated-list-revert)
  (force-mode-line-update)
  (message "Ellama: showing all subagents."))

(defun ellama-tools--subagents-toggle-filter ()
  "Toggle filtering `*Ellama Subagents*' by current parent session."
  (interactive)
  (unless (derived-mode-p 'ellama-tools-subagents-mode)
    (user-error "Not in an Ellama subagents buffer"))
  (if ellama-tools--subagents-filter-active
      (progn
        (setq ellama-tools--subagents-filter-active nil
              mode-name "Ellama-Subagents")
        (tabulated-list-revert)
        (force-mode-line-update)
        (message "Ellama: showing all subagents."))
    (let ((ids (or ellama-tools--subagents-filter-parent-ids
                   (when-let* ((entry (tabulated-list-get-id)))
                     (ellama-tools--parent-session-ids-for-id
                      (plist-get entry :parent-session))))))
      (unless ids
        (user-error "No Ellama session to filter by"))
      (setq ellama-tools--subagents-filter-parent-ids ids
            ellama-tools--subagents-filter-active t
            mode-name "Ellama-Subagents[session]")
      (tabulated-list-revert)
      (force-mode-line-update)
      (message "Ellama: filtering subagents by session (%s)."
               (ellama-tools--parent-session-label (car ids))))))

(defun ellama-tools--subagents-tabulated-entries ()
  "Return `tabulated-list-entries' for `*Ellama Subagents*'."
  (ellama-tools--sync-active-subagents)
  (let ((filter-ids (and ellama-tools--subagents-filter-active
                         ellama-tools--subagents-filter-parent-ids))
        rows)
    (maphash
     (lambda (_id entry)
       (when (or (not filter-ids)
                 (ellama-tools--subagent-matches-parent-ids-p entry filter-ids))
         (let* ((id (or (plist-get entry :id) ""))
                (status (ellama-tools--subagent-entry-status entry))
                (role (or (plist-get entry :role) "general"))
                (steps (ellama-tools--subagent-entry-steps entry))
                (parent-id (plist-get entry :parent-session))
                (parent-label (ellama-tools--parent-session-label parent-id))
                (parent-live (and parent-id
                                  (ellama-tools--resolve-parent-session-buffer
                                   parent-id)))
                (short-desc (ellama-tools--format-single-line-preview
                             (plist-get entry :description) 120)))
           (push (cons id
                       (list entry
                             (vector
                              (propertize id 'face 'font-lock-constant-face)
                              (propertize status
                                          'face (ellama-tools--status-face status))
                              (propertize role 'face 'font-lock-keyword-face)
                              (propertize steps 'face 'font-lock-type-face)
                              (propertize parent-label
                                          'face (if parent-live
                                                    'font-lock-variable-name-face
                                                  'shadow))
                              short-desc)))
                 rows))))
     ellama-tools--subagents)
    (mapcar #'cdr
            (sort rows (lambda (a b) (string< (car a) (car b)))))))

(defun ellama-tools--subagents-cancel-at-point ()
  "Cancel the running or queued subagent at point.
Cancels any active LLM request in the subagent buffer, stops shell
processes owned by the subagent, and invokes the parent callback so the
parent session does not remain blocked."
  (interactive)
  (let ((entry (tabulated-list-get-id)))
    (unless entry
      (user-error "No subagent on this line"))
    (let* ((id (or (plist-get entry :id) "s?"))
           (status (ellama-tools--subagent-entry-status entry))
           (session (plist-get entry :session)))
      (unless (and (ellama-session-p session)
                   (member status '("running" "queued")))
        (user-error "Subagent %s is not running" id))
      (let* ((extra (ellama-session-extra session))
             (was-completed (plist-get extra :task-completed))
             (callback (and (not was-completed)
                            (plist-get extra :result-callback)))
             (pending (plist-get extra :pending-follow-up))
             (pending-cb (and (plistp pending) (plist-get pending :callback)))
             (buf (ellama-tools--subagent-buffer
                   session (plist-get entry :buffer)))
             (session-key (ellama-tools--process-session-key session))
             (next-extra (copy-sequence (or extra (list)))))
        (setq next-extra (plist-put next-extra :task-completed t))
        (setq next-extra (plist-put next-extra :cancelled t))
        (setq next-extra (plist-put next-extra :pending-follow-up nil))
        (ellama-tools--set-session-extra session next-extra)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (fboundp 'ellama--cancel-current-request)
              (ellama--cancel-current-request))))
        (when (and (stringp session-key) (not (equal session-key "global")))
          (ellama-tools--cleanup-session-processes session-key))
        (when (functionp callback)
          (funcall callback "Subagent cancelled by user."))
        (when (functionp pending-cb)
          (funcall pending-cb "Subagent cancelled by user."))
        (tabulated-list-revert)
        (message "Ellama: cancelled subagent %s." id)))))

(defvar ellama-tools-subagents-mode-map
  (let ((map (make-sparse-keymap)))
    (set-keymap-parent map tabulated-list-mode-map)
    (define-key map (kbd "n") #'next-line)
    (define-key map (kbd "p") #'previous-line)
    (define-key map (kbd "f") #'ellama-tools--subagents-toggle-filter)
    (define-key map (kbd "a") #'ellama-tools--subagents-show-all)
    (define-key map (kbd "k") #'ellama-tools--subagents-cancel-at-point)
    (define-key map (kbd "RET") #'ellama-tools--subagents-view-output)
    (define-key map (kbd "<return>") #'ellama-tools--subagents-view-output)
    (define-key map (kbd "^") #'ellama-tools-switch-to-parent-session)
    map)
  "Keymap for `ellama-tools-subagents-mode'.")

(define-derived-mode ellama-tools-subagents-mode tabulated-list-mode
  "Ellama-Subagents"
  "Major mode for inspecting active and completed Ellama subagents.
Use `n' and `p' to move between rows, RET to open the live session
buffer in the same window (or a read-only summary if closed), `k' to
cancel a running subagent, `^' to jump to the parent session, `f' to
toggle filtering by the current session, `a' to show all subagents, `S'
to sort by column, `g' to refresh, or `q' to quit."
  (setq tabulated-list-format
        [("ID" 6 t)
         ("STATUS" 10 t)
         ("ROLE" 12 t)
         ("STEPS" 8 t)
         ("PARENT" 22 t)
         ("TASK" 0 t)])
  (setq tabulated-list-padding 1)
  (setq tabulated-list-entries #'ellama-tools--subagents-tabulated-entries)
  (tabulated-list-init-header)
  (hl-line-mode 1))

;;;###autoload
(defun ellama-tools-list-subagents ()
  "Display active and completed Ellama subagents in a buffer.
Press RET on a subagent line to switch to its session buffer in the same
window, falling back to a read-only output buffer when no longer live.
Press `f' to toggle filtering by the current session."
  (interactive)
  (let ((caller-parent-ids (ellama-tools--subagents-capture-filter-ids))
        (buf (get-buffer-create "*Ellama Subagents*")))
    (with-current-buffer buf
      (when (or (not (derived-mode-p 'ellama-tools-subagents-mode))
                (< (length tabulated-list-format) 6))
        (ellama-tools-subagents-mode))
      (when caller-parent-ids
        (setq ellama-tools--subagents-filter-parent-ids caller-parent-ids))
      (setq mode-name (if (and ellama-tools--subagents-filter-active
                               ellama-tools--subagents-filter-parent-ids)
                          "Ellama-Subagents[session]"
                        "Ellama-Subagents"))
      (tabulated-list-revert))
    (ellama-tools--display-list-buffer
     buf ellama-tools-subagent-list-display-function)))

(defun ellama-tools--make-subagent-result-callback (callback session)
  "Return callback wrapping CALLBACK with SESSION id metadata."
  (lambda (result)
    (when-let* ((entry (ellama-tools--find-subagent-entry session)))
      (plist-put entry :last-result
                 (if (stringp result) result (format "%s" (or result "")))))
    (funcall callback
             (ellama-tools--format-subagent-result session result))))

(defun ellama-tools--make-report-result-tool (callback session)
  "Make report_result tool dynamically for SESSION.
CALLBACK will be used to report result asynchronously."
  (list
   :function
   (lambda (result)
     (let* ((extra (ellama-session-extra session))
            (done (plist-get extra :task-completed)))
       (unless done
         (ellama-tools--set-session-extra
          session
          (plist-put (copy-sequence extra) :task-completed t))
         (funcall callback result)))
     "Result received. Task completed.")
   :name "report_result"
   :description "Report final result and terminate the current task."
   :args '((:name "result" :type string))))

(defun ellama-tools--subagent-loop-state ()
  "Return a fresh sub-agent tool loop state plist."
  (list :tool-history nil
        :loop-detected nil
        :loop-reason ""
        :loop-recovery-attempted nil
        :loop-recovery-count 0
        :loop-recovery-reason ""))

(defun ellama-tools--subagent-complete (session result)
  "Complete sub-agent SESSION with RESULT when it is still active."
  (when-let* (((ellama-session-p session))
              (extra (ellama-session-extra session))
              ((not (plist-get extra :task-completed))))
    (ellama-tools--set-session-extra
     session
     (plist-put (copy-sequence extra) :task-completed t))
    (when-let* ((callback (plist-get extra :result-callback))
                ((functionp callback)))
      (funcall callback result))))

(defun ellama-tools--subagent-loop-recovery-message
    (name args result repeat-count)
  "Return recovery guidance for repeated tool NAME with ARGS.
RESULT is the latest tool result.  REPEAT-COUNT is the repeated call count."
  (concat
   (format
    "LOOP RECOVERY: `%s` was called %d times with identical arguments.\n"
    name repeat-count)
   (format "Do not call `%s` again with these exact arguments: %S\n"
           name args)
   (format "Latest tool result:\n%s\n\n" result)
   (if (equal name "edit_file")
       "Next action: read the exact current file text with `read_file` \
or `lines_range`, copy the exact oldcontent from that output, then call \
`edit_file` with different oldcontent.  If you cannot identify an exact \
replacement, call `report_result` with the blocker."
     "Next action: choose a different tool call or different arguments \
based on the latest result.  If no different useful action exists, call \
`report_result` with the blocker.")))

(defun ellama-tools--subagent-trace-tool-call
    (session name args result)
  "Record sub-agent tool call NAME with ARGS and RESULT for SESSION.
Return recovery guidance or loop termination text when it should replace
RESULT for the agent."
  (when (and ellama-tools-subagent-loop-detection-enabled
             (ellama-session-p session))
    (let* ((extra (ellama-session-extra session))
           (loop-state (or (plist-get extra :tool-loop-state)
                           (ellama-tools--subagent-loop-state)))
           (tool-history (or (plist-get loop-state :tool-history) (list)))
           (threshold
            (max 2 ellama-tools-subagent-loop-detection-repeated-threshold))
           replacement)
      (unless (plist-get extra :task-completed)
        (let* ((repeated
                (seq-take-while
                 (lambda (history-entry)
                   (and (equal (plist-get history-entry :name) name)
                        (equal (plist-get history-entry :args) args)))
                 tool-history))
               (repeat-count (1+ (length repeated))))
          (when (>= repeat-count threshold)
            (let* ((recovery-count
                    (or (plist-get loop-state :loop-recovery-count) 0))
                   (loop-reason
                    (format
                     "Loop detected: tool %s called %d times with identical args"
                     name repeat-count)))
              (if (= repeat-count threshold)
                  (progn
                    (setq replacement
                          (ellama-tools--subagent-loop-recovery-message
                           name args result repeat-count))
                    (setq loop-state
                          (plist-put loop-state
                                     :loop-recovery-attempted t))
                    (setq loop-state
                          (plist-put loop-state
                                     :loop-recovery-count
                                     (1+ recovery-count)))
                    (setq loop-state
                          (plist-put loop-state
                                     :loop-recovery-reason loop-reason)))
                (setq loop-state
                      (plist-put loop-state :loop-detected t))
                (setq loop-state
                      (plist-put loop-state :loop-reason loop-reason))
                (setq replacement loop-reason)
                (ellama-tools--subagent-complete session loop-reason)))))
        (push (list :name name :args args) tool-history)
        (let ((max-traces ellama-tools-subagent-loop-detection-max-traces))
          (when (> (length tool-history) max-traces)
            (setf (nthcdr max-traces tool-history) nil)))
        (setq loop-state (plist-put loop-state :tool-history tool-history))
        (ellama-tools--set-session-extra
         session
         (ellama-tools--session-extra-with
          session :tool-loop-state loop-state)))
      replacement)))

(defun ellama-tools--environment-error-p (message)
  "Return non-nil when error MESSAGE describes a host or sandbox blocker."
  (and (stringp message)
       (let ((case-fold-search t))
         (string-match-p
          (concat "\\(?:srt\\b\\|sandbox\\|\\.srt-settings\\.json\\|"
                  "cannot find executable\\|searching for program\\)")
          message))))

(defun ellama-tools--subagent-tool-error-result (name err)
  "Return a tool result for sub-agent tool NAME error ERR."
  (let ((message (error-message-string err)))
    (if (ellama-tools--environment-error-p message)
        (format
         "Tool `%s` failed due to an environment/sandbox blocker: %s\n\n\
Next action: do not retry with alternate commands or workarounds.  Call \
`report_result` immediately with this environment blocker."
         name
         message)
      (format
       "Tool `%s` failed: %s\n\nNext action: choose a different tool call or \
different arguments.  If no different useful action exists, call \
`report_result` with the blocker."
       name
       message))))

(defun ellama-tools--wrap-subagent-tool (tool session)
  "Return TOOL wrapped with sub-agent loop detection for SESSION."
  (let* ((wrapped-tool (copy-sequence tool))
         (name (llm-tool-name tool))
         (function (llm-tool-function tool))
         (async (llm-tool-async tool)))
    (setf
     (llm-tool-function wrapped-tool)
     (lambda (&rest args)
       (if (and async args (functionp (car args)))
           (let ((callback (car args))
                 (call-args (cdr args)))
             (condition-case err
                 (apply
                  function
                  (lambda (result)
                    (funcall
                     callback
                     (or (ellama-tools--subagent-trace-tool-call
                          session name call-args result)
                         result)))
                  call-args)
               (error
                (let ((result
                       (ellama-tools--subagent-tool-error-result name err)))
                  (funcall
                   callback
                   (or (ellama-tools--subagent-trace-tool-call
                        session name call-args result)
                       result))
                  nil))))
         (let ((result
                (condition-case err
                    (apply function args)
                  (error
                   (ellama-tools--subagent-tool-error-result name err)))))
           (or (ellama-tools--subagent-trace-tool-call
                session name args result)
               result)))))
    wrapped-tool))

(defun ellama-tools--wrap-subagent-tools (tools session)
  "Return TOOLS wrapped with sub-agent loop detection for SESSION."
  (mapcar (lambda (tool)
            (ellama-tools--wrap-subagent-tool tool session))
          tools))

(defun ellama-tools--subagent-system-message (system-msg)
  "Return subagent system message from SYSTEM-MSG."
  (format
   "%s\n\nINSTRUCTIONS:\n\
Work step-by-step. Use tools when needed.\n\
When the current task or follow-up task is COMPLETE you MUST call \
`report_result` once with the final result."
   (or system-msg "")))

(defun ellama-tools--subagent-buffer (session &optional buffer)
  "Return live subagent BUFFER for SESSION."
  (or (when-let* (((ellama-session-p session))
                  (extra (ellama-session-extra session))
                  (uid (plist-get extra :uid))
                  (session-buffer (ellama-get-session-buffer uid)))
        (and (buffer-live-p session-buffer) session-buffer))
      (when-let* (((ellama-session-p session))
                  (session-buffer
                   (ellama-get-session-buffer (ellama-session-id session))))
        (and (buffer-live-p session-buffer) session-buffer))
      (and (buffer-live-p buffer) buffer)))

(defun ellama--subagent-loop-handler (text &optional session buffer system error-cb)
  "Continue subagent SESSION loop after TEXT in BUFFER with SYSTEM message.
ERROR-CB is called on non-tool LLM errors to track consecutive failures."
  (let* ((session (or session ellama--current-session))
         (extra (and (ellama-session-p session)
                     (ellama-session-extra session)))
         (done (plist-get extra :task-completed))
         (steps (or (plist-get extra :step-count) 0))
         (max (or (plist-get extra :max-steps)
                  ellama-tools-subagent-default-max-steps))
         (callback (plist-get extra :result-callback))
         (tools (plist-get extra :tools))
         (system (or system (plist-get extra :system)))
         (buffer (ellama-tools--subagent-buffer session buffer)))
    (when (and (stringp text)
               (plist-get extra :consecutive-error-count))
      (setq extra (plist-put extra :consecutive-error-count 0))
      (ellama-tools--set-session-extra session extra))
    (cond
     ((not (ellama-session-p session))
      (message "Subagent session is not available."))
     (done
      (message "Subagent finished.")
      (ellama-tools--drain-pending-follow-up session))
     ((>= steps max)
      (ellama-tools--set-session-extra
       session
       (plist-put extra :task-completed t))
      (funcall callback (format "Max steps (%d) reached." max)))
     (t
      (ellama-tools--set-session-extra
       session
       (plist-put extra :step-count (1+ steps)))
      (let ((point (when (buffer-live-p buffer)
                     (ellama-tools--insert-subagent-prompt
                      buffer ellama-tools-subagent-continue-prompt))))
        (apply
         #'ellama-stream
         ellama-tools-subagent-continue-prompt
         (append
          (list :buffer buffer
                :session session
                :tools tools
                :system system
                :on-error error-cb
                :on-done
                (ellama-tools--make-subagent-loop-handler
                 session buffer system))
          (when point
            (list :point point)))))))))

(defun ellama-tools--make-subagent-loop-handler
    (session &optional buffer system)
  "Return subagent loop handler for SESSION, BUFFER and SYSTEM."
  (let ((session session))
    (lambda (text)
      (ellama--subagent-loop-handler
       text session buffer system
       (ellama-tools--make-subagent-error-callback session)))))

(defun ellama-tools--continue-subagent-after-error (session)
  "Continue subagent SESSION after an LLM error."
  (ellama--subagent-loop-handler
   nil session nil nil
   (ellama-tools--make-subagent-error-callback session)))

(defun ellama-tools--compact-and-continue-subagent (session)
  "Compact subagent SESSION and continue the loop."
  (let (continued)
    (cl-labels
        ((continue ()
           (unless continued
             (setq continued t)
             (if (ellama--session-extra-get
                  session :auto-compact-last-error)
                 (let ((err-msg
                        (format "Subagent stopped after compaction error: %s"
                                (ellama--session-extra-get
                                 session :auto-compact-last-error))))
                   (message "%s" err-msg)
                   (ellama-tools--subagent-complete session err-msg))
               (ellama-tools--continue-subagent-after-error session)))))
      (unless (ellama--session-compact
               session :automatic t :on-done #'continue)
        (when (ellama--session-extra-get
               session :auto-compact-last-error)
          (continue))))))

(defun ellama-tools--make-subagent-error-callback (session)
  "Return error callback for subagent loop of SESSION.
Increments consecutive-error-count; if it reaches 2, compacts the session
and restarts the loop."
  (let ((session session))
    (lambda (err)
      (let* ((extra (ellama-session-extra session))
             (done (plist-get extra :task-completed))
             (count (or (plist-get extra :consecutive-error-count) 0))
             (new-count (1+ count))
             (message (ellama-tools--agent-error-message err)))
        (if done
            (progn
              (message "Subagent closing turn error after completion: %s"
                       message)
              (ellama-tools--drain-pending-follow-up session))
          (message "Subagent error: %s (consecutive: %d)"
                   message new-count)
          (if (>= new-count 2)
              (progn
                (message "Compacting subagent session after repeated errors...")
                (ellama-tools--set-session-extra
                 session (plist-put (copy-sequence extra)
                                    :consecutive-error-count new-count))
                (ellama-tools--compact-and-continue-subagent session))
            (ellama-tools--set-session-extra
             session (plist-put (copy-sequence extra)
                                :consecutive-error-count new-count))
            (ellama-tools--continue-subagent-after-error session)))))))

(defun ellama-tools--task-role (role)
  "Return ROLE when it names a configured sub-agent role.
Signal an actionable error for an unknown role."
  (if (assoc role ellama-tools-subagent-roles)
      role
    (error
     (concat
      "Task validation failed. No subagent was started.\n\n"
      "Unknown role: %s\n"
      "Available roles: %s\n\n"
      "Retry with one of the available role values.")
     role
     (mapconcat #'car ellama-tools-subagent-roles ", "))))

(defun ellama-tools--task-free-form-description (description role)
  "Return validated free-form task DESCRIPTION.
ROLE is included in the retry example."
  (if (and (stringp description)
           (not (string-empty-p description)))
      description
    (error
     (concat
      "Task validation failed. No subagent was started.\n\n"
      "The description must be a non-empty string.\n\n"
      "Retry the task call using this shape:\n"
      "{\n  \"description\": \"...\",\n  \"role\": %S\n}")
     role)))

(defun ellama-tools--current-parent-session-ids ()
  "Return list of active parent session identifiers (uid and display id)."
  (let* ((session (ellama-tools--active-session))
         (extra (and (ellama-session-p session)
                     (ellama-session-extra session)))
         (uid (or (and (ellama-session-p session)
                       (fboundp 'ellama--session-uid)
                       (ellama--session-uid session))
                  (and (plistp extra) (plist-get extra :uid))
                  (and (boundp 'ellama--current-session-uid)
                       ellama--current-session-uid)))
         (id (or (and (ellama-session-p session)
                      (ellama-session-id session))
                 ellama--current-session-id)))
    (delete-dups
     (cl-remove-if-not
      (lambda (value)
        (and (stringp value) (not (string-empty-p value))))
      (list uid id)))))

(defun ellama-tools--current-parent-session-id ()
  "Return current parent session identifier when available."
  (car (ellama-tools--current-parent-session-ids)))

(defun ellama-tools--start-task (callback description role-key)
  "Start a sub-agent for DESCRIPTION and call CALLBACK with its result.
ROLE-KEY must name a configured entry in `ellama-tools-subagent-roles'."
  (let* ((parent-id (ellama-tools--current-parent-session-id))

         (provider (ellama-tools--provider-for-role role-key))
         (role-cfg   (cdr (assoc role-key ellama-tools-subagent-roles)))
         (system-msg (plist-get role-cfg :system))
         (subagent-system
          (ellama-tools--subagent-system-message system-msg))

         (steps-limit ellama-tools-subagent-default-max-steps)

         ;; ---- create ephemeral worker session ----
         (worker (ellama-new-session provider description t))
         (worker-buffer (ellama-tools--subagent-buffer worker))
         (worker-point (ellama-tools--insert-subagent-prompt
                        worker-buffer description))

         ;; ---- resolve tools for role ----
         (role-tools (ellama-tools--for-role role-key))
         (subagent-tools
          (ellama-tools--wrap-subagent-tools role-tools worker))

         ;; ---- result callback with session_id metadata ----
         (result-callback
          (ellama-tools--make-subagent-result-callback callback worker))

         ;; ---- dynamic report_result tool ----
         (report-tool
          (apply #'llm-make-tool
                 (ellama-tools--make-report-result-tool
                  result-callback worker)))

         ;; IMPORTANT: report tool must be first (termination tool priority)
         (all-tools (cons report-tool subagent-tools)))

    ;; ============================================================
    ;; Initialize session state (single source of truth)
    ;; ============================================================

    (ellama-tools--set-session-extra
     worker
     (ellama-tools--session-extra-with
      worker
      :subagent t
      :parent-session parent-id
      :role role-key
      :tools all-tools
      :subagent-tools subagent-tools
      :result-callback result-callback
      :task-completed nil
      :step-count 0
      :consecutive-error-count 0
      :max-steps steps-limit
      :tool-loop-state (ellama-tools--subagent-loop-state)
      :system subagent-system))

    (ellama-tools--register-subagent
     worker worker-buffer role-key parent-id description)

    ;; ============================================================
    ;; Start the agent loop
    ;; ============================================================

    (ellama-stream
     description
     :buffer worker-buffer
     :point worker-point
     :session worker
     :on-error (ellama-tools--make-subagent-error-callback worker)
     :on-done (ellama-tools--make-subagent-loop-handler
               worker worker-buffer subagent-system)
     :tools all-tools
     :system subagent-system)

    ;; ============================================================
    ;; Immediate response to parent LLM (async contract)
    ;; ============================================================

    (message "Subtask started (session %s, role %s). Waiting for result via callback."
             (ellama-session-id worker)
             role-key)
    nil))

(defun ellama-tools--follow-up-task-session-id (session-id)
  "Return validated non-empty SESSION-ID for `follow_up_task'."
  (if (and (stringp session-id)
           (not (string-empty-p (string-trim session-id))))
      (string-trim session-id)
    (error
     (concat
      "Follow-up task validation failed. No subagent was continued.\n\n"
      "The session_id must be a non-empty string returned by a previous "
      "subagent result.\n\n"
      "Retry the follow_up_task call using this shape:\n"
      "{\n  \"session_id\": \"...\",\n  \"description\": \"...\"\n}"))))

(defun ellama-tools--follow-up-task-description (description session-id)
  "Return validated non-empty follow-up DESCRIPTION for SESSION-ID."
  (if (and (stringp description)
           (not (string-empty-p (string-trim description))))
      description
    (error
     (concat
      "Follow-up task validation failed. No subagent was continued.\n\n"
      "The description must be a non-empty string.\n\n"
      "Retry the follow_up_task call using this shape:\n"
      "{\n  \"session_id\": %S,\n  \"description\": \"...\"\n}")
     session-id)))

(defun ellama-tools--follow-up-prompt (description)
  "Format follow-up DESCRIPTION so the subagent completes and reports it."
  (format
   "Follow-up task from the main agent:\n\n%s\n\n\
Complete this follow-up task using the existing session context and tools, \
then call `report_result` with the new result."
   description))

(defun ellama-tools--resolve-subagent-session (session-id)
  "Resolve active sub-agent session and live buffer for SESSION-ID.
Signal an actionable error when the session cannot accept a follow-up."
  (let* ((worker (or (and (fboundp 'ellama--active-session-by-uid)
                          (ellama--active-session-by-uid session-id))
                     (and (fboundp 'ellama--active-session-by-id)
                          (ellama--active-session-by-id session-id))))
         (extra (and (ellama-session-p worker)
                     (ellama-session-extra worker)))
         (worker-buffer (and (ellama-session-p worker)
                             (ellama-tools--subagent-buffer worker)))
         (parent-ids (ellama-tools--current-parent-session-ids))
         (worker-parent (and (plistp extra)
                             (plist-get extra :parent-session))))
    (cond
     ((not (ellama-session-p worker))
      (error
       (concat
        "Follow-up task failed: subagent session %S was not found.\n"
        "Next action: verify `session_id` from the prior subagent output, "
        "or start a fresh subagent with `task`.")
       session-id))
     ((not (and (plistp extra)
                (or (plist-get extra :subagent)
                    (plist-get extra :role))))
      (error
       (concat
        "Follow-up task refused: session %S is not a subagent session.\n"
        "Next action: pass a `session_id` returned by `task`, "
        "`task_from_template`, or `follow_up_task`.")
       session-id))
     ((and worker-parent
           (not (and parent-ids (member worker-parent parent-ids))))
      (error
       (concat
        "Follow-up task refused: subagent session %S belongs to a different "
        "parent session.\n"
        "Next action: only follow up subagents started by this session, "
        "or start a new subagent with `task`.")
       session-id))
     ((not (buffer-live-p worker-buffer))
      (error
       (concat
        "Follow-up task failed: subagent session %S buffer is no longer active.\n"
        "Next action: start a fresh subagent with `task`.")
       session-id))
     ((not (plist-get extra :task-completed))
      (error
       (concat
        "Follow-up task refused: subagent session %S is still running its "
        "previous task.\n"
        "Next action: wait for the subagent to report its result before "
        "sending a follow-up.")
       session-id))
     ((plist-get extra :pending-follow-up)
      (error
       (concat
        "Follow-up task refused: subagent session %S already has a pending "
        "follow-up.\n"
        "Next action: wait for the pending follow-up to report its result "
        "before sending another follow-up.")
       session-id))
     (t
      (cons worker worker-buffer)))))

(defun ellama-tools--start-follow-up (worker callback description)
  "Start a new agent loop on completed sub-agent WORKER for DESCRIPTION.
CALLBACK is called once with the formatted new result."
  (let* ((session-id (ellama-tools--subagent-session-id worker))
         (worker-buffer (ellama-tools--subagent-buffer worker)))
    (unless (buffer-live-p worker-buffer)
      (error
       (concat
        "Follow-up task failed: subagent session %S buffer is no longer active.\n"
        "Next action: start a fresh subagent with `task`.")
       session-id))
    (let* ((previous-extra
            (plist-put (copy-sequence (ellama-session-extra worker))
                       :pending-follow-up nil))
           (subagent-system (or (plist-get previous-extra :system)
                                (ellama-tools--subagent-system-message nil)))
           (subagent-tools
            (or (plist-get previous-extra :subagent-tools)
                (cl-remove-if
                 (lambda (tool)
                   (and (llm-tool-p tool)
                        (equal (llm-tool-name tool) "report_result")))
                 (plist-get previous-extra :tools))))
           (result-callback
            (ellama-tools--make-subagent-result-callback callback worker))
           (report-tool
            (apply #'llm-make-tool
                   (ellama-tools--make-report-result-tool
                    result-callback worker)))
           (all-tools (cons report-tool subagent-tools))
           (steps-limit (or (plist-get previous-extra :max-steps)
                            ellama-tools-subagent-default-max-steps))
           (prompt (ellama-tools--follow-up-prompt description))
           (worker-point (ellama-tools--insert-subagent-prompt
                          worker-buffer prompt)))
      (ellama-tools--set-session-extra
       worker
       (ellama-tools--session-extra-with
        worker
        :subagent t
        :tools all-tools
        :subagent-tools subagent-tools
        :result-callback result-callback
        :task-completed nil
        :pending-follow-up nil
        :step-count 0
        :consecutive-error-count 0
        :max-steps steps-limit
        :tool-loop-state (ellama-tools--subagent-loop-state)
        :system subagent-system))
      (ellama-tools--register-subagent
       worker worker-buffer (plist-get previous-extra :role)
       (plist-get previous-extra :parent-session) description)
      (condition-case err
          (ellama-stream
           prompt
           :buffer worker-buffer
           :point worker-point
           :session worker
           :on-error (ellama-tools--make-subagent-error-callback worker)
           :on-done (ellama-tools--make-subagent-loop-handler
                     worker worker-buffer subagent-system)
           :tools all-tools
           :system subagent-system)
        (error
         (ellama-tools--set-session-extra worker previous-extra)
         (signal (car err) (cdr err))))
      (message "Subtask follow-up started (session %s). Waiting for result via callback."
               session-id)
      nil)))

(defun ellama-tools--drain-pending-follow-up (session)
  "Start any queued follow-up task waiting on completed SESSION."
  (when-let* (((ellama-session-p session))
              (extra (ellama-session-extra session))
              (pending (plist-get extra :pending-follow-up)))
    (ellama-tools--set-session-extra
     session
     (plist-put (copy-sequence extra) :pending-follow-up nil))
    (let ((callback (plist-get pending :callback))
          (description (plist-get pending :description)))
      (condition-case err
          (ellama-tools--start-follow-up session callback description)
        (error
         (when (functionp callback)
           (funcall callback (error-message-string err))))))))

(defun ellama-tools--follow-up-task (callback session-id description)
  "Continue an existing sub-agent SESSION-ID with follow-up DESCRIPTION.
CALLBACK is called once with the formatted new result."
  (let* ((resolved (ellama-tools--resolve-subagent-session session-id))
         (worker (car resolved))
         (worker-buffer (cdr resolved)))
    (if (and (fboundp 'ellama--session-request-active-p)
             (ellama--session-request-active-p worker worker-buffer))
        (progn
          (ellama-tools--set-session-extra
           worker
           (ellama-tools--session-extra-with
            worker
            :pending-follow-up (list :callback callback
                                     :description description)))
          (message "Subtask follow-up queued (session %s). Waiting for closing turn."
                   (ellama-tools--subagent-session-id worker))
          nil)
      (ellama-tools--start-follow-up worker callback description))))

(defun ellama-tools-follow-up-task-tool (callback session-id description)
  "Send follow-up DESCRIPTION to existing sub-agent SESSION-ID asynchronously.
CALLBACK is called once with the result string."
  (condition-case err
      (let* ((valid-id (ellama-tools--follow-up-task-session-id session-id))
             (valid-desc (ellama-tools--follow-up-task-description
                          description valid-id)))
        (ellama-tools--follow-up-task callback valid-id valid-desc))
    (error
     (funcall callback (error-message-string err))
     nil)))

(defun ellama-tools-task-tool
    (callback description role &optional template template-base arguments)
  "Delegate free-form DESCRIPTION to a ROLE sub-agent asynchronously.
CALLBACK is called once with the result string.

TEMPLATE, TEMPLATE-BASE and ARGUMENTS preserve compatibility for direct Lisp
callers.  Models only see the strict DESCRIPTION and ROLE tool schema."
  (if template
      (ellama-tools-task-from-template-tool
       callback template template-base arguments role)
    (condition-case err
        (let ((role-key (ellama-tools--task-role role)))
          (ellama-tools--start-task
           callback
           (ellama-tools--task-free-form-description description role-key)
           role-key))
      (error
       (funcall callback (error-message-string err))
       nil))))

(defun ellama-tools-task-from-template-tool
    (callback template template-base arguments role)
  "Delegate a rendered TEMPLATE to a ROLE sub-agent asynchronously.
TEMPLATE-BASE resolves the relative TEMPLATE.  ARGUMENTS is an object whose
keys must match the template placeholders.  CALLBACK is called once with the
result string."
  (condition-case err
      (let* ((role-key (ellama-tools--task-role role))
             (description
              (ellama-tools--task-description
               nil template template-base role-key arguments)))
        (ellama-tools--start-task callback description role-key))
    (error
     (funcall callback (error-message-string err))
     nil)))

(ellama-tools-define-tool
 `(:function ellama-tools-task-tool
             :name "task"
             :async t
             :description "Delegate a free-form task to a sub-agent.
Pass a self-contained description and one of the listed roles.  The result
includes the sub-agent's `session_id`, which can be passed to `follow_up_task`
for follow-up questions or extra work in the same context.  Use
task_from_template instead when a skill specifies a prompt template."
             :args ((:name "description" :type string
                           :description "Self-contained task prompt for the sub-agent.")
                    (:name "role" :type string
                           :description "Configured sub-agent role."
                           :enum ,(seq--into-vector
                                   (mapcar #'car ellama-tools-subagent-roles))))))

(ellama-tools-define-tool
 `(:function ellama-tools-task-from-template-tool
             :name "task_from_template"
             :async t
             :description "Delegate a task rendered from a prompt template.
Use this only when instructions specify a template and its arguments.  Keys in
arguments must exactly match the template placeholders.  The result includes
the sub-agent's `session_id` for `follow_up_task`.  If validation fails, retry
using the returned call shape."
             :args ((:name "template" :type string
                           :description "Template name or relative path.")
                    (:name "template_base" :type string
                           :description "Base directory for resolving a relative template path.")
                    (:name "arguments" :type object
                           :description "Template values keyed by placeholder name.")
                    (:name "role" :type string
                           :description "Configured sub-agent role."
                           :enum ,(seq--into-vector
                                   (mapcar #'car ellama-tools-subagent-roles))))))

(ellama-tools-define-tool
 '(:function ellama-tools-follow-up-task-tool
             :name "follow_up_task"
             :async t
             :description "Send a follow-up question, clarification, or additional task to an existing sub-agent session.
Pass the `session_id` returned by a prior `task`, `task_from_template`, or
`follow_up_task` result.  The sub-agent keeps its prior conversation context
and starts a new agentic loop that finishes by calling `report_result`."
             :args ((:name "session_id" :type string
                           :description "Sub-agent session ID from a previous task result.")
                    (:name "description" :type string
                           :description "Follow-up question, clarification, or next task for the sub-agent."))))

(provide 'ellama-tools)
;;; ellama-tools.el ends here
