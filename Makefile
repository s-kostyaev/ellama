# Makefile for ellama project

.PHONY: build test test-detailed test-dlp-invariants test-integration test-srt-integration docker-build-srt-parity test-srt-integration-linux check-compile-warnings checkdocs manual format-elisp install-git-hooks refill-news refill-readme check-elisp check-readme check-news check-custom-variables check-commands check-transient-dup-keys check-copyright check-ast gate-dlp eval-dlp-benchmark

SRT_PARITY_DOCKER_IMAGE ?= ellama-srt-parity:latest
SRT_PARITY_DOCKERFILE ?= docker/srt-parity-linux.Dockerfile
SRT_PARITY_DOCKER_RUN_FLAGS ?= --rm --privileged

# Set V=1 to echo full Make recipes; set ERT_QUIET=nil (or run `make test-detailed`)
# to print every passing ERT test line.
V ?= 0
Q := $(if $(filter 1,$(V)),,@)
ERT_QUIET ?= t
AST_GREP_FILES ?= .
AST_GREP_MIN_SEVERITY ?= off

# Emacs uses TMPDIR while loading Org.  When a sandboxed caller inherits a
# stale temporary directory, fall back to the system temp root for all recipes.
override TMPDIR := $(or $(wildcard $(TMPDIR)),/tmp)
export TMPDIR

# This order is based on the packages dependency graph.
ELLAMA_COMPILE_ORDER = \
	ellama-tools-dlp.el \
	ellama-tools-structured-decision.el \
	ellama-tools.el \
	ellama-skills.el \
	ellama.el \
	ellama-eval.el \
	ellama-context.el \
	ellama-transient.el \
	ellama-blueprint.el \
	ellama-community-prompts.el \
	ellama-manual.el

ELLAMA_TEST_LOAD = \
	-L . \
	-l ellama.el \
	-l tests/test-ellama.el \
	-l tests/test-ellama-eval.el \
	-l tests/test-ellama-context.el \
	-l tests/test-ellama-tools.el \
	-l tests/test-ellama-tools-dlp.el \
	-l tests/test-ellama-tools-dlp-invariants.el \
	-l tests/test-ellama-skills.el \
	-l tests/test-ellama-transient.el \
	-l tests/test-ellama-blueprint.el \
	-l tests/test-ellama-manual.el \
	-l tests/test-ellama-community-prompts.el

build:
	$(Q)emacs -batch \
		--eval "(package-initialize)" \
		--eval "(require 'cl-lib)" \
		--eval "(setq load-prefer-newer t)" \
		--eval "(setq byte-compile-error-on-warn t)" \
		--eval "(setq load-path (cl-remove-if (lambda (dir) (string-match-p \"/elpa/org-[^/]+/?$$\" dir)) (cons (expand-file-name \".\") load-path)))" \
		-f batch-byte-compile $(ELLAMA_COMPILE_ORDER)
	$(Q)printf 'build: OK\n'

test:
	$(Q)emacs -Q -batch \
		--eval "(package-initialize)" \
		--eval "(require 'cl-lib)" \
		--eval "(setq load-prefer-newer t)" \
		--eval "(setq load-path (cl-remove-if (lambda (dir) (string-match-p \"/elpa/org-[^/]+/?$$\" dir)) load-path))" \
		$(ELLAMA_TEST_LOAD) \
		--eval "(setq ert-quiet $(ERT_QUIET) ert-batch-backtrace-right-margin 200)" \
		--eval "(ert-run-tests-batch-and-exit t)"

test-detailed:
	$(Q)$(MAKE) --no-print-directory test ERT_QUIET=nil V=$(V)

test-dlp-invariants:
	$(Q)emacs -Q -batch \
		--eval "(package-initialize)" \
		--eval "(require 'cl-lib)" \
		--eval "(setq load-prefer-newer t)" \
		--eval "(setq load-path (cl-remove-if (lambda (dir) (string-match-p \"/elpa/org-[^/]+/?$$\" dir)) load-path))" \
		-L . \
		-l ellama.el \
		-l tests/test-ellama-tools-dlp-invariants.el \
		--eval "(setq ert-quiet $(ERT_QUIET) ert-batch-backtrace-right-margin 200)" \
		--eval "(ert-run-tests-batch-and-exit \"^test-ellama-dlp-inv-\")"

test-integration:
	$(Q)emacs -Q -batch \
		--eval "(package-initialize)" \
		--eval "(require 'cl-lib)" \
		--eval "(setq load-prefer-newer t)" \
		--eval "(setq load-path (cl-remove-if (lambda (dir) (string-match-p \"/elpa/org-[^/]+/?$$\" dir)) load-path))" \
		-L . \
		-l ellama.el \
		-l tests/integration-test-ellama.el \
		--eval "(setq ert-quiet $(ERT_QUIET) ert-batch-backtrace-right-margin 200)" \
		--eval "(ert-run-tests-batch-and-exit t)"

test-srt-integration:
	$(Q)ELLAMA_SRT_INTEGRATION=1 emacs -batch --eval "(package-initialize)" \
		--eval "(setq load-prefer-newer t)" \
		-l tests/test-ellama-tools-srt-integration.el \
		--eval "(setq ert-quiet $(ERT_QUIET) ert-batch-backtrace-right-margin 200)" \
		--eval "(ert-run-tests-batch-and-exit \"test-ellama-tools-srt-integration-\")"

docker-build-srt-parity:
	docker build -t $(SRT_PARITY_DOCKER_IMAGE) -f $(SRT_PARITY_DOCKERFILE) .

test-srt-integration-linux: docker-build-srt-parity
	docker run $(SRT_PARITY_DOCKER_RUN_FLAGS) \
		-v $(CURDIR):/work \
		-w /work \
		$(SRT_PARITY_DOCKER_IMAGE) \
		make test-srt-integration

check-compile-warnings:
	$(Q)emacs --batch --eval "(package-initialize)" --eval "(setq load-prefer-newer t)" --eval "(setq byte-compile-error-on-warn t)" --eval "(setq native-comp-eln-load-path (list default-directory))" -L . -f batch-native-compile $(ELLAMA_COMPILE_ORDER)
	$(Q)printf 'check-compile-warnings: OK\n'

checkdocs:
	$(Q)emacs -Q -batch \
		--eval "(setq load-prefer-newer t)" \
		--eval "(require 'checkdoc)" \
		--eval "(let* ((files (append (file-expand-wildcards \"ellama*.el\") (file-expand-wildcards \"tests/*.el\"))) (checkdoc-autofix-flag 'never) (checkdoc-verb-check-experimental-flag t) (checkdoc-diagnostic-buffer \"*ellama checkdoc errors*\") (issues 0)) (dolist (file files) (with-current-buffer (find-file-noselect file) (checkdoc-current-buffer t))) (when (get-buffer checkdoc-diagnostic-buffer) (with-current-buffer checkdoc-diagnostic-buffer (goto-char (point-min)) (while (re-search-forward \"^\\\\(.*\\\\):\\\\([0-9]+\\\\): \\\\(.*\\\\)$$\" nil t) (setq issues (1+ issues)) (princ (format \"%s:%s: %s\\n\" (match-string 1) (match-string 2) (match-string 3))))) (kill-buffer checkdoc-diagnostic-buffer)) (if (> issues 0) (progn (princ (format \"checkdocs: %d issue(s)\\n\" issues)) (kill-emacs 1)) (princ \"checkdocs: OK\\n\")))"

manual:
	$(Q)emacs -batch --eval "(package-initialize)" \
		--eval "(require 'project)" \
		--eval "(require 'cl-lib)" \
		--eval "(setq load-prefer-newer t)" \
		--eval "(setq load-path (cl-remove-if (lambda (dir) (string-match-p \"/elpa/org-[^/]+/?$$\" dir)) load-path))" \
		-l ellama-manual.el \
		--eval "(ellama-manual-export)"

format-elisp:
	$(Q)emacs -batch --eval "(setq load-prefer-newer t)" --eval "(let ((files (append (file-expand-wildcards \"ellama*.el\") (file-expand-wildcards \"tests/*.el\"))) (changed 0)) (package-initialize) (require 'transient) (dolist (file files) (with-current-buffer (find-file-noselect file) (let ((inhibit-message t)) (emacs-lisp-mode) (indent-region (point-min) (point-max)) (untabify (point-min) (point-max)) (delete-trailing-whitespace) (when (buffer-modified-p) (setq changed (1+ changed)) (save-buffer))))) (princ (format \"format-elisp: OK (%d files, %d formatted)\\n\" (length files) changed)))"

install-git-hooks:
	mkdir -p .git/hooks
	cp scripts/git-hooks/pre-commit .git/hooks/pre-commit
	cp scripts/git-hooks/pre-push .git/hooks/pre-push
	chmod +x .git/hooks/pre-commit .git/hooks/pre-push

refill-org := "(progn (setq load-prefer-newer t) (with-current-buffer (find-file-noselect \"FILE\") (package-initialize) (require (quote org)) (require (quote org-element)) (setq fill-column 80) (let ((inhibit-message t)) (save-excursion (org-with-wide-buffer (cl-loop for el in (reverse (org-element-map (org-element-parse-buffer) (quote (paragraph quote-block item)) (quote identity))) do (goto-char (org-element-property :contents-begin el)) (org-fill-paragraph)))) (when (buffer-modified-p) (save-buffer)))))"
refill-news-org := "(progn (setq load-prefer-newer t) (package-initialize) (require (quote org)) (require (quote org-element)) (with-current-buffer (find-file-noselect \"./NEWS.org\") (setq fill-column 80) (let ((inhibit-message t)) (save-excursion (save-restriction (goto-char (point-min)) (org-narrow-to-subtree) (cl-loop for el in (reverse (org-element-map (org-element-parse-buffer) (quote (paragraph quote-block item)) (quote identity))) do (goto-char (or (org-element-property :contents-begin el) (org-element-property :begin el))) (org-fill-paragraph)))) (when (buffer-modified-p) (save-buffer)))))"

refill-news:
	$(Q)emacs -batch --eval $(refill-news-org)

refill-readme:
	$(Q)emacs -batch --eval $(subst FILE,./README.org,$(refill-org))

check-elisp: format-elisp build test check-compile-warnings checkdocs check-transient-dup-keys check-copyright
	$(Q)if command -v ast-grep >/dev/null 2>&1; then \
		$(MAKE) --no-print-directory check-ast AST_GREP_MIN_SEVERITY=error; \
	fi

check-readme: refill-readme manual check-custom-variables check-commands

check-news: refill-news

check-custom-variables:
	$(Q)./scripts/check-custom-variables.sh

check-commands:
	$(Q)./scripts/check-commands.sh

check-transient-dup-keys:
	$(Q)./scripts/check-transient-dup-keys.sh

check-copyright:
	$(Q)./scripts/check-copyright.sh

check-ast:
	$(Q)./scripts/ensure-ast-grep-grammars.sh --langs elisp
	$(Q)ast-grep test --custom-languages allow --skip-snapshot-tests
	$(Q)ast-grep scan --custom-languages allow --report-style medium --min-severity $(AST_GREP_MIN_SEVERITY) -- $(AST_GREP_FILES)

gate-dlp:
	python3 eval/dlp/run.py --suite gate

eval-dlp-benchmark:
	python3 eval/dlp/run.py --suite benchmark
