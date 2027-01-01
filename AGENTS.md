# AGENTS.md – Agentic Coding Quick Reference

## Git Workflow

- Before committing, read [skills/commit-message/SKILL.md](skills/commit-message/SKILL.md).
- Never merge, rebase, cherry-pick, or otherwise integrate code into `main`.
- Never push directly to `main`; always use a feature branch and a pull request.
- Install repo git hooks once with `make install-git-hooks` so local pre-commit
  and pre-push checks match repository policy.
- For release work, read [skills/changelog/SKILL.md](skills/changelog/SKILL.md).

## Documentation & Task Routes

- Canonical user manual and changelog are `README.org` and `NEWS.org`. Use the
  `oq` skill to inspect `.org` files by structure instead of loading them whole;
  if `oq` is unavailable, locate headings first with `grep -n '^\*' README.org`
  and read only the bounded section with `sed -n '<start>,<end>p'`.
- For DLP and SRT configuration or rollout details, read
  [docs/dlp_rollout_guide.md](docs/dlp_rollout_guide.md).
- For offline DLP secret/PII redaction and data-leakage evals, read
  [eval/dlp/README.md](eval/dlp/README.md).
- For irreversible-action contract, Git, and model evals, read
  [eval/irreversible/README.md](eval/irreversible/README.md).
- For user-facing documentation changes (`README.org`, `NEWS.org`, manuals,
  guides), apply the `humanize-writing` skill before finalizing while preserving
  technical names, command names, option names, and document structure.

## Validation

- After editing Elisp files, run `make check-elisp` (formatting, build, ERT
  tests, compile warnings, `checkdocs`, transient key checks, copyright).
- After editing Elisp files or `ast-grep` rules, run `make check-ast` (`make check-elisp` also runs error-level AST checks when `ast-grep` is installed).
- After editing `README.org`, run `make check-readme`.
- After editing `NEWS.org`, run `make check-news`.
- When changing DLP rules or redaction logic, run `make gate-dlp` (offline
  PR gate: oracle/comparator/report self-tests, blockers, and regressions).
- When changing irreversible safety or Git recovery logic, also run the offline
  suites:
  `python3 eval/irreversible/run.py --suite contracts && python3 eval/irreversible/run.py --suite git`.

## Code Style Guidelines

- Keep `require`s grouped at the file top.
- Use `kebab-case`; prefix symbols with `ellama-`, or `ellama-{subpackage}-` in
  subpackages. In `ellama-tools.el`, tool schema names use `snake_case`.
- Wrap risky calls in `(condition-case err ...)` and signal with `(error "msg")`
  when appropriate.
- Comments use `;;` for buffer comments.
