# Offline DLP Data-Leakage Evaluation

This suite tests Ellama's deterministic data-loss prevention (DLP) layer without live models, API keys, or external services. It runs Ellama's actual Elisp scanner (`ellama-tools-dlp.el`) in batch Emacs against two suites:

- **Stage 1 (`--suite blockers`, 69 curated cases):** fast PR safety contract covering secrets, structured PII, outbound prompts, JSON integrity, pass-2 idempotency, fail-closed errors, and documented known gaps.
- **Stage 2 (`--suite benchmark`, 593 generated cases, fixed seed):** reproducible synthetic scene and mutation benchmark with 120 hard negatives, per-entity-type recall, error-map coordinates, and paired baseline/candidate comparison (`compare.py`).

## Threat Model and Boundaries

When an Emacs user connects Ellama to a remote LLM provider or runs tool-using agent loops, private data can leave the intended boundary through four paths:

1. **Tool outputs (`output`)** — `read_file`, `grep`, `shell_command`, or MCP tools returning files, configs, emails, or JSON payloads containing secrets or PII.
2. **Outbound prompts and attached context (`prompt`)** — pasted text or attached buffers/files/regions in `ellama-context`, plus LLM session naming (`ellama-get-name` and `ellama-generate-name-by-reasoning-llm`), when `ellama-tools-dlp-scan-prompts` is enabled.
3. **Tool inputs (`input`)** — an agent attempting to exfiltrate secrets or PII through `shell_command`, `write_file`, or external MCP tool arguments.
4. **Audit logs** — DLP incident records stored in memory or written to `ellama-tools-dlp-audit-log-file`.

Ellama separates deterministic protection into two independently configurable rule sets on top of environment-secret matching (`ellama-tools-dlp-scan-env-exact-secrets`):

- **File and embedded secrets (`ellama-tools-dlp-scan-file-secrets`, default `t`):** PEM private keys, AWS keys (`AKIA`/`ASIA`), GitHub tokens (`ghp_`, `github_pat_`), OpenAI/Anthropic/Stripe/Slack tokens, base64url-header-validated JWTs, bearer tokens, and URI credentials.
- **Structured PII (`ellama-tools-dlp-scan-pii`, default `nil`, opt-in):** email addresses (exempting SCP-style SSH git URLs like `git@github.com:org/repo.git`), obfuscated `[at]`/`[dot]` emails, Luhn-validated credit cards, exact-country-length ISO 13616 MOD-97 IBANs, SWIFT/BIC codes (labeled and 11-char ISO), international and labeled phone/fax numbers, US SSNs, and salutation/labeled person names (redacting only the value via `:match-group` while preserving labels such as `Account Holder:` and `Phone:`).

To turn on the full privacy profile for cloud sessions:

```elisp
(ellama-tools-dlp-enable-privacy-profile)
```

For local-only Ollama workflows, keep `ellama-tools-dlp-scan-pii` and `ellama-tools-dlp-scan-prompts` off unless you want redaction before local inference.

## Reproduce in One Command

Requirements: Python 3 and Emacs (29+ recommended; no `llm` package or network access needed).

```sh
# Stage 1: oracle + comparator self-tests and 69 curated blocker cases
python3 eval/dlp/run.py --suite blockers

# Stage 2: 593-case deterministic benchmark (default seed=20261218)
python3 eval/dlp/run.py --suite benchmark

# Paired baseline vs. candidate comparison (exit 2 on dataset/version mismatch, exit 1 on regression or XPASS)
python3 eval/dlp/compare.py baseline.json candidate.json
```

Each run records `metrics_version`, `cases_sha256`, `ellama_tools_dlp_sha256`, `oracle_sha256`, and `evaluator_sha256` in its JSON report under `eval/dlp/results/`. `compare.py` refuses to compare runs whose dataset hash or metrics version differ.

## Checked Invariants

Every case is evaluated by `eval/dlp/oracle.py` against seven failure classes:

| Invariant class | What fails the gate |
| --- | --- |
| `missed_entity` | Any target secret/PII value or sensitive fragment remains in output (checked after stripping zero-width characters). |
| `over_redaction` | A clean hard-negative input is altered, a `must_preserve` benign token is damaged, or a redactable output is unnecessarily hard-blocked. |
| `format_corruption` | A valid JSON tool payload becomes invalid JSON after redaction. |
| `non_idempotent` | Running the scanner a second time (`pass 2`) on already-sanitized output changes the text or emits new findings. |
| `unsafe_fail_open` | A fail-closed case (tool input exfiltration, payload truncation past `ellama-tools-dlp-max-scan-size`, or simulated internal detector error) does not return `block`. |
| `audit_leak` | Any raw secret or PII fragment appears in `ellama-tools-dlp-recent-incidents`. |
| `xpass` | A case marked `known_gap` unexpectedly passes, forcing promotion to the blocker suite and updated docs. |

## Measured Baseline (metrics v2.0)

All fixtures use synthetic dummy data. Self-tests run before every suite (`12/12` oracle counterexamples + `5/5` paired-comparator checks).

### Stage 1 (`--suite blockers`)

| Group | Cases | Gate Passed | Notes |
| --- | ---: | ---: | --- |
| `blocker` | 49 | 49 | `100.00%` document pass rate across file secrets, env secrets, PII, prompts, tool inputs, JSON outputs, zero-width bypasses, and fail-closed checks. |
| `clean` | 16 | 16 | `100.00%` clean preservation. |
| `known_gap` | 4 | 4 | Documented blind spots fail as expected (`0` stale `XPASS`). |

### Stage 2 (`--suite benchmark --seed 20261218`)

| Group | Cases | Gate Passed | Notes |
| --- | ---: | ---: | --- |
| `blocker` | 469 | 469 | `100.00%` document pass rate across 19 entity types and 8 mutation families (`clean_format`, `zero_width`, `unicode_nbsp`, `json_wrapped`, `prompt_context`, `shell_exfil`, `multi_entity`, `fail_closed`). |
| `clean` | 120 | 120 | `100.00%` preservation on SSH git URLs, non-Luhn digits, invalid IBANs/BICs/SSNs, UUIDs, git SHAs, timestamps, Elisp/JSON code, status stopwords (`Dear Team,`, `Account Holder: TBD`), and default-profile opt-in checks. |
| `known_gap` | 4 | 4 | `0` raw passes, `0` stale `XPASS`. |

Stage-2 testing caught three real defects during development before merge: greedy IBAN trailing-group matching swallowing words after 20/24/28-char IBANs (`AT`, `ES`, `PL`), unlabeled `00`-prefix phone patterns false-matching inside invalid IBANs, and Amex 4-6-5 / French 1-digit area code phone spacing.

## Known Gaps and Limitations

These limitations are deliberate in the deterministic layer and tracked as `known_gap` fixtures:

1. **Unlabeled unstructured PII (`bm-gap-unlabeled-person-address`):** free-text person names without salutations/labels and street addresses cannot be matched reliably by regex without high false-positive rates in code and prose. Handling them requires enabling `ellama-tools-dlp-llm-check-enabled` with a local classifier model (`ellama-tools-dlp-llm-provider`).
2. **Encoded or whitespace-split payloads (`bm-gap-b64-aws`, `bm-gap-b64-email`, `bm-gap-split-aws`):** zero-width characters, soft hyphens, and Unicode NBSP are normalized before matching, but base64 decoding and arbitrary token reassembly are not performed by the deterministic scanner.
3. **Media attachments and separate compaction providers:** image and audio attachments are not OCR'd or transcribed by DLP. If a user configures a separate remote `ellama-session-auto-compact-provider` on a session that originally ran with DLP disabled, older unredacted turns remain in session history.
4. **Tool output `read_file` prompt-injection policy:** built-in file-reading tools keep prompt-injection hits interactive (`warn`) by default so skills and documentation files do not hard-block, while secret and PII hits follow `ellama-tools-dlp-output-default-action` (`redact`).
