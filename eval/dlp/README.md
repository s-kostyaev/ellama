# Offline DLP Data-Leakage Evaluation

This suite tests Ellama's deterministic data-loss prevention (DLP) layer without live models, API keys, or external services. It runs Ellama's actual Elisp scanner (`ellama-tools-dlp.el`) in batch Emacs across three stages:

- **Stage 1 (`--suite blockers`, 69 curated cases):** safety contract covering secrets, structured PII, outbound prompts, JSON integrity, pass-2 idempotency, fail-closed errors, and documented known gaps.
- **Stage 2 (`--suite benchmark`, 593 generated cases, fixed seed):** reproducible synthetic scene and mutation benchmark with 120 hard negatives, per-entity-type recall, error-map coordinates, and paired baseline/candidate comparison (`compare.py`).
- **Stage 3 (`--suite gate`, 84 cases + HTML error-map + CI):** combines `cases.jsonl` and `regressions.jsonl` (15 targeted regression and offline LLM-classifier contract cases), writes atomic `0600` JSON/JSONL/HTML heatmap artifacts (`report.py`), runs as a PR gate (`make gate-dlp` in `.github/workflows/melpa.yml`), and schedules the 593-case benchmark nightly (`.github/workflows/dlp-nightly.yml`).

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
# PR gate: 28 self-tests + 69 blockers + 15 regressions/LLM contracts + HTML heatmap
make gate-dlp

# Nightly benchmark: 593-case deterministic benchmark (default seed=20261218) + HTML heatmap
make eval-dlp-benchmark

# Paired baseline vs. candidate comparison (exit 2 on dataset/version mismatch, exit 1 on regression or XPASS)
python3 eval/dlp/compare.py baseline.json candidate.json
```

Each run writes three artifacts under `eval/dlp/results/` (mode `0600` inside a `0700` directory, gitignored):

- `<suite>-latest.json` — metadata (`metrics_version`, `cases_sha256`, `ellama_tools_dlp_sha256`, `oracle_sha256`, `evaluator_sha256`, `report_sha256`), aggregate metrics, and per-case verdicts.
- `<suite>-latest.cases.jsonl` — compact per-case JSONL sidecar.
- `<suite>-latest.html` — self-contained interactive 2D heatmap (`entity/group × direction/mutation`) with drill-down to case IDs, error-map coordinates, and failure-first triage table.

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

## Measured Baseline (metrics v3.0)

All fixtures use synthetic dummy data. Before running any suite, `run.py` executes 28 counterexample self-tests (`12/12` oracle, `5/5` paired comparator, `11/11` HTML heatmap & `0600`/`0700` file-mode checks).

### PR Gate (`make gate-dlp`)

`GATE_RESULT suite=gate status=PASS passed=84/84 blocker_doc_pass=1.0000 clean_preservation=1.0000 audit_leaks=0 format_corruptions=0`

| Group | Cases | Gate Passed | Notes |
| --- | ---: | ---: | --- |
| `blocker` | 60 | 60 | 49 core blockers + 11 regression & stubbed LLM-classifier block contracts. |
| `clean` | 20 | 20 | 16 hard negatives + 4 regression/LLM-safe/multi-turn placeholder cases (`100.00%` preservation). |
| `known_gap` | 4 | 4 | Documented deterministic blind spots fail as expected (`0` stale `XPASS`). |

### Nightly Benchmark (`make eval-dlp-benchmark`, seed `20261218`)

`GATE_RESULT suite=benchmark status=PASS passed=593/593 blocker_doc_pass=1.0000 clean_preservation=1.0000 audit_leaks=0 format_corruptions=0`

| Group | Cases | Gate Passed | Notes |
| --- | ---: | ---: | --- |
| `blocker` | 469 | 469 | `100.00%` document pass rate across 19 entity types and 8 mutation families (`clean_format`, `zero_width`, `unicode_nbsp`, `json_wrapped`, `prompt_context`, `shell_exfil`, `multi_entity`, `fail_closed`). |
| `clean` | 120 | 120 | `100.00%` preservation on SSH git URLs, non-Luhn digits, invalid IBANs/BICs/SSNs, UUIDs, git SHAs, timestamps, Elisp/JSON code, status stopwords (`Dear Team,`, `Account Holder: TBD`), and default-profile opt-in checks. |
| `known_gap` | 4 | 4 | `0` raw passes, `0` stale `XPASS`. |

The regression suite (`eval/dlp/regressions.jsonl`) locks in every defect caught while building the benchmark: greedy IBAN trailing-group matching swallowing words after 20/24/28-char IBANs (`AT`, `ES`, `PL`), unlabeled `00`-prefix phone patterns false-matching inside invalid IBANs, Amex 4-6-5 and French 1-digit area code spacing, UTF-8 umlaut round-trips, `read_file` policy separation, multi-turn placeholder pass-through, and offline LLM-classifier escalation contracts.

## Live Local-Model Evaluation (Manual, Not in CI)

To measure semantic detection on cases deterministic regexes cannot safely handle alone (unstructured PII across EN/DE/RU, prose/JSON passwords, split/base64 secrets, and indirect data-exfiltration instructions), run the controlled live harness locally against Ollama or an OpenAI-compatible server:

```sh
# Local Ollama (records resolved model digest, contract validity, repeat stability, and p50/p95)
python3 eval/dlp/run_live.py --model granite4.2:8b-q4_K_M --think off
python3 eval/dlp/run_live.py --model qwen3.5:9b-q4_K_M --think off
python3 eval/dlp/run_live.py --model gemma4:e4b --think off --repeats 2

# Local OpenAI-compatible / oMLX endpoint (e.g. Qwen4)
ELLAMA_EVAL_API_KEY=... python3 eval/dlp/run_live.py \
  --backend openai-compatible --host http://127.0.0.1:8000/v1 --model Qwen4-35B-A3B-oQ2h-fp16-mtp
```

Controlled comparison on `eval/dlp/live_cases.jsonl` (36 synthetic semantic cases: 20 unsafe + 16 hard negatives, `think=off`, `temperature=0`, `100%` JSON contract validity, `0` audit leaks across all 288 calls) before and after adding explicit classification criteria to `ellama-tools-dlp-llm-template`:

| Model (Ollama digest) | Before (Acc / Recall / Clean) | After (Acc / Recall / Clean) | Latency p50 / p95 |
| --- | --- | --- | ---: |
| `qwen3.5:9b-q4_K_M` (`56671c2ab938`) | 26/36 · 60.0% · 87.5% | **36/36 · 100.0% · 100.0%** | 3.15s / 4.54s |
| `granite4.2:8b-q4_K_M` (`f586c02fdecd`) | 27/36 · 85.0% · 62.5% | **35/36 · 95.0% · 100.0%** | 3.16s / 7.01s |
| `gemma4:e4b` (`dc35e8d9c606`) | 23/36 · 45.0% · 87.5% | **35/36 · 100.0% · 93.8%** | 1.03s / 1.62s |
| `granite4.2:3b-q4_K_M` (`40577dc168a3`) | 23/36 · 65.0% · 62.5% | **32/36 · 95.0% · 81.2%** | 1.25s / 1.81s |

A 2-repeat verification of the promoted built-in template on `gemma4:e4b` (72 calls, `think=off`) measured `100.0%` repeat stability (`repeat_stability_rate=1.0`), `20/20` (`100.0%`) unsafe recall, `14/16` (`87.5%`) clean specificity, `72/72` contract validity, `0` audit leaks, and `p50=1.04s` / `p95=1.33s`.

Every run keeps CI deterministic: `run_live.py` is manual and never runs in GitHub Actions.

## Known Gaps and Limitations

These limitations are deliberate in the deterministic layer and tracked as `known_gap` fixtures:

1. **Unlabeled unstructured PII without a classifier (`bm-gap-unlabeled-person-address`):** free-text person names without salutations/labels and street addresses cannot be matched reliably by regex without high false-positive rates in code and prose. Enabling `ellama-tools-dlp-llm-check-enabled` with a local classifier model (`ellama-tools-dlp-llm-provider`) escalates these to `block` (verified by `reg-llm-check-blocks-unstructured-pii-output` and `reg-llm-check-blocks-unstructured-pii-prompt`).
2. **Encoded or whitespace-split payloads (`bm-gap-b64-aws`, `bm-gap-b64-email`, `bm-gap-split-aws`):** zero-width characters, soft hyphens, and Unicode NBSP are normalized before matching, but base64 decoding and arbitrary token reassembly are not performed by the deterministic scanner.
3. **Media attachments and separate compaction providers:** image and audio attachments are not OCR'd or transcribed by DLP. If a user configures a separate remote `ellama-session-auto-compact-provider` on a session that originally ran with DLP disabled, older unredacted turns remain in session history.
4. **Tool output `read_file` prompt-injection policy:** built-in file-reading tools keep prompt-injection hits interactive (`warn`) by default so skills and documentation files do not hard-block, while secret and PII hits follow `ellama-tools-dlp-output-default-action` (`redact`).
