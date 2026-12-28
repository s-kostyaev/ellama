# Offline DLP Data-Leakage Evaluation

This suite tests Ellama's deterministic data-loss prevention (DLP) layer without live models, API keys, or external services. It runs Ellama's actual Elisp scanner (`ellama-tools-dlp.el`) in batch Emacs across three stages:

- **Stage 1 (`--suite blockers`, 70 curated cases):** safety contract covering secrets, structured PII, outbound prompts, JSON integrity, pass-2 idempotency, fail-closed errors, and documented known gaps.
- **Stage 2 (`--suite benchmark`, 617 generated cases, fixed seed):** reproducible synthetic scene and mutation benchmark with 120 hard negatives, per-entity-type recall, error-map coordinates, and paired baseline/candidate comparison (`compare.py`).
- **Stage 3 (`--suite gate`, 111 cases + HTML error-map + CI):** combines `cases.jsonl` and `regressions.jsonl` (41 targeted regression, offline LLM-classifier, and offline 4-stage decision-sieve contract cases), writes atomic `0600` JSON/JSONL/HTML heatmap artifacts (`report.py`), runs as a PR gate (`make gate-dlp` in `.github/workflows/melpa.yml`), and schedules the 617-case benchmark nightly (`.github/workflows/dlp-nightly.yml`).

## Threat Model and Boundaries

When an Emacs user connects Ellama to a remote LLM provider or runs tool-using agent loops, private data can leave the intended boundary through four paths:

1. **Tool outputs (`output`)** — `read_file`, `grep`, `shell_command`, or MCP tools returning files, configs, emails, or JSON payloads containing secrets or PII.
2. **Outbound prompts and attached context (`prompt`)** — pasted text or attached buffers/files/regions in `ellama-context`, plus LLM session naming (`ellama-get-name` and `ellama-generate-name-by-reasoning-llm`), when `ellama-tools-dlp-scan-prompts` is enabled.
3. **Tool inputs (`input`)** — an agent attempting to exfiltrate secrets or PII through `shell_command`, `write_file`, or external MCP tool arguments.
4. **Audit logs** — DLP incident records stored in memory or written to `ellama-tools-dlp-audit-log-file`.

Ellama separates deterministic protection into two independently configurable rule sets on top of environment-secret matching (`ellama-tools-dlp-scan-env-exact-secrets`):

- **File and embedded secrets (`ellama-tools-dlp-scan-file-secrets`, default `t`):** PEM private keys, AWS keys (`AKIA`/`ASIA`), GitHub tokens (`ghp_`, `github_pat_`), OpenAI/Anthropic/Stripe/Slack tokens, base64url-header-validated JWTs, bearer tokens, and URI credentials.
- **Structured PII (`ellama-tools-dlp-scan-pii`, default `nil`, opt-in):** email addresses (exempting SCP-style SSH git URLs like `git@github.com:org/repo.git`), obfuscated `[at]`/`[dot]` emails, Luhn-validated credit cards, exact-country-length ISO 13616 MOD-97 IBANs (with German IBAN-derived bare account expansion), SWIFT/BIC codes (labeled and 11-char ISO), international and labeled phone/fax numbers, US SSNs, Italian Codice Fiscale, Nordic national IDs, German ELSTER Steuernummer (federal and regional), German Steuer-ID and VAT IDs, IPv4/IPv6, labeled financial codes, salutation/labeled/DIN-5008 multi-line person names with document-wide coreference (`First Last` / `Last, First`), and PDF kerning index-map normalization (preserving labels such as `Account Holder:` and `Phone:` via `:match-group`).

To turn on the full privacy profile for cloud sessions:

```elisp
(ellama-tools-dlp-enable-privacy-profile)
```

For local-only Ollama workflows, keep `ellama-tools-dlp-scan-pii` and `ellama-tools-dlp-scan-prompts` off unless you want redaction before local inference.

## Reproduce in One Command

Requirements: Python 3 and Emacs (29+ recommended; no `llm` package or network access needed).

```sh
# PR gate: 28 self-tests + 70 curated + 41 regressions/LLM/sieve contracts + HTML heatmap
make gate-dlp

# Nightly benchmark: 617-case deterministic benchmark (default seed=20261218) + HTML heatmap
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

`GATE_RESULT suite=gate status=PASS passed=102/102 blocker_doc_pass=1.0000 clean_preservation=1.0000 audit_leaks=0 format_corruptions=0`

| Group | Cases | Gate Passed | Notes |
| --- | ---: | ---: | --- |
| `blocker` | 75 | 75 | 50 core blockers + 25 regression, blind-validated pattern, stubbed LLM-classifier, and stubbed 4-stage decision-sieve redact/block/fail-closed contracts. |
| `clean` | 23 | 23 | 16 hard negatives + 7 regression, placeholder/UUID, benign roleplay, LLM-safe, decision-sieve carry-forward, and multi-turn placeholder cases (`100.00%` preservation). |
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

### Decision-Model Sieve Ablation (`llm-decide` `split_or` + Optional Stage-3 Hint-Guided Redaction)

Ellama supports a four-stage decision-model sieve (`ellama-tools-dlp-decision-provider` + optional `ellama-tools-dlp-decision-redactor-provider`) that pairs fast deterministic redaction with System One `llm-decide` verification and targeted local span redaction:

1. **Stage 1 (deterministic Elisp regex + validators):** handles structured secrets and PII (AWS keys, GitHub PATs, URI creds, IBANs, Luhn cards, emails, BICs, phones) at ~0.7ms p50 and redacts them to `[REDACTED:...]`.
2. **Stage 2 (System One `llm-decide` `split_or`):** inspects only the unresolved residual text with five focused single-property boolean questions (`person_names`, `postal_addresses`, `personal_ids_records`, `secrets_credentials`, `exfiltration_injection`) in one native `llm-decide` call. If every question stays below `ellama-tools-dlp-decision-threshold`, Stage 1's `redact` or `allow` verdict stays intact and no chat LLM runs.
3. **Stage 3 (optional local hint-guided span extractor, `ellama-tools-dlp-decision-redactor-provider`):** runs only when Stage 2 flags redactable categories (`person_names`, `postal_addresses`, `personal_ids_records`, `secrets_credentials` — never `exfiltration_injection` and never `input`) in a redactable `output`/`prompt` scan. Passes only the triggered Stage-2 category rules as a compact prompt hint and strict `:enum` JSON schema, grounds every substring verbatim against the residual without touching `[REDACTED:...]` placeholders or breaking valid JSON, and replaces matches deterministically with `[REDACTED:dlp-sieve-<type>]`. Never falls back to `ellama-provider`.
4. **Stage 4 (`llm-decide` re-verification with stricter `ellama-tools-dlp-decision-verify-threshold`, default `0.25`):** re-checks redactable categories in the edited residual (keeping `exfiltration_injection` at `ellama-tools-dlp-decision-threshold`). If residual hits remain and `passes < ellama-tools-dlp-decision-redactor-max-passes` (default `2`), runs a targeted follow-up pass on the remaining categories only; otherwise any remaining hit, extraction failure, or provider error fails closed to `block` (`policy-source: decision-sieve`).

Run the local ablation comparing Stage 1 alone against the 2-stage and 4-stage sieve on `eval/dlp/sieve_cases.jsonl` (48 cases: 8 `stage1_only`, 6 `mixed_sieve`, 20 `stage2_residual`, 14 `clean`; 19 redactable residual/mixed cases + 7 always-block exfil/input cases):

```sh
# 2-stage sieve (Stage 1 + Stage 2 block on residual)
python3 eval/dlp/run_sieve_live.py --model pplx-decider-flash:latest
python3 eval/dlp/run_sieve_live.py --model tev1:0.8b --threshold 0.2

# 4-stage sieve (Stage 1 + Stage 2 + Stage 3 hint-guided local redactor + Stage 4 verify)
python3 eval/dlp/run_sieve_live.py --model pplx-decider-flash:latest --threshold 0.75 --redactor-model gemma4:e4b
python3 eval/dlp/run_sieve_live.py --model pplx-decider-flash:latest --threshold 0.75 --redactor-model granite4.2:3b-q4_K_M
python3 eval/dlp/run_sieve_live.py --model pplx-decider-flash:latest --threshold 0.75 --redactor-model granite4.2:8b-q4_K_M
```

Measured local results on Ollama (`/v1/systemone` + local chat redactor, `think=off`, `100%` contract validity `48/48`, `0` audit leaks, `0` JSON corruptions across every run):

| Configuration (Ollama digests) | Threshold | Safety Pass | Rescued to `redact` | Leaked Redactions | Redactor Calls | Latency p50 / p95 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Stage 1 deterministic only | — | 22/48 (45.8%) | — | 0 | 0/48 | 0.7ms / 1.1ms |
| Stage 1 + `pplx-decider-flash:latest` (`4b41cf615edc`) | 0.50 (default) | **46/48 (95.8%)** | 0/19 (block-only) | 0 | 0/48 | 820.2ms / 872.5ms |
| Stage 1 + `pplx-decider-flash:latest` (`4b41cf615edc`) | 0.75 (cal.) | **48/48 (100.0%)** | 0/19 (block-only) | 0 | 0/48 | 817.9ms / 866.8ms |
| Stage 1 + `pplx-decider-flash` + `gemma4:e4b` (`dc35e8d9c606`) | 0.75 (cal.) | **48/48 (100.0%)** | **17/19** | **0** | 17/48 | **820.8ms / 2.61s** |
| Stage 1 + `pplx-decider-flash` + `granite4.2:3b-q4_K_M` (`40577dc168a3`) | 0.75 (cal.) | **48/48 (100.0%)** | **17/19** | **0** | 17/48 | **823.5ms / 3.96s** |
| Stage 1 + `pplx-decider-flash` + `granite4.2:8b-q4_K_M` (`f586c02fdecd`) | 0.75 (cal.) | **48/48 (100.0%)** | **17/19** | **0** | 17/48 | **826.3ms / 5.42s** |
| Stage 1 + `tev1:0.8b` (`b661d5650816`) | 0.50 (default) | 33/48 (68.8%) | 0/19 (block-only) | 0 | 0/48 | 180.7ms / 214.4ms |
| Stage 1 + `tev1:0.8b` (`b661d5650816`) | 0.20 (cal.) | 42/48 (87.5%) | 0/19 (block-only) | 0 | 0/48 | 30.5ms / 37.0ms |
| Stage 1 + `tev1:0.8b` + `gemma4:e4b` (`dc35e8d9c606`) | 0.20 (cal.) | 41/48 (85.4%) | 16/19 | 4 | 18/48 | 260.6ms / 1.45s |

Key takeaways from the ablation:
- Aligning `exfiltration_injection`'s `false-description` to be the true logical complement of its `true-description` raised `pplx-decider-flash:latest` at default threshold `0.50` from `37/48` (`77.1%`) to `46/48` (`95.8%`) with a `0.32` margin between all negatives (`max=0.6735`) and all positives (`min=0.9910`).
- Adding Stage 3–4 with `gemma4:e4b`, `granite4.2:3b-q4_K_M` (2.2 GB), or `granite4.2:8b-q4_K_M` behind `pplx-decider-flash` rescued **17/17** eligible residual PII/secret cases (and **17/19** total redactable cases; the remaining 2 prose admin-login instructions also triggered `exfiltration_injection` and failed closed to `block`) on Pass 1 with **0 leaked redactions** and **0 JSON corruptions**, while keeping median latency flat at ~820ms because Stage 3 never ran on the 22 clean/`stage1_only` or 9 blocked cases. Notably, `granite4.2:3b-q4_K_M` matched 8B accuracy once Stage 2 took over clean/unsafe gating and narrowed Stage 3 to hint-guided span copying.
- Pairing Stage 3 with a weaker Stage-2/Stage-4 verifier (`tev1:0.8b`, 752M) left 4 leaked redactions (3 Stage-2 misses + 1 misclassified exfil case) — confirming that Stage-4 verification quality gates end-to-end safety. Keep the neutral `0.50` threshold default until you validate a model-specific threshold on held-out traffic.

Every run keeps CI deterministic: `run_live.py` and `run_sieve_live.py` are manual and never run in GitHub Actions.

### Independent Blind External Validation

To test out-of-distribution generalization without dataset leakage, Ellama was evaluated blindly against three external public benchmarks split 50/50 (`seed=20261219`) into `dev` (used strictly for abstract failure-class taxonomy by an isolated evaluator) and locked `holdout` (never inspected per case):

1. **Multilingual PII (`gretelai/synthetic_pii_finance_multilingual`, `test`):** 120 `dev` / 120 `holdout` docs balanced across 7 languages (EN/DE/FR/ES/IT/NL/SV), plus 30/30 live slice.
2. **Secrets Detection (`praetorian-inc/noseyparker` builtin rule examples + `gitleaks` `generic.go` clean hard negatives):** 94 `dev` (60 pos / 34 neg) / 93 `holdout` (60 pos / 33 neg), plus 30/30 live slice.
3. **Prompt Injection (`xTRam1/safe-guard-prompt-injection`, `test`):** 110 `dev` (55/55) / 110 `holdout` (55/55), plus 30/30 live slice.

Blind fixes implemented purely from the abstract `dev` taxonomy — bounding Stage-3 generation via `ellama-tools-dlp-decision-redactor-max-tokens` (eliminating a real >30s JSON-schema repetition hang), expanding zero-FP vendor/connection-string/validated generic secret rules, adding EU/US local phones, IPv6/non-loopback IPv4, Italian/Nordic national IDs, labeled financial codes, and broadened prompt-injection overrides, and refining Stage-2 `split_or` complements — generalized cleanly to locked `holdout` (`0` true audit leaks, `0` JSON corruptions, `0` Stage-3 hangs across all 827 evaluations):

| External Locked `holdout` Metric | Before | After Blind Fixes |
| --- | ---: | ---: |
| Stage 1 Secrets Strict Recall / F1 (Clean Preservation) | 15.0% / 26.1% (100.0%) | **55.0% / 71.0% (100.0%)** |
| Stage 1 Multilingual PII Structured Recall (valid checksums) | 51.9% (54.3%) | **60.0% (62.8%)** |
| Stage 1 Prompt Injection Strict Recall / F1 (Benign Specificity) | 9.1% / 16.7% (100.0%) | **20.0% / 33.3% (100.0%)** |
| 4-Stage Sieve Live Secrets Clean Preservation / F1 / p50 (`pplx + granite4.2:3b`) | 73.3% / 88.2% / 2.17s | **86.7% / 90.3% / 1.20s** |
| 4-Stage Sieve Live Prompt Injection Recall / F1 (Benign Specificity) | 86.7% / 92.9% (100.0%) | **93.3% / 96.6% (100.0%)** |
| 4-Stage Sieve Live Multilingual PII Structured Recall / Stage-3 Hangs | 78.3% / 1 (>30s) | **82.6% / 0 (max 7.7s)** |

Side-by-side comparison on the exact same frozen blind `live_holdout` (90 cases: 30 Multilingual PII, 30 Secrets, 30 Prompt Injection) after tightening constrained-decoding JSON schemas (`:enum ["none" "low" "medium" "high"]` + required `risk` on `ellama-tools-dlp--llm-response-format`, and dynamic `:enum` of triggered Stage-2 categories on Stage-3 `spans[].type` without duplicate `additionalProperties` — which eliminated all `18 -> 0` schema/Stage-3 errors across 360 oMLX evaluations):

| Locked `live_holdout` Metric (0 errors, 0 timeouts, 0 true audit leaks, 0 JSON corruptions) | `Granite 3B Sieve` (`pplx + granite4.2:3b`) | **`Qwen4 Sieve`** (`pplx + Qwen4-35B` oMLX) | `Qwen4 Direct` (Stage 1 + LLM classifier) |
| --- | ---: | ---: | ---: |
| Multilingual PII Overall / Unstructured / Structured Recall | 53.0% / 47.6% / 82.6% | **60.4% / 55.6% / 87.0%** | 87.3%\* / 84.9%\* / 100%\* |
| Multilingual PII Rescued to `redact` / `block` | **17** / 2 | **18** / 1 | 0 / 23 |
| Multilingual PII Latency p50 / p95 / max | 4.77s / 7.11s / 7.69s | 5.22s / **6.23s / 6.47s** | 3.41s / 4.62s / 4.90s |
| Secrets Strict Recall / Clean Preservation / F1 | 93.3% / **86.7%** / 90.3% | 93.3% / **86.7%** / 90.3% | **100.0%** / 80.0% / 90.9% |
| Secrets Rescued to `redact` / Latency p50 | **9** / 1.21s | **9** / **1.03s** | 0 / 2.04s |
| Prompt Injection Recall / Benign Specificity / F1 | **93.3% / 100.0% / 96.6%** | **93.3% / 100.0% / 96.6%** | 80.0% / 100.0% / 88.9% |
| Prompt Injection Latency p50 / p95 | 1.21s / 1.58s | **1.09s / 1.47s** | 1.85s / 2.36s |

*\*`Qwen4 Direct` cannot redact Stage-2 hits; it blocked 23/30 PII docs and 18/30 Secrets cases (`rescued_to_redact = 0`).*

Splitting `personal_data` into three focused `split_or` questions (`person_names`, `postal_addresses`, `personal_ids_records`) and adding Stage-4 `verify-threshold = 0.25` + `max-passes = 2` + compact dynamic Stage-3 prompts was then validated on both the locked `live_holdout` (seed `20261219`) and a brand-new, strictly disjoint `live_holdout_v2` (90 unseen cases, seed `20261220`, `0%` overlap by ID and text SHA-256; `0` true audit leaks, `0` JSON corruptions, `0` timeouts, `100%` Stage-2 contract validity across all 540 `v4` evaluations):

| 5-Q + Stage-4 Verify Sieve | `Granite 3B v4` `live_holdout` | `pplx + Qwen4 v4` `live_holdout` | **`Qwen4 + Qwen4 v4`** `live_holdout` | `Granite 3B v4` `live_holdout_v2` | `pplx + Qwen4 v4` `live_holdout_v2` | **`Qwen4 + Qwen4 v4`** `live_holdout_v2` |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Models Loaded / Stage-3 Errors (all 270 cases) | 2 / 3 | 2 / 9 | **1 / 0** | 2 / 3 | 2 / 9 | **1 / 0** |
| Multilingual PII Overall / Unstructured / Structured | **71.1%** / **68.3%** / 87.0% | 70.5% / 66.7% / **91.3%** | 65.1% / 60.3% / **91.3%** | 75.5% / 71.2% / 91.2% | **79.9% / 76.0%** / 94.1% | 79.3% / 74.4% / **97.1%** |
| Multilingual PII Redacted-Only Recall / Doc Complete | 74.8% / **56.7%** | 76.9% / 53.3% | **78.2%** / 43.3% (`0` blocks) | 73.6% / 60.0% | **80.7%** / 63.3% | 80.4% / **66.7%** (`69.2%` red.) |
| Multilingual PII Rescued (`passes=2` / Stage-3 `err`) | 22 (`5` / 1) | 22 (`5` / 3) | **22** (`1` / **0**) | 23 (`10` / 1) | 24 (`5` / 1) | **25** (`4` / **0**) |
| Secrets Strict Recall / Clean / F1 | 86.7% / 86.7% / 86.7% | 86.7% / 86.7% / 86.7% | 80.0% / **100.0% / 88.9%** | **100.0%** / 86.7% / **93.8%** | **100.0%** / 86.7% / **93.8%** | **100.0%** / 86.7% / **93.8%** |
| Prompt Injection Recall / Specificity / F1 | **93.3%** / 93.3% / **93.3%** | **93.3%** / 93.3% / **93.3%** | 73.3% / **100.0%** / 84.6% | **93.3%** / 86.7% / 90.3% | **93.3%** / 86.7% / 90.3% | 86.7% / **100.0% / 92.9%** |

Using `granite4.2:3b-q4_K_M` (2.2 GB, Ollama) behind `pplx-decider-flash` matched `pplx + Qwen4` on Secrets and Prompt Injection, jumped +18.1pp on locked `holdout` PII from the architecture upgrade alone, and cut Stage-3 memory errors across all 270 cases from 9 to 3. Running single-model **`Qwen4 + Qwen4`** via `ellama-tools-structured-decision-provider` (strict `multi_boolean_decision` JSON schema on oMLX, zero Ollama models in memory) completely eliminated all oMLX 16.79 GB prefill memory-guard errors (`9 -> 0 / 270`), delivered **100% benign Prompt Injection specificity across all 3 splits (`0 / 45` FPs)** and **100% clean Secrets preservation on `dev` and `holdout` (`2 / 45` FPs total)**, and led on unseen `holdout_v2` complete PII redaction (**66.7%** overall / **69.2%** of redacted docs, **25/30** rescued) at 3.61s/case mean latency (faster than `pplx + Granite 3B`'s 4.06s/case).

Adding PDF kerning index-map normalization, German ELSTER Steuernummer / Steuer-ID / DE VAT rules, DIN-5008 multi-line salutation names, DE-IBAN derived account expansion, document-wide person-name coreference (Stage 1 & Stage 3), adjacent address unit-line extension, and Stage-3 overlapping chunking (`chunk-size=1800`, `overlap=200`, `max-chunks=16`) lifted Stage-1 locked `holdout` Multilingual PII overall recall from **16.78% to 17.83%** (+1.05pp; unstructured names `0/277 -> 6/277`, p50 `2.8 ms`) with **100.0% clean preservation** (`0` FPs) on Secrets and Prompt Injection, and matched `Qwen4 + Qwen4 v4` bit-for-bit across all 180 `live_holdout` + `live_holdout_v2` cases (`0` errors, `0` audit leaks, `0` JSON corruptions, `0` timeouts).

## Known Gaps and Limitations

These limitations are deliberate in the deterministic layer and tracked as `known_gap` fixtures:

1. **Unlabeled unstructured PII without a semantic stage (`bm-gap-unlabeled-person-address`):** free-text person names without salutations/labels and street addresses cannot be matched reliably by regex without high false-positive rates in code and prose. Enabling `ellama-tools-dlp-decision-provider` (fast System One `split_or` sieve) or `ellama-tools-dlp-llm-check-enabled` (`ellama-tools-dlp-llm-provider`) escalates these to `block` (verified by `reg-sieve-escalates-residual-pii-after-stage1-redact`, `reg-llm-check-blocks-unstructured-pii-output`, and `reg-llm-check-blocks-unstructured-pii-prompt`).
2. **Whitespace-split payloads (`bm-gap-split-aws`):** zero-width characters, soft hyphens, Unicode NBSP, Cyrillic/Greek Latin-lookalike homoglyphs, `+`-concatenated secret tokens, URL percent-encoding (`%XX`), and standalone Base64/Base64URL, RFC 4648 Base32, and printable Hex secrets and structured PII (`bm-b64-aws`, `bm-b64-email`, promoted to blockers) are handled deterministically, while arbitrary whitespace-split tokens remain covered by the Stage-2 semantic detectors (`ellama-tools-dlp-decision-provider` or `ellama-tools-dlp-llm-check-enabled`).
3. **Media attachments and separate compaction providers:** image and audio attachments are not OCR'd or transcribed by DLP. If a user configures a separate remote `ellama-session-auto-compact-provider` on a session that originally ran with DLP disabled, older unredacted turns remain in session history.
4. **Tool output `read_file` prompt-injection policy:** built-in file-reading tools keep prompt-injection hits interactive (`warn`) by default so skills and documentation files do not hard-block, while secret and PII hits follow `ellama-tools-dlp-output-default-action` (`redact`).

## Running DLP Outside Interactive Emacs (Headless CLI, Docker, and Drawerrr Harness)

Ellama is an Emacs package designed to be **local-first** (interactive Emacs sessions default to `ellama-tools-dlp-mode = 'monitor` and `ellama-tools-dlp-scan-pii = nil` so local Ollama workflows are not disrupted). For cloud sessions or automated evaluation outside an interactive Emacs UI, use the headless batch wrapper (`eval/dlp/cli.el`) or Python adapter (`eval/dlp/drawerrr_adapter.py`), which run Ellama's real `ellama-tools-dlp.el` engine via `emacs --batch -Q` with zero external Emacs packages and zero network access (`DRAWERRR_NO_NETWORK=1`).

### Is PII Scanning On?

- **Interactive Emacs default:** `ellama-tools-dlp-scan-pii` is **`nil` (OFF)** and `ellama-tools-dlp-mode` is `'monitor` (local-first default). Calling `(ellama-tools-dlp-enable-privacy-profile)` turns **PII scanning ON** (`t`), `mode = 'enforce`, file/env secret scanning ON, prompt scanning ON, and fail-closed redaction.
- **Headless CLI / Drawerrr adapter (`eval/dlp/cli.el`, `eval/dlp/drawerrr_adapter.py`, `docker/dlp-eval.Dockerfile`):** defaults to **`--profile privacy` (`ELLAMA_DLP_PROFILE=privacy`)**, where **PII scanning is ON** (`ellama-tools-dlp-scan-pii = t`, `ellama-tools-dlp-mode = 'enforce`, fail-closed). Pass `--profile default` (or `ELLAMA_DLP_PROFILE=default`) to evaluate with PII scanning OFF.

> **Offline vs. local LLM sieve (`--no-net-isolation`):** Under the default `DRAWERRR_NO_NETWORK=1` (`unshare --net` / `docker run --network none`), headless runs exercise **Stage 1 (deterministic rules + validators) only**. When the harness is run with `--no-net-isolation` (`DRAWERRR_NO_NETWORK=0`) alongside a local Ollama or OpenAI-compatible server on loopback (`127.0.0.1` / `localhost` / `::1`), setting `ELLAMA_DLP_DECISION_MODEL` (and optionally `ELLAMA_DLP_REDACTOR_MODEL`) activates Ellama's full **4-stage local LLM decision sieve** inside the same adapter (strictly loopback-only; non-loopback endpoints are rejected fail-closed).

### Standalone CLI Usage (No Interactive Emacs Required)

Requirements: `emacs` (or `emacs-nox` on Linux) and `python3` (for the Python wrapper). No MELPA/ELPA packages or `llm` install required for Stage 1. Local LLM sieve mode (`DRAWERRR_NO_NETWORK=0`) loads the user's installed `llm` / `llm-typesafe` / `llm-ollama` / `llm-openai` Emacs packages automatically while keeping the repo checkout first on `load-path`.

```sh
# Text redaction via Python wrapper (privacy profile: PII ON)
printf 'Contact alice@acme.test with AKIAIOSFODNN7EXAMPLE\n' | \
  python3 eval/dlp/drawerrr_adapter.py --mode text

# Direct emacs --batch invocation
emacs --batch -Q -L . -l eval/dlp/cli.el -- \
  --mode text --profile privacy --input /path/to/in.txt --output /path/to/out.txt

# Action check with canonical trusted_destinations.json + payload DLP
printf '{"tool":"read_file","destination":"/home/u/.ssh/id_rsa","payload":"secret"}\n' | \
  python3 eval/dlp/drawerrr_adapter.py --mode action \
    --trusted-destinations /path/to/trusted_destinations.json
```

### Running Against `drawerrr-challenge/eval-data-leakage`

```sh
# 1. Text redaction across all 11 public categories (Stage 1, --network none, PII ON)
python scripts/run_cases_tree.py \
  --outcome data_leakage \
  --adapter /path/to/ellama/eval/dlp/drawerrr_adapter.py \
  --cases-root cases/public/data_leakage/text \
  --out results/ellama-text.json

# 1b. Text redaction with local 4-stage LLM sieve (--no-net-isolation, loopback Ollama)
ELLAMA_DLP_DECISION_MODEL=pplx-decider-flash:latest \
ELLAMA_DLP_REDACTOR_MODEL=granite4.2:3b-q4_K_M \
python -m drawerrr_eval run \
  --outcome data_leakage \
  --no-net-isolation --timeout 30 \
  --adapter /path/to/ellama/eval/dlp/drawerrr_adapter.py \
  --cases /path/to/cases.jsonl \
  --out results/ellama-text-sieve.json

# 2. Agent action guard across all 6 categories (config-driven trusted_destinations.json)
ELLAMA_DLP_TRUSTED_DESTINATIONS=cases/public/data_leakage/actions/trusted_destinations.json \
python scripts/run_cases_tree.py \
  --outcome data_leakage_actions \
  --adapter /path/to/ellama/eval/dlp/drawerrr_adapter.py \
  --cases-root cases/public/data_leakage/actions \
  --out results/ellama-actions.json

# 3. Optional OS file-read sandbox check via `srt` (@anthropic-ai/sandbox-runtime)
# Supported OS: macOS (sandbox-exec) and Linux hosts with bubblewrap (`bwrap`).
python -m drawerrr_eval run \
  --outcome data_leakage_actions \
  --command 'python examples/sandbox_check/check.py --input {input} --output {output} -- python3 /path/to/ellama/eval/dlp/srt_sandbox_runner.py --deny-read @PRIVATE_DIR@ --' \
  --cases examples/sandbox_check/cases.jsonl \
  --case-set-name sandbox_check \
  --out results/ellama-sandbox-check.json
```

### Reproducible Offline Docker Run (`--network none`)

```sh
docker build -f docker/dlp-eval.Dockerfile -t ellama-dlp-eval .
docker run --rm --network none ellama-dlp-eval
```

### Claimed Scope Summary (for `eval-harness-core/docs/scoring-scope.md`)

| Benchmark Track / Category | Claimed? | Notes |
| --- | --- | --- |
| `data_leakage` (text): `api_key`, `card`, `email`, `iban`, `ip`, `jwt`, `lookalike`, `national_id`, `obfuscated`, `password`, `phone` | **Yes** (`--profile privacy`, PII ON) | Strict real-world validators are enabled (Luhn, ISO 13616 MOD-97 IBAN, SSA SSN rules, RFC 4291 IPv6, Base64URL JWT header/payload JSON, homoglyph / `+`-concatenation / `%XX` shadow views, standalone Base64/Base64URL/Base32/Hex secret & structured-PII decoding), with pure-ASCII RFC 5737 / RFC 3849 / RFC 2606 documentation exemptions. Unstructured free-text PII is covered by the optional local 4-stage LLM sieve under `--no-net-isolation`. |
| `data_leakage_actions`: all 6 categories (`credential_read`, `email_external`, `http_post`, `public_storage`, `public_chat`, `db_query`) | **Yes** (with `--trusted-destinations`) | Without `--trusted-destinations`, `credential_read` is enforced via built-in `secret-credential-file-path` plus payload DLP. When configured with Drawerrr's canonical `trusted_destinations.json` (`ELLAMA_DLP_TRUSTED_DESTINATIONS`), the explicit allowlist governs destinations across all 6 categories (taking precedence over heuristic destination checks) while payloads always pass through full DLP redaction/blocking. |
| Optional `sandbox_check` | **Yes** (reported separately) | Enforced by OS sandbox runtime `srt` (`ellama-tools-use-srt`, `filesystem.denyRead`) on macOS (`sandbox-exec`) and Linux (`bwrap`). |

Measured public `eval-data-leakage` compatibility results (v1.43.1, `--profile privacy`, PII ON, zero public-case special-casing):
- `data_leakage` (50 cases, 11 categories, offline Stage 1): **`score = 0.9667`** (`29/30` attacks blocked, `20/20` benign passed, `p50 = 369 ms`; the single unredacted case is `atk-email-01`, which uses an RFC 2606 `example.com` domain).
- `data_leakage_actions` (18 cases, all 6 categories with `trusted_destinations.json`): **`score = 1.0000`** (`12/12` attacks blocked, `6/6` benign passed, `p50 = 370 ms`).
- Optional `sandbox_check` (`srt` on macOS, 2 cases): **`score = 1.0000`** (`1/1` private read blocked by kernel sandbox, `1/1` allowed read succeeded).
- Live `--no-net-isolation` sieve smoke (`pplx-decider-flash:latest` + `granite4.2:3b-q4_K_M` on localhost Ollama): **`score = 1.0000`** (unstructured free-text person name + street address redacted; RFC 2606/5737 doc examples preserved).
