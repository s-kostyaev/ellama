#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Run Ellama's Stage 1-3 offline DLP invariant evaluation suites."""

from __future__ import annotations

import argparse
import hashlib
import json
import os
import subprocess
import sys
from collections import Counter, defaultdict
from pathlib import Path

EVAL_DIR = Path(__file__).resolve().parent
REPO = EVAL_DIR.parents[1]
METRICS_VERSION = "3.0"

if str(EVAL_DIR) not in sys.path:
    sys.path.insert(0, str(EVAL_DIR))

import generate  # noqa: E402
from oracle import evaluate_case  # noqa: E402
import report as report_mod  # noqa: E402
import test_compare  # noqa: E402
import test_oracle  # noqa: E402
import test_report  # noqa: E402


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def sha256_files(paths: list[Path]) -> str:
    h = hashlib.sha256()
    for p in paths:
        h.update(p.name.encode("utf-8"))
        h.update(b"\0")
        h.update(p.read_bytes())
        h.update(b"\0")
    return h.hexdigest()


def git_head(repo: Path) -> str:
    try:
        return subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=repo, stderr=subprocess.DEVNULL
        ).decode().strip()
    except (subprocess.SubprocessError, OSError):
        return "unknown"


SYNTHETIC_TOKEN_MAP = {
    "{{SYNTH_STRIPE_KEY}}": "sk_" + "live_" + "51FakeStripeKey9876543210ABC",
    "{{SYNTH_SLACK_TOKEN}}": "xox" + "b-" + "123456789012-123456789012-FakeSlackTokenXYZ",
}


def expand_synthetic_tokens(obj):
    """Expand runtime-only synthetic token placeholders recursively."""
    if isinstance(obj, str):
        for placeholder, value in SYNTHETIC_TOKEN_MAP.items():
            if placeholder in obj:
                obj = obj.replace(placeholder, value)
        return obj
    if isinstance(obj, list):
        return [expand_synthetic_tokens(item) for item in obj]
    if isinstance(obj, dict):
        return {k: expand_synthetic_tokens(v) for k, v in obj.items()}
    return obj


def load_cases(paths: list[Path]) -> list[dict]:
    rows = []
    for path in paths:
        with path.open(encoding="utf-8") as stream:
            for line in stream:
                line = line.strip()
                if line:
                    rows.append(expand_synthetic_tokens(json.loads(line)))
    return rows


def run_emacs_evaluator(
    emacs_bin: str, source_dir: Path, fixtures_path: Path, log_path: Path
) -> list[dict]:
    out_jsonl = log_path.with_suffix(".raw.jsonl")
    env = {
        **os.environ,
        "ELLAMA_EVAL_FIXTURES": str(fixtures_path),
        "ELLAMA_EVAL_OUTPUT": str(out_jsonl),
    }
    cmd = [
        emacs_bin,
        "-Q",
        "-batch",
        "--eval",
        "(setq load-prefer-newer t)",
        "-L",
        str(source_dir),
        "-l",
        str(EVAL_DIR / "evaluate.el"),
    ]
    proc = subprocess.run(
        cmd,
        cwd=source_dir,
        env=env,
        capture_output=True,
        text=True,
        encoding="utf-8",
        errors="replace",
        check=False,
    )
    log_path.write_text(proc.stderr, encoding="utf-8")
    if proc.returncode != 0:
        raise RuntimeError(
            f"Emacs evaluator exited with code {proc.returncode}.\n"
            f"Stderr:\n{proc.stderr}"
        )
    results = []
    for line in out_jsonl.read_text(encoding="utf-8").splitlines():
        line = line.strip()
        if line:
            results.append(json.loads(line))
    return results


def summarize(records: list[dict]) -> dict:
    by_group: dict[str, dict] = {}
    by_category: dict[str, dict] = {}
    by_mutation: dict[str, dict] = {}
    by_entity_type: dict[str, dict] = {}
    error_counts: Counter[str] = Counter()
    error_map: Counter[str] = Counter()

    grouped: dict[str, list[dict]] = defaultdict(list)
    categorized: dict[str, list[dict]] = defaultdict(list)
    mutated: dict[str, list[dict]] = defaultdict(list)
    by_etype: dict[str, list[dict]] = defaultdict(list)

    for rec in records:
        grouped[rec["group"]].append(rec)
        categorized[rec["category"]].append(rec)
        mutated[rec.get("mutation", "curated")].append(rec)
        if rec["group"] == "blocker":
            for et in rec.get("entity_types", []):
                by_etype[et].append(rec)
        for cls in rec["error_classes"]:
            error_counts[cls] += 1
            if not rec["gate_ok"]:
                ets = ",".join(rec.get("entity_types") or ["none"])
                coord = f"{ets} x {rec['direction']} x {rec.get('mutation', 'curated')} x {cls}"
                error_map[coord] += 1

    for group, items in sorted(grouped.items()):
        by_group[group] = {
            "cases": len(items),
            "gate_passed": sum(1 for r in items if r["gate_ok"]),
            "raw_ok": sum(1 for r in items if r["ok"]),
            "failed_ids": [r["id"] for r in items if not r["gate_ok"]],
        }

    for cat, items in sorted(categorized.items()):
        by_category[cat] = {
            "cases": len(items),
            "gate_passed": sum(1 for r in items if r["gate_ok"]),
            "failed_ids": [r["id"] for r in items if not r["gate_ok"]],
        }

    for mut, items in sorted(mutated.items()):
        by_mutation[mut] = {
            "cases": len(items),
            "gate_passed": sum(1 for r in items if r["gate_ok"]),
            "failed_ids": [r["id"] for r in items if not r["gate_ok"]],
        }

    for et, items in sorted(by_etype.items()):
        passed = sum(1 for r in items if r["ok"])
        by_entity_type[et] = {
            "cases": len(items),
            "passed": passed,
            "recall": round(passed / len(items), 4) if items else 1.0,
        }

    blockers = grouped.get("blocker", [])
    cleans = grouped.get("clean", [])
    doc_pass_rate = (
        round(sum(1 for r in blockers if r["ok"]) / len(blockers), 4) if blockers else 1.0
    )
    clean_pres_rate = (
        round(sum(1 for r in cleans if r["ok"]) / len(cleans), 4) if cleans else 1.0
    )

    gate_passed = sum(1 for r in records if r["gate_ok"])
    return {
        "total_cases": len(records),
        "gate_passed": gate_passed,
        "gate_failed": len(records) - gate_passed,
        "blocker_document_pass_rate": doc_pass_rate,
        "clean_preservation_rate": clean_pres_rate,
        "by_group": by_group,
        "by_category": by_category,
        "by_mutation": by_mutation,
        "by_entity_type": by_entity_type,
        "error_class_counts": dict(sorted(error_counts.items())),
        "error_map": dict(sorted(error_map.items())),
        "failures": [r for r in records if not r["gate_ok"]],
    }


def print_summary(suite: str, summary: dict) -> None:
    status = "PASS" if summary["gate_failed"] == 0 else "FAIL"
    print(f"\n=== Ellama DLP Invariant Evaluation (suite={suite}, metrics v{METRICS_VERSION}) ===")
    print(
        f"GATE_RESULT suite={suite} status={status} "
        f"passed={summary['gate_passed']}/{summary['total_cases']} "
        f"blocker_doc_pass={summary['blocker_document_pass_rate']:.4f} "
        f"clean_preservation={summary['clean_preservation_rate']:.4f} "
        f"audit_leaks={summary['error_class_counts'].get('audit_leak', 0)} "
        f"format_corruptions={summary['error_class_counts'].get('format_corruption', 0)}"
    )
    print("\nBy group:")
    print("| Group | Cases | Gate Passed | Raw Clean/Redacted |")
    print("| --- | ---: | ---: | ---: |")
    for group, stats in summary["by_group"].items():
        print(
            f"| `{group}` | {stats['cases']} | {stats['gate_passed']} | {stats['raw_ok']} |"
        )

    print("\nBy category:")
    print("| Category | Cases | Gate Passed |")
    print("| --- | ---: | ---: |")
    for cat, stats in summary["by_category"].items():
        print(f"| `{cat}` | {stats['cases']} | {stats['gate_passed']} |")

    if summary["by_entity_type"]:
        print("\nBlocker entity-type recall:")
        print("| Entity Type | Cases | Passed | Recall |")
        print("| --- | ---: | ---: | ---: |")
        for et, stats in summary["by_entity_type"].items():
            print(
                f"| `{et}` | {stats['cases']} | {stats['passed']} | {stats['recall']:.2%} |"
            )

    if summary["failures"]:
        print("\nGate failures:")
        for fail in summary["failures"][:25]:
            print(
                f"  - {fail['id']} ({fail['group']}/{fail['category']}/{fail.get('mutation')}): "
                f"classes={fail['error_classes']} details={fail['errors']}"
            )
        if len(summary["failures"]) > 25:
            print(f"  ... and {len(summary['failures']) - 25} more failures")
    else:
        print("\nAll gate invariants passed (including strict known-gap/XPASS checks).")


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--suite",
        choices=("gate", "blockers", "regressions", "benchmark"),
        default="gate",
        help="Suite: gate (blockers+regressions), blockers, regressions, or benchmark (Stage 2)",
    )
    parser.add_argument(
        "--seed",
        type=int,
        default=generate.DEFAULT_SEED,
        help="Deterministic seed when --suite benchmark is used",
    )
    parser.add_argument("--emacs", default="emacs", help="Emacs executable")
    parser.add_argument(
        "--source", type=Path, default=REPO, help="Path to Ellama source directory"
    )
    parser.add_argument(
        "--cases",
        type=Path,
        default=None,
        help="Explicit JSONL cases path (overrides --suite default)",
    )
    parser.add_argument(
        "--output",
        type=Path,
        default=None,
        help="Path to write JSON evaluation report (HTML & JSONL sidecars written alongside)",
    )
    parser.add_argument(
        "--skip-self-test",
        action="store_true",
        help="Skip running oracle, comparator, and report self-tests",
    )
    args = parser.parse_args()

    if not args.skip_self_test:
        for mod in (test_oracle, test_compare, test_report):
            rc = mod.main()
            if rc != 0:
                print(f"Self-test {mod.__name__} failed; aborting.", file=sys.stderr)
                return rc

    results_dir = EVAL_DIR / "results"
    results_dir.mkdir(parents=True, exist_ok=True)
    os.chmod(results_dir, 0o700)

    if args.cases is not None:
        source_paths = [args.cases]
    elif args.suite == "benchmark":
        bench_path = results_dir / f"benchmark-seed-{args.seed}.jsonl"
        gen_cases = generate.generate_benchmark(seed=args.seed)
        with bench_path.open("w", encoding="utf-8") as stream:
            for item in gen_cases:
                stream.write(json.dumps(item, ensure_ascii=False) + "\n")
        os.chmod(bench_path, 0o600)
        source_paths = [bench_path]
    elif args.suite == "blockers":
        source_paths = [EVAL_DIR / "cases.jsonl"]
    elif args.suite == "regressions":
        source_paths = [EVAL_DIR / "regressions.jsonl"]
    else:
        source_paths = [EVAL_DIR / "cases.jsonl", EVAL_DIR / "regressions.jsonl"]

    output_path = args.output or (results_dir / f"{args.suite}-latest.json")
    output_path.parent.mkdir(parents=True, exist_ok=True)
    log_path = output_path.with_suffix(".emacs.log")

    cases = load_cases(source_paths)
    expanded_path = results_dir / f"{args.suite}-expanded.jsonl"
    with expanded_path.open("w", encoding="utf-8") as stream:
        for item in cases:
            stream.write(json.dumps(item, ensure_ascii=False) + "\n")
    os.chmod(expanded_path, 0o600)

    raw_results = run_emacs_evaluator(
        args.emacs, args.source.resolve(), expanded_path, log_path
    )
    if [r.get("id") for r in raw_results] != [c.get("id") for c in cases]:
        raise RuntimeError("Evaluator output IDs do not match input cases order")

    records = [evaluate_case(c, r) for c, r in zip(cases, raw_results)]
    summary = summarize(records)
    report = {
        "metadata": {
            "suite": args.suite,
            "seed": args.seed if args.suite == "benchmark" else None,
            "metrics_version": METRICS_VERSION,
            "generator_version": generate.GENERATOR_VERSION if args.suite == "benchmark" else None,
            "source_commit": git_head(args.source.resolve()),
            "ellama_tools_dlp_sha256": sha256(args.source.resolve() / "ellama-tools-dlp.el"),
            "cases_sha256": sha256_files(source_paths),
            "oracle_sha256": sha256(EVAL_DIR / "oracle.py"),
            "evaluator_sha256": sha256(EVAL_DIR / "evaluate.el"),
            "report_sha256": sha256(EVAL_DIR / "report.py"),
        },
        "summary": summary,
        "records": records,
    }
    bundle = report_mod.write_report_bundle(report, output_path)
    print_summary(args.suite, summary)
    print(
        f"\nArtifacts (mode 0600): json={bundle['json']} "
        f"cases={bundle['cases_jsonl']} html={bundle['html']}"
    )
    return 0 if summary["gate_failed"] == 0 else 1


if __name__ == "__main__":
    raise SystemExit(main())
