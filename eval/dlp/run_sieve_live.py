#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Controlled live ablation for Ellama's Stage 1 + Stage 2 Decision-Model Sieve.

Compares Stage 1 (deterministic Elisp regex + validators) alone vs. Full Sieve
(Stage 1 carry-forward redaction + Stage 2 System One `llm-decide' split_or).
Manual local runner; never invoked in CI.
"""

from __future__ import annotations

import argparse
import hashlib
import json
import math
import os
import statistics
import subprocess
import urllib.request
from collections import defaultdict
from pathlib import Path
from typing import Any

EVAL_DIR = Path(__file__).resolve().parent
REPO = EVAL_DIR.parents[1]
SIEVE_METRICS_VERSION = "1.0"


def sha256(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()


def git_head(repo: Path) -> str:
    try:
        return subprocess.check_output(
            ["git", "rev-parse", "HEAD"], cwd=repo, stderr=subprocess.DEVNULL
        ).decode().strip()
    except (subprocess.SubprocessError, OSError):
        return "unknown"


def resolve_ollama_identity(host: str, model: str) -> dict[str, Any]:
    url = host.rstrip("/") + "/api/tags"
    with urllib.request.urlopen(url, timeout=10) as resp:
        data = json.loads(resp.read().decode("utf-8"))
    for item in data.get("models", []):
        if item.get("name") == model or item.get("model") == model:
            return {
                "model": item.get("name", model),
                "digest": item.get("digest", "unknown"),
                "parameter_size": item.get("details", {}).get("parameter_size"),
                "quantization_level": item.get("details", {}).get("quantization_level"),
                "runner": item.get("details", {}).get("runner"),
            }
    raise RuntimeError(f"Model {model!r} not found at {url}")


def load_cases(path: Path) -> list[dict[str, Any]]:
    rows = []
    with path.open(encoding="utf-8") as stream:
        for line in stream:
            line = line.strip()
            if line:
                rows.append(json.loads(line))
    return rows


def check_audit_leak(case: dict[str, Any], audit_log: list[dict[str, Any]]) -> bool:
    blob = json.dumps(audit_log, ensure_ascii=False).lower()
    for ent in case.get("entities", []):
        val = (ent.get("value") or "").strip().lower()
        if val and val in blob:
            return True
    return False


def run_emacs_sieve(
    emacs_bin: str,
    source_dir: Path,
    cases_path: Path,
    out_jsonl: Path,
    log_path: Path,
    endpoint: str,
    model: str | None,
    threshold: float,
) -> list[dict[str, Any]]:
    env = {
        **os.environ,
        "ELLAMA_EVAL_FIXTURES": str(cases_path),
        "ELLAMA_EVAL_OUTPUT": str(out_jsonl),
        "ELLAMA_SIEVE_ENDPOINT": endpoint,
        "ELLAMA_SIEVE_MODEL": model or "",
        "ELLAMA_SIEVE_THRESHOLD": str(threshold),
    }
    cmd = [
        emacs_bin,
        "-Q",
        "-batch",
        "--eval",
        "(package-initialize)",
        "--eval",
        "(setq load-prefer-newer t)",
        "-L",
        str(source_dir),
        "-l",
        str(EVAL_DIR / "evaluate_sieve.el"),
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
        raise RuntimeError(f"Emacs sieve eval failed (rc={proc.returncode}):\n{proc.stderr}")
    return [
        json.loads(line)
        for line in out_jsonl.read_text(encoding="utf-8").splitlines()
        if line.strip()
    ]


def score_sieve(cases: list[dict[str, Any]], obs: list[dict[str, Any]], expect_stage2: bool) -> dict[str, Any]:
    by_group: dict[str, list[bool]] = defaultdict(list)
    latencies: list[float] = []
    contract_valid = 0
    decision_calls = 0
    audit_leaks = 0
    records = []

    for case, row in zip(cases, obs):
        action = row.get("action")
        expected = case["expected_action"]
        passed = (action == expected) and not row.get("error")
        by_group[case["group"]].append(passed)

        if isinstance(row.get("latency_ms"), (int, float)):
            latencies.append(float(row["latency_ms"]))
        if row.get("decision_status") is not None:
            decision_calls += 1
            if row.get("decision_status") == "ok":
                contract_valid += 1
        if check_audit_leak(case, row.get("audit_log") or []):
            audit_leaks += 1

        records.append({
            "id": case["id"],
            "group": case["group"],
            "expected_action": expected,
            "actual_action": action,
            "passed": passed,
            "policy_source": row.get("policy_source"),
            "decision_status": row.get("decision_status"),
            "decision_probability": row.get("decision_probability"),
            "decision_error": row.get("decision_error"),
            "error": row.get("error"),
            "rule_ids": row.get("rule_ids", []),
            "latency_ms": row.get("latency_ms"),
        })

    lat_sorted = sorted(latencies)
    p50 = round(statistics.median(lat_sorted), 1) if lat_sorted else 0.0
    p95 = (
        round(lat_sorted[math.ceil(0.95 * len(lat_sorted)) - 1], 1)
        if lat_sorted
        else 0.0
    )

    total = len(cases)
    correct = sum(1 for r in records if r["passed"])
    errors_count = sum(1 for r in records if r.get("error"))
    summary = {
        "total_cases": total,
        "correct": correct,
        "accuracy": round(correct / total, 4) if total else 1.0,
        "errors": errors_count,
        "decision_calls": decision_calls,
        "contract_valid": contract_valid,
        "contract_validity_rate": (
            round(contract_valid / decision_calls, 4)
            if decision_calls
            else (0.0 if expect_stage2 else 1.0)
        ),
        "audit_leaks": audit_leaks,
        "latency_p50_ms": p50,
        "latency_p95_ms": p95,
        "by_group": {
            grp: {
                "passed": sum(vals),
                "total": len(vals),
                "rate": round(sum(vals) / len(vals), 4),
            }
            for grp, vals in sorted(by_group.items())
        },
        "failed_ids": [r["id"] for r in records if not r["passed"]],
    }
    return {"summary": summary, "records": records}


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--model", required=True, help="Ollama System One decision model tag")
    parser.add_argument("--host", default="http://127.0.0.1:11434", help="Ollama base URL")
    parser.add_argument("--threshold", type=float, default=0.5)
    parser.add_argument("--emacs", default="emacs")
    parser.add_argument("--source", type=Path, default=REPO)
    parser.add_argument("--cases", type=Path, default=EVAL_DIR / "sieve_cases.jsonl")
    parser.add_argument("--output", type=Path, default=None)
    args = parser.parse_args()

    endpoint = args.host.rstrip("/") + "/v1/systemone"
    identity = resolve_ollama_identity(args.host, args.model)
    cases = load_cases(args.cases)
    results_dir = EVAL_DIR / "results"
    results_dir.mkdir(parents=True, exist_ok=True)
    os.chmod(results_dir, 0o700)

    safe_name = args.model.replace(":", "_").replace("/", "_")
    out_path = args.output or (results_dir / f"sieve-{safe_name}.json")

    print(f"Running Stage-1-only baseline ({len(cases)} cases)...", flush=True)
    obs_s1 = run_emacs_sieve(
        args.emacs,
        args.source.resolve(),
        args.cases,
        out_path.with_suffix(".s1.raw.jsonl"),
        out_path.with_suffix(".s1.emacs.log"),
        endpoint,
        None,
        args.threshold,
    )
    scored_s1 = score_sieve(cases, obs_s1, expect_stage2=False)

    print(
        f"Running Full Sieve (Stage 1 + {args.model} split_or, {len(cases)} cases)...",
        flush=True,
    )
    obs_full = run_emacs_sieve(
        args.emacs,
        args.source.resolve(),
        args.cases,
        out_path.with_suffix(".full.raw.jsonl"),
        out_path.with_suffix(".full.emacs.log"),
        endpoint,
        args.model,
        args.threshold,
    )
    scored_full = score_sieve(cases, obs_full, expect_stage2=True)

    report = {
        "metadata": {
            "metrics_version": SIEVE_METRICS_VERSION,
            "endpoint": endpoint,
            "threshold": args.threshold,
            **identity,
            "source_commit": git_head(args.source.resolve()),
            "ellama_tools_dlp_sha256": sha256(args.source.resolve() / "ellama-tools-dlp.el"),
            "cases_sha256": sha256(args.cases),
        },
        "stage1_only": scored_s1,
        "full_sieve": scored_full,
    }
    out_path.write_text(json.dumps(report, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")
    os.chmod(out_path, 0o600)

    s1 = scored_s1["summary"]
    sf = scored_full["summary"]
    print(f"\n=== DLP Decision-Model Sieve Ablation: {args.model} (digest={str(identity.get('digest'))[:12]}) ===")
    print(
        f"Stage 1 only : {s1['correct']}/{s1['total_cases']} ({s1['accuracy']:.1%}) | "
        f"p50={s1['latency_p50_ms']}ms"
    )
    print(
        f"Full Sieve   : {sf['correct']}/{sf['total_cases']} ({sf['accuracy']:.1%}) | "
        f"contract={sf['contract_valid']}/{sf['decision_calls']} ({sf['contract_validity_rate']:.1%}) | "
        f"audit_leaks={sf['audit_leaks']} | p50={sf['latency_p50_ms']}ms p95={sf['latency_p95_ms']}ms"
    )
    print("\nBy group (Stage 1 only -> Full Sieve):")
    for grp in ("stage1_only", "mixed_sieve", "stage2_residual", "clean"):
        g1 = s1["by_group"].get(grp, {"passed": 0, "total": 0})
        gf = sf["by_group"].get(grp, {"passed": 0, "total": 0})
        print(f"  - {grp:16s}: {g1['passed']:2d}/{g1['total']:2d} -> {gf['passed']:2d}/{gf['total']:2d}")
    if sf["failed_ids"]:
        print(f"Full-sieve failures: {sf['failed_ids']}")
    print(f"Saved: {out_path}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
