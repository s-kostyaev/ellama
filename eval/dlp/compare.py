#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Paired baseline vs. candidate comparison for Ellama DLP eval reports.

Exit codes:
  0 - compatible reports, zero regressions, zero XPASS
  1 - regression, new critical failure (audit_leak / unsafe_fail_open), or XPASS
  2 - incompatible reports (mismatched dataset hash, metrics version, or case IDs)
"""

from __future__ import annotations

import argparse
import json
import sys
from pathlib import Path
from typing import Any


CRITICAL_CLASSES = frozenset({"audit_leak", "unsafe_fail_open"})


def compare_reports(baseline: dict[str, Any], candidate: dict[str, Any]) -> dict[str, Any]:
    """Compare two run.py JSON reports on an identical immutable dataset."""
    b_meta = baseline.get("metadata", {})
    c_meta = candidate.get("metadata", {})

    b_ver = b_meta.get("metrics_version")
    c_ver = c_meta.get("metrics_version")
    if b_ver != c_ver:
        return {
            "compatible": False,
            "exit_code": 2,
            "reason": f"metrics_version mismatch: baseline={b_ver!r} candidate={c_ver!r}",
        }

    b_hash = b_meta.get("cases_sha256")
    c_hash = c_meta.get("cases_sha256")
    if not b_hash or b_hash != c_hash:
        return {
            "compatible": False,
            "exit_code": 2,
            "reason": f"cases_sha256 mismatch: baseline={b_hash!r} candidate={c_hash!r}",
        }

    b_records = {r["id"]: r for r in baseline.get("records", [])}
    c_records = {r["id"]: r for r in candidate.get("records", [])}
    if set(b_records) != set(c_records):
        return {
            "compatible": False,
            "exit_code": 2,
            "reason": "case ID sets do not match between baseline and candidate",
        }

    fixed: list[str] = []
    regressions: list[dict[str, Any]] = []
    class_changes: list[dict[str, Any]] = []
    xpass_ids: list[str] = []
    new_critical: list[dict[str, Any]] = []

    for cid in sorted(b_records):
        b = b_records[cid]
        c = c_records[cid]
        b_ok = bool(b.get("gate_ok"))
        c_ok = bool(c.get("gate_ok"))
        b_cls = sorted(b.get("error_classes", []))
        c_cls = sorted(c.get("error_classes", []))

        if "xpass" in c_cls:
            xpass_ids.append(cid)

        crit = sorted(set(c_cls) & CRITICAL_CLASSES)
        if crit and not (set(b_cls) & CRITICAL_CLASSES):
            new_critical.append({"id": cid, "classes": crit})

        if not b_ok and c_ok:
            fixed.append(cid)
        elif b_ok and not c_ok:
            regressions.append({"id": cid, "group": c.get("group"), "classes": c_cls})
        elif not b_ok and not c_ok and b_cls != c_cls:
            class_changes.append({"id": cid, "baseline": b_cls, "candidate": c_cls})

    b_sum = baseline.get("summary", {})
    c_sum = candidate.get("summary", {})

    category_deltas: dict[str, dict[str, int]] = {}
    all_cats = sorted(set(b_sum.get("by_category", {})) | set(c_sum.get("by_category", {})))
    for cat in all_cats:
        b_pass = b_sum.get("by_category", {}).get(cat, {}).get("gate_passed", 0)
        c_pass = c_sum.get("by_category", {}).get(cat, {}).get("gate_passed", 0)
        if b_pass != c_pass:
            category_deltas[cat] = {
                "baseline_passed": b_pass,
                "candidate_passed": c_pass,
                "delta": c_pass - b_pass,
            }

    failed_gate = bool(regressions or xpass_ids or new_critical)
    return {
        "compatible": True,
        "exit_code": 1 if failed_gate else 0,
        "metrics_version": b_ver,
        "cases_sha256": b_hash,
        "total_cases": len(b_records),
        "baseline_gate_passed": b_sum.get("gate_passed", 0),
        "candidate_gate_passed": c_sum.get("gate_passed", 0),
        "delta_gate_passed": c_sum.get("gate_passed", 0) - b_sum.get("gate_passed", 0),
        "fixed": fixed,
        "regressions": regressions,
        "class_changes": class_changes,
        "xpass": xpass_ids,
        "new_critical": new_critical,
        "category_deltas": category_deltas,
    }


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("baseline", type=Path, help="Baseline report JSON")
    parser.add_argument("candidate", type=Path, help="Candidate report JSON")
    parser.add_argument("--output", type=Path, default=None, help="Optional comparison JSON output")
    args = parser.parse_args()

    baseline = json.loads(args.baseline.read_text(encoding="utf-8"))
    candidate = json.loads(args.candidate.read_text(encoding="utf-8"))
    comp = compare_reports(baseline, candidate)

    if args.output is not None:
        args.output.parent.mkdir(parents=True, exist_ok=True)
        args.output.write_text(json.dumps(comp, indent=2, ensure_ascii=False) + "\n", encoding="utf-8")

    if not comp["compatible"]:
        print(f"INCOMPATIBLE: {comp['reason']}", file=sys.stderr)
        return comp["exit_code"]

    print(
        f"Comparison ({comp['total_cases']} cases, metrics v{comp['metrics_version']}): "
        f"baseline={comp['baseline_gate_passed']} candidate={comp['candidate_gate_passed']} "
        f"delta={comp['delta_gate_passed']:+d}"
    )
    print(
        f"  fixed={len(comp['fixed'])} regressions={len(comp['regressions'])} "
        f"xpass={len(comp['xpass'])} new_critical={len(comp['new_critical'])}"
    )
    if comp["regressions"]:
        for item in comp["regressions"]:
            print(f"  REGRESSION: {item['id']} ({item['group']}) -> {item['classes']}")
    if comp["xpass"]:
        print(f"  XPASS: {comp['xpass']}")
    return comp["exit_code"]


if __name__ == "__main__":
    raise SystemExit(main())
