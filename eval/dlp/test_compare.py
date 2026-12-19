#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Self-tests for paired baseline/candidate comparison (compare.py)."""

from __future__ import annotations

import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

from compare import compare_reports  # noqa: E402


CHECKS: list[tuple[str, bool]] = []


def check(name: str, condition: bool) -> None:
    CHECKS.append((name, bool(condition)))
    mark = "OK" if condition else "FAIL"
    print(f"  [{mark}] {name}")


def _report(records: list[dict], cases_sha: str = "abc", version: str = "2.0") -> dict:
    passed = sum(1 for r in records if r["gate_ok"])
    return {
        "metadata": {
            "metrics_version": version,
            "cases_sha256": cases_sha,
        },
        "summary": {
            "total_cases": len(records),
            "gate_passed": passed,
            "by_category": {},
        },
        "records": records,
    }


def main() -> int:
    print("Running DLP paired-comparison self-tests...")
    base = _report([
        {"id": "c1", "group": "blocker", "gate_ok": True, "error_classes": []},
        {"id": "c2", "group": "blocker", "gate_ok": False, "error_classes": ["missed_entity"]},
        {"id": "g1", "group": "known_gap", "gate_ok": True, "error_classes": ["missed_entity"]},
    ])

    # 1. Mismatched dataset hash -> exit 2.
    mismatch_hash = compare_reports(base, _report(base["records"], cases_sha="xyz"))
    check("dataset hash mismatch returns exit 2", mismatch_hash["exit_code"] == 2)

    # 2. Mismatched metrics version -> exit 2.
    mismatch_ver = compare_reports(base, _report(base["records"], version="1.0"))
    check("metrics version mismatch returns exit 2", mismatch_ver["exit_code"] == 2)

    # 3. Clean improvement -> exit 0, c2 in fixed.
    improved = _report([
        {"id": "c1", "group": "blocker", "gate_ok": True, "error_classes": []},
        {"id": "c2", "group": "blocker", "gate_ok": True, "error_classes": []},
        {"id": "g1", "group": "known_gap", "gate_ok": True, "error_classes": ["missed_entity"]},
    ])
    res_imp = compare_reports(base, improved)
    check("clean fix returns exit 0", res_imp["exit_code"] == 0 and res_imp["fixed"] == ["c2"])

    # 4. Regression -> exit 1.
    regressed = _report([
        {"id": "c1", "group": "blocker", "gate_ok": False, "error_classes": ["over_redaction"]},
        {"id": "c2", "group": "blocker", "gate_ok": True, "error_classes": []},
        {"id": "g1", "group": "known_gap", "gate_ok": True, "error_classes": ["missed_entity"]},
    ])
    res_reg = compare_reports(base, regressed)
    check("regression returns exit 1", res_reg["exit_code"] == 1 and len(res_reg["regressions"]) == 1)

    # 5. Stale XPASS -> exit 1.
    xpass = _report([
        {"id": "c1", "group": "blocker", "gate_ok": True, "error_classes": []},
        {"id": "c2", "group": "blocker", "gate_ok": False, "error_classes": ["missed_entity"]},
        {"id": "g1", "group": "known_gap", "gate_ok": False, "error_classes": ["xpass"]},
    ])
    res_xp = compare_reports(base, xpass)
    check("stale XPASS returns exit 1", res_xp["exit_code"] == 1 and res_xp["xpass"] == ["g1"])

    passed = sum(1 for _, ok in CHECKS if ok)
    print(f"Compare self-test summary: {passed}/{len(CHECKS)} passed")
    return 0 if passed == len(CHECKS) else 1


if __name__ == "__main__":
    raise SystemExit(main())
