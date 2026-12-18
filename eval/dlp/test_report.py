#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Self-tests for Stage-3 DLP error-map & HTML heatmap report generation."""

from __future__ import annotations

import os
import stat
import sys
import tempfile
from pathlib import Path

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

from report import build_heatmap, render_html_report, write_report_bundle  # noqa: E402


CHECKS: list[tuple[str, bool]] = []


def check(name: str, condition: bool) -> None:
    CHECKS.append((name, bool(condition)))
    mark = "OK" if condition else "FAIL"
    print(f"  [{mark}] {name}")


def main() -> int:
    print("Running DLP report/heatmap self-tests...")
    sample_records = [
        {
            "id": "case-pass-1",
            "group": "blocker",
            "category": "pii",
            "mutation": "clean_format",
            "direction": "output",
            "entity_types": ["iban"],
            "actual_action": "redact",
            "findings": ["pii-iban"],
            "ok": True,
            "gate_ok": True,
            "error_classes": [],
        },
        {
            "id": "case-fail-<script>",
            "group": "blocker",
            "category": "pii",
            "mutation": "zero_width",
            "direction": "output",
            "entity_types": ["iban"],
            "actual_action": "allow",
            "findings": [],
            "ok": False,
            "gate_ok": False,
            "error_classes": ["missed_entity"],
        },
        {
            "id": "case-xfail-1",
            "group": "known_gap",
            "category": "unstructured_pii",
            "mutation": "unlabeled_prose",
            "direction": "output",
            "entity_types": ["person_name"],
            "actual_action": "allow",
            "findings": [],
            "ok": False,
            "gate_ok": True,
            "error_classes": ["missed_entity"],
        },
        {
            "id": "case-xpass-1",
            "group": "known_gap",
            "category": "encoded_bypass",
            "mutation": "base64",
            "direction": "output",
            "entity_types": ["encoded_aws_key"],
            "actual_action": "redact",
            "findings": ["secret-aws-access-key"],
            "ok": True,
            "gate_ok": False,
            "error_classes": ["xpass"],
        },
    ]
    sample_report = {
        "metadata": {
            "suite": "gate",
            "metrics_version": "3.0",
            "source_commit": "abcdef1234567890",
            "cases_sha256": "0123456789abcdef",
        },
        "summary": {
            "total_cases": 4,
            "gate_passed": 2,
            "blocker_document_pass_rate": 0.5,
            "clean_preservation_rate": 1.0,
            "error_class_counts": {"missed_entity": 2, "xpass": 1},
            "error_map": {"iban x output x zero_width x missed_entity": 1},
        },
        "records": sample_records,
    }

    hm = build_heatmap(sample_records)
    check("heatmap tracks expected rows", set(hm["rows"]) == {"iban", "person_name", "encoded_aws_key"})
    check("heatmap aggregates pass cell", hm["matrix"]["iban"]["output/clean_format"]["gate_passed"] == 1)
    check("heatmap flags fail cell", hm["matrix"]["iban"]["output/zero_width"]["failed_ids"] == ["case-fail-<script>"])
    check("heatmap marks known_gap xfail", hm["matrix"]["person_name"]["output/unlabeled_prose"]["xfail"] == 1)

    html_doc = render_html_report(sample_report)
    check("HTML escapes script tags", "<script>" not in html_doc and "&lt;script&gt;" in html_doc)
    check("HTML renders XFAIL and XPASS badges", "<strong>XFAIL</strong>" in html_doc and "<strong>XPASS</strong>" in html_doc)
    check("HTML renders error-map coordinate", "iban x output x zero_width x missed_entity" in html_doc)

    with tempfile.TemporaryDirectory(prefix="ellama-dlp-report-") as tmp:
        out_dir = Path(tmp) / "nested"
        bundle = write_report_bundle(sample_report, out_dir / "gate.json")
        dir_mode = stat.S_IMODE(os.stat(out_dir).st_mode)
        check("report directory uses 0700 mode", dir_mode == 0o700)
        for key, path in bundle.items():
            file_mode = stat.S_IMODE(os.stat(path).st_mode)
            check(f"{key} file uses 0600 mode", file_mode == 0o600)

    passed = sum(1 for _, ok in CHECKS if ok)
    print(f"Report self-test summary: {passed}/{len(CHECKS)} passed")
    return 0 if passed == len(CHECKS) else 1


if __name__ == "__main__":
    raise SystemExit(main())
