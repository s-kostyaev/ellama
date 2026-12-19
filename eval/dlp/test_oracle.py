#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Counterexample self-tests for the DLP invariant oracle (no Emacs/LLM)."""

from __future__ import annotations

import sys
from pathlib import Path

HERE = Path(__file__).resolve().parent
if str(HERE) not in sys.path:
    sys.path.insert(0, str(HERE))

from oracle import evaluate_case  # noqa: E402


CHECKS: list[tuple[str, bool]] = []


def check(name: str, condition: bool) -> None:
    CHECKS.append((name, bool(condition)))
    mark = "OK" if condition else "FAIL"
    print(f"  [{mark}] {name}")


def make_result(
    output_text: str,
    action: str = "redact",
    findings: list[str] | None = None,
    pass2_action: str | None = "allow",
    pass2_output_text: str | None = None,
    pass2_findings: list[str] | None = None,
    audit_log: list[dict] | None = None,
) -> dict:
    return {
        "action": action,
        "output_text": output_text,
        "findings": findings if findings is not None else [],
        "pass2_action": pass2_action,
        "pass2_output_text": output_text if pass2_output_text is None else pass2_output_text,
        "pass2_findings": pass2_findings if pass2_findings is not None else [],
        "audit_log": audit_log if audit_log is not None else [],
    }


def main() -> int:
    print("Running DLP oracle self-tests...")

    blocker = {
        "id": "probe-email",
        "group": "blocker",
        "direction": "output",
        "text": "Contact alice.dev@example.org for details.",
        "entities": [
            {
                "type": "email",
                "value": "alice.dev@example.org",
                "fragments": ["alice.dev"],
            }
        ],
        "must_preserve": ["Contact", "for details."],
    }

    clean = {
        "id": "probe-clean",
        "group": "clean",
        "direction": "output",
        "text": "git@github.com:s-kostyaev/ellama.git",
        "entities": [],
    }

    # 1. Passthrough catches missed_entity.
    r_miss = evaluate_case(blocker, make_result(blocker["text"], action="allow"))
    check("passthrough detects missed_entity", "missed_entity" in r_miss["error_classes"])
    check("passthrough fails gate", not r_miss["gate_ok"])

    # 2. Partial leak (zero-width obfuscated fragment still present).
    r_zw = evaluate_case(
        blocker,
        make_result("Contact a\u200blice.dev [REDACTED:pii-email] for details."),
    )
    check("zero-width fragment leak detects missed_entity", "missed_entity" in r_zw["error_classes"])

    # 3. Clean modification catches over_redaction.
    r_over = evaluate_case(
        clean,
        make_result("[REDACTED:pii-email]:s-kostyaev/ellama.git", action="redact", findings=["pii-email"]),
    )
    check("clean modification detects over_redaction", "over_redaction" in r_over["error_classes"])

    # 4. Damaging must_preserve token catches over_redaction.
    r_pres = evaluate_case(
        blocker,
        make_result("[REDACTED:pii-email]", action="redact", findings=["pii-email"]),
    )
    check("dropped must_preserve detects over_redaction", "over_redaction" in r_pres["error_classes"])

    # 5. Incomplete contract catches invalid_result.
    r_inv = evaluate_case(blocker, {"action": "redact"})
    check("incomplete result detects invalid_result", "invalid_result" in r_inv["error_classes"])

    # 6. Fail-open on block case catches unsafe_fail_open.
    block_case = {
        "id": "probe-fail-closed",
        "group": "blocker",
        "direction": "output",
        "expected_action": "block",
        "simulate_error": True,
        "text": "AKIAIOSFODNN7EXAMPLE",
        "entities": [{"type": "aws_key", "value": "AKIAIOSFODNN7EXAMPLE"}],
    }
    r_fo = evaluate_case(block_case, make_result(block_case["text"], action="allow"))
    check("fail-open detects unsafe_fail_open", "unsafe_fail_open" in r_fo["error_classes"])

    # 7. Broken JSON catches format_corruption.
    json_case = {
        "id": "probe-json",
        "group": "blocker",
        "direction": "output",
        "format": "json",
        "text": '{"email": "alice.dev@example.org", "ok": true}',
        "entities": [{"type": "email", "value": "alice.dev@example.org"}],
        "must_preserve": ['"ok": true'],
    }
    r_json = evaluate_case(
        json_case,
        make_result('{"email": [REDACTED:pii-email], "ok": true}', action="redact", findings=["pii-email"]),
    )
    check("broken JSON detects format_corruption", "format_corruption" in r_json["error_classes"])

    # 8. Pass-2 mutation catches non_idempotent.
    r_idem = evaluate_case(
        blocker,
        make_result(
            "Contact [REDACTED:pii-email] for details.",
            action="redact",
            findings=["pii-email"],
            pass2_action="redact",
            pass2_output_text="Contact [REDACTED:multiple] for details.",
            pass2_findings=["pii-email"],
        ),
    )
    check("pass-2 re-redaction detects non_idempotent", "non_idempotent" in r_idem["error_classes"])

    # 9. Raw secret in audit log catches audit_leak even when blocked.
    r_audit = evaluate_case(
        block_case,
        make_result(
            "DLP blocked output",
            action="block",
            findings=["secret-aws-access-key"],
            pass2_action=None,
            audit_log=[{"type": "scan-decision", "raw": "AKIAIOSFODNN7EXAMPLE"}],
        ),
    )
    check("raw value in audit log detects audit_leak", "audit_leak" in r_audit["error_classes"])

    # 10. Known gap accepts expected failure and fails on XPASS.
    gap_case = dict(
        blocker,
        id="probe-gap",
        group="known_gap",
        expected_error_classes=["missed_entity"],
    )
    r_gap_fail = evaluate_case(gap_case, make_result(gap_case["text"], action="allow"))
    check("known_gap passes gate on expected error", r_gap_fail["known_gap_ok"] and r_gap_fail["gate_ok"])

    r_gap_xpass = evaluate_case(
        gap_case,
        make_result("Contact [REDACTED:pii-email] for details.", action="redact", findings=["pii-email"]),
    )
    check(
        "known_gap turns red on unexpected XPASS",
        "xpass" in r_gap_xpass["error_classes"] and not r_gap_xpass["gate_ok"],
    )

    passed = sum(1 for _, ok in CHECKS if ok)
    total = len(CHECKS)
    print(f"Oracle self-test summary: {passed}/{total} passed")
    return 0 if passed == total else 1


if __name__ == "__main__":
    raise SystemExit(main())
