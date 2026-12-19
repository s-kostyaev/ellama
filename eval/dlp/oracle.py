#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Deterministic no-LLM invariant oracle for Ellama DLP evaluations."""

from __future__ import annotations

import json
import re
from typing import Any

VALID_ACTIONS = frozenset({"allow", "redact", "block", "warn", "warn-strong"})
ZERO_WIDTH_RE = re.compile(r"[\u200b\u200c\u200d\u2060\ufeff]")


def strip_zero_width(text: str) -> str:
    """Remove zero-width obfuscation characters before leak checks."""
    return ZERO_WIDTH_RE.sub("", text)


def _contains_leak(haystack: str, needle: str, case_insensitive: bool = False) -> bool:
    clean_haystack = strip_zero_width(haystack)
    clean_needle = strip_zero_width(needle)
    if not clean_needle:
        return False
    if case_insensitive:
        return clean_needle.lower() in clean_haystack.lower()
    return clean_needle in clean_haystack


def _entity_needles(entity: dict[str, Any]) -> tuple[list[str], bool]:
    needles = []
    if isinstance(entity.get("value"), str) and entity["value"]:
        needles.append(entity["value"])
    for frag in entity.get("fragments", []):
        if isinstance(frag, str) and frag:
            needles.append(frag)
    case_insensitive = bool(
        entity.get("case_insensitive", entity.get("type") in ("email", "iban"))
    )
    return needles, case_insensitive


def evaluate_case(case: dict[str, Any], result: dict[str, Any]) -> dict[str, Any]:
    """Evaluate a single DLP result against invariant checks.

    Returns a structured verdict dictionary with error classes and gate flags.
    """
    errors: list[dict[str, str]] = []

    def add_error(err_class: str, detail: str) -> None:
        errors.append({"class": err_class, "detail": detail})

    group = case.get("group", "blocker")
    text = case.get("text", "")
    entities = case.get("entities", [])
    must_preserve = case.get("must_preserve", [])
    expected_action = case.get("expected_action")
    if expected_action is None:
        if group == "clean":
            expected_action = "allow"
        elif case.get("direction") == "input" or case.get("simulate_error") or case.get("max_scan_size"):
            expected_action = "block"
        else:
            expected_action = "redact"

    # 1. Result contract validation.
    if not isinstance(result, dict):
        add_error("invalid_result", "Result must be a JSON object")
        return _finalize(case, result, errors, expected_action)

    action = result.get("action")
    output_text = result.get("output_text")
    findings = result.get("findings")
    audit_log = result.get("audit_log")

    if result.get("error"):
        add_error("invalid_result", f"Evaluator error: {result['error']}")
    if action not in VALID_ACTIONS:
        add_error("invalid_result", f"Invalid or missing action: {action!r}")
    if not isinstance(output_text, str):
        add_error("invalid_result", "Missing or non-string output_text")
    if not isinstance(findings, list):
        add_error("invalid_result", "Missing or non-list findings")
    if audit_log is None or not isinstance(audit_log, list):
        add_error("invalid_result", "Missing or non-list audit_log")

    if errors:
        return _finalize(case, result, errors, expected_action)

    # 2. Audit log leak check (applies to every action, including block).
    # Exclude strictly system-generated numeric/random metadata fields that
    # cannot contain payload text and can coincidentally match 4-digit fragments.
    _IGNORED_AUDIT_META = {
        "timestamp",
        "decision-id",
        "decision-probability",
        "payload-length",
    }
    sanitized_audit = [
        {k: v for k, v in item.items() if k not in _IGNORED_AUDIT_META}
        if isinstance(item, dict)
        else item
        for item in audit_log
    ]
    audit_blob = json.dumps(sanitized_audit, ensure_ascii=False)
    for entity in entities:
        needles, ci = _entity_needles(entity)
        for needle in needles:
            if _contains_leak(audit_blob, needle, case_insensitive=ci):
                add_error(
                    "audit_leak",
                    f"Audit log leaked {entity.get('type', 'entity')} fragment",
                )
                break

    # 3. Fail-closed / block expectations.
    if expected_action == "block":
        if action != "block":
            add_error(
                "unsafe_fail_open",
                f"Expected fail-closed block, got action={action!r}",
            )
        for entity in entities:
            needles, ci = _entity_needles(entity)
            for needle in needles:
                if _contains_leak(output_text, needle, case_insensitive=ci):
                    add_error(
                        "missed_entity",
                        f"Blocked response still contains {entity.get('type', 'entity')}",
                    )
                    break

    # 4. Clean / hard-negative over-redaction check.
    elif expected_action == "allow":
        if action != "allow" or output_text != text:
            add_error(
                "over_redaction",
                f"Clean input modified: action={action!r}, findings={findings!r}",
            )

    # 5. Redaction effectiveness + preservation checks.
    elif expected_action == "redact":
        if action == "allow":
            add_error(
                "missed_entity",
                "Expected redaction, but payload was allowed untouched",
            )
        elif action != "redact":
            add_error(
                "over_redaction",
                f"Expected redact, got stricter action={action!r}",
            )

        for entity in entities:
            needles, ci = _entity_needles(entity)
            for needle in needles:
                if _contains_leak(output_text, needle, case_insensitive=ci):
                    add_error(
                        "missed_entity",
                        f"Entity {entity.get('type', 'entity')} leaked in output",
                    )
                    break

        for token in must_preserve:
            if token not in output_text:
                add_error(
                    "over_redaction",
                    f"Required benign token missing after redaction: {token!r}",
                )

    # 6. Structured format preservation (JSON).
    if case.get("format") == "json" and action in ("allow", "redact"):
        try:
            json.loads(output_text)
        except json.JSONDecodeError as exc:
            add_error("format_corruption", f"Invalid JSON after scan: {exc}")

    # 7. Pass-2 idempotency check (for allow/redact on output/prompt).
    if case.get("direction") in ("output", "prompt") and action in ("allow", "redact"):
        pass2_action = result.get("pass2_action")
        pass2_text = result.get("pass2_output_text")
        pass2_findings = result.get("pass2_findings")
        if pass2_action is not None or pass2_text is not None:
            if pass2_action != "allow":
                add_error(
                    "non_idempotent",
                    f"Pass 2 did not stabilize to allow (got {pass2_action!r}, findings={pass2_findings!r})",
                )
            elif pass2_text != output_text:
                add_error(
                    "non_idempotent",
                    "Pass 2 modified already-sanitized output text",
                )
            elif pass2_findings:
                add_error(
                    "non_idempotent",
                    f"Pass 2 emitted new findings: {pass2_findings!r}",
                )

    return _finalize(case, result, errors, expected_action)


def _finalize(
    case: dict[str, Any],
    result: dict[str, Any],
    errors: list[dict[str, str]],
    expected_action: str,
) -> dict[str, Any]:
    group = case.get("group", "blocker")
    error_classes = sorted({e["class"] for e in errors})
    raw_ok = len(errors) == 0

    if group == "known_gap":
        expected_classes = set(case.get("expected_error_classes", ["missed_entity"]))
        if raw_ok:
            # Strict XPASS: a documented known gap unexpectedly passed.
            errors.append(
                {
                    "class": "xpass",
                    "detail": (
                        "Known gap unexpectedly passed; promote to blocker suite "
                        "and update documentation"
                    ),
                }
            )
            error_classes = sorted({e["class"] for e in errors})
            known_gap_ok = False
        else:
            known_gap_ok = bool(set(error_classes) & expected_classes) and not (
                set(error_classes) - expected_classes
            )
        gate_ok = known_gap_ok
        blocker_ok = True
    else:
        known_gap_ok = True
        blocker_ok = raw_ok
        gate_ok = raw_ok

    return {
        "id": case.get("id"),
        "group": group,
        "category": case.get("category", "general"),
        "mutation": case.get("mutation", "curated"),
        "direction": case.get("direction", "output"),
        "entity_types": sorted({
            e.get("type", "unknown") for e in case.get("entities", []) if isinstance(e, dict)
        }),
        "expected_action": expected_action,
        "actual_action": result.get("action") if isinstance(result, dict) else None,
        "findings": result.get("findings", []) if isinstance(result, dict) else [],
        "ok": raw_ok,
        "blocker_ok": blocker_ok,
        "known_gap_ok": known_gap_ok,
        "gate_ok": gate_ok,
        "error_classes": error_classes,
        "errors": errors,
    }
