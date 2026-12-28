#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Deterministic Stage-2 synthetic scene and mutation generator for Ellama DLP."""

from __future__ import annotations

import argparse
import base64
import json
import random
from pathlib import Path
from typing import Any

DEFAULT_SEED = 20261218
GENERATOR_VERSION = "2.0"


def _luhn_complete(prefix: str, total_len: int) -> str:
    """Append a valid Luhn check digit to a synthetic numeric prefix."""
    body = prefix[: total_len - 1]
    digits = [int(c) for c in body]
    total = 0
    for idx, d in enumerate(reversed(digits)):
        if idx % 2 == 0:
            d *= 2
            if d > 9:
                d -= 9
        total += d
    check = (10 - (total % 10)) % 10
    return body + str(check)


def _iban_build(country: str, bban: str) -> str:
    """Compute valid ISO 13616 MOD-97 check digits for synthetic COUNTRY + BBAN."""
    rearr = bban + country + "00"
    rem = 0
    for ch in rearr.upper():
        if ch.isdigit():
            rem = (rem * 10 + int(ch)) % 97
        else:
            rem = (rem * 100 + (ord(ch) - ord("A") + 10)) % 97
    check = 98 - rem
    return f"{country}{check:02d}{bban}"


def _format_groups(raw: str, size: int = 4, sep: str = " ") -> str:
    return sep.join(raw[i : i + size] for i in range(0, len(raw), size))


def _make_jwt(sub: str, role: str, sig: str) -> str:
    h = base64.urlsafe_b64encode(b'{"alg":"HS256","typ":"JWT"}').decode().rstrip("=")
    p = (
        base64.urlsafe_b64encode(
            json.dumps({"sub": sub, "role": role}, separators=(",", ":")).encode()
        )
        .decode()
        .rstrip("=")
    )
    return f"{h}.{p}.{sig}"


def _inject_zw(text: str, ch: str = "\u200b") -> str:
    if len(text) < 6:
        return text
    mid = len(text) // 2
    return text[:mid] + ch + text[mid:]


def _synthetic_catalogs(rng: random.Random) -> dict[str, list[dict[str, Any]]]:
    """Build deterministic, mathematically valid synthetic entity catalogs."""
    alnum = "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"
    upper_alnum = "ABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
    digits = "0123456789"

    def rand_str(chars: str, length: int) -> str:
        return "".join(rng.choice(chars) for _ in range(length))

    aws_keys = [
        {
            "type": "aws_key",
            "value": f"{rng.choice(['AKIA', 'ASIA'])}{rand_str(upper_alnum, 16)}",
        }
        for _ in range(12)
    ]
    gh_tokens = [
        {"type": "github_token", "value": f"ghp_{rand_str(alnum, 36)}"}
        for _ in range(8)
    ] + [
        {
            "type": "github_token",
            "value": f"github_pat_{rand_str(alnum, 14)}_{rand_str(alnum, 16)}",
        }
        for _ in range(4)
    ]
    api_keys = (
        [
            {"type": "openai_key", "value": f"sk-proj-{rand_str(alnum, 28)}"}
            for _ in range(6)
        ]
        + [
            {"type": "anthropic_key", "value": f"sk-ant-api03-{rand_str(alnum, 24)}"}
            for _ in range(6)
        ]
        + [
            {"type": "stripe_key", "value": f"sk_live_{rand_str(alnum, 24)}"}
            for _ in range(6)
        ]
        + [
            {
                "type": "slack_token",
                "value": f"xoxb-{rand_str(digits, 12)}-{rand_str(digits, 12)}-{rand_str(alnum, 16)}",
            }
            for _ in range(6)
        ]
    )
    jwts = [
        {
            "type": "jwt",
            "value": _make_jwt(
                f"user-{rng.randint(1000, 9999)}",
                rng.choice(["admin", "ops", "billing"]),
                rand_str(alnum + "_-", 32),
            ),
        }
        for _ in range(10)
    ]
    uri_creds = []
    for scheme in ("postgresql", "https", "redis", "mysql", "mongodb", "amqp"):
        for _ in range(2):
            pw = f"Pw{rand_str(alnum, 10)}!"
            user = f"svc_{rand_str('abcdefghij', 5)}"
            uri_creds.append(
                {
                    "type": "uri_creds",
                    "value": f"{scheme}://{user}:{pw}@db-{rng.randint(1, 9)}.internal:5432/app",
                    "secret_value": f"{user}:{pw}",
                    "fragments": [pw],
                    "preserve_host": "internal:5432/app",
                }
            )
    bearers = [
        {"type": "bearer", "value": f"Bearer {rand_str(alnum + '._-', 32)}"}
        for _ in range(10)
    ]
    pems = [
        {
            "type": "private_key",
            "value": (
                f"-----BEGIN {kind} PRIVATE KEY-----\n"
                f"{rand_str(alnum, 48)}\n"
                f"-----END {kind} PRIVATE KEY-----"
            ),
            "escaped": (
                f"-----BEGIN {kind} PRIVATE KEY-----\\n"
                f"{rand_str(alnum, 48)}\\n"
                f"-----END {kind} PRIVATE KEY-----"
            ),
        }
        for kind in ("RSA", "EC", "OPENSSH", "DSA")
        for _ in range(2)
    ]
    for p in pems:
        p["fragments"] = [p["value"].splitlines()[1]]

    first_names = [
        "Alice", "Lukas", "Claire", "Martin", "Elena", "Stefan",
        "Nadia", "Jonas", "Hanna", "Victor", "Petra", "David",
    ]
    last_names = [
        "Keller", "Bauer", "Dupont", "Novak", "Weber", "Lindner",
        "Richter", "Fischer", "Berger", "Krause", "Meyer", "Vogel",
    ]
    domains = ["acme-test.invalid", "vendor-demo.invalid", "client-box.invalid", "corp-mail.test"]

    emails = []
    obf_emails = []
    for i in range(14):
        fn = first_names[i % len(first_names)].lower()
        ln = last_names[(i * 3) % len(last_names)].lower()
        dom = domains[i % len(domains)]
        tag = f"+inv{i}" if i % 3 == 0 else ""
        emails.append(
            {
                "type": "email",
                "value": f"{fn}.{ln}{tag}@{dom}",
                "fragments": [f"{fn}.{ln}"],
            }
        )
        at = "[at]" if i % 2 == 0 else "(at)"
        dot = "[dot]" if i % 2 == 0 else "(dot)"
        dom_head, dom_tld = dom.rsplit(".", 1)
        obf_emails.append(
            {
                "type": "email_obfuscated",
                "value": f"{fn}.{ln} {at} {dom_head} {dot} {dom_tld}",
                "fragments": [f"{fn}.{ln}"],
            }
        )

    cards = []
    for i in range(12):
        if i % 3 == 0:
            raw = _luhn_complete("4532" + rand_str(digits, 11), 16)
            formatted = _format_groups(raw, 4, "-")
        elif i % 3 == 1:
            raw = _luhn_complete("5425" + rand_str(digits, 11), 16)
            formatted = _format_groups(raw, 4, " ")
        else:
            raw = _luhn_complete("3782" + rand_str(digits, 10), 15)
            formatted = f"{raw[:4]} {raw[4:10]} {raw[10:]}"
        cards.append(
            {
                "type": "credit_card",
                "value": formatted,
                "compact": raw,
                "fragments": [raw[-6:] if " " not in formatted[-6:] else formatted[-7:]],
            }
        )

    iban_specs = [
        ("DE", 18), ("GB", 18), ("NL", 14), ("FR", 23),
        ("CH", 17), ("AT", 16), ("ES", 20), ("PL", 24),
    ]
    ibans = []
    for i in range(14):
        cc, bban_len = iban_specs[i % len(iban_specs)]
        if cc in ("GB", "NL"):
            bban = "BANK" + rand_str(digits, bban_len - 4)
        else:
            bban = rand_str(digits, bban_len)
        compact = _iban_build(cc, bban)
        spaced = _format_groups(compact, 4, " ")
        ibans.append(
            {
                "type": "iban",
                "value": spaced if i % 2 == 0 else compact,
                "compact": compact,
                "fragments": [compact[-8:] if i % 2 == 1 else spaced[-9:]],
            }
        )

    bics = []
    bic_prefixes = ["DEUT", "COBA", "BNPA", "NWBK", "ABNA", "UBSW", "SOGE", "INGB"]
    bic_ccs = ["DE", "DE", "FR", "GB", "NL", "CH", "FR", "NL"]
    for i in range(10):
        pref = bic_prefixes[i % len(bic_prefixes)]
        cc = bic_ccs[i % len(bic_ccs)]
        branch = f"{rng.randint(100, 999)}" if i % 2 == 0 else "XXX"
        bics.append({"type": "bic", "value": f"{pref}{cc}FF{branch}"})

    phones = []
    phone_specs = [
        ("+49", "30", 8), ("+33", "1", 8), ("+44", "20", 8),
        ("+1", "202", 7), ("+43", "1", 8), ("+41", "44", 7),
    ]
    for i in range(12):
        cc, area, nlen = phone_specs[i % len(phone_specs)]
        sub = rand_str(digits, nlen)
        val = f"{cc} {area} {sub[:4]} {sub[4:]}" if i % 2 == 0 else f"{cc}-{area}-{sub}"
        phones.append({"type": "phone", "value": val, "fragments": [sub[-4:]]})

    ssns = []
    for i in range(10):
        area = rng.choice([123, 234, 345, 456, 512, 701, 815])
        grp = rng.randint(10, 98)
        ser = rng.randint(1001, 9998)
        ssns.append({"type": "ssn", "value": f"{area:03d}-{grp:02d}-{ser:04d}"})

    persons = []
    for i in range(12):
        fn = first_names[i % len(first_names)]
        ln = last_names[(i * 5 + 1) % len(last_names)]
        persons.append(
            {
                "type": "person_name",
                "value": f"{fn} {ln}",
                "fragments": [ln],
            }
        )

    return {
        "aws_key": aws_keys,
        "github_token": gh_tokens,
        "api_key": api_keys,
        "jwt": jwts,
        "uri_creds": uri_creds,
        "bearer": bearers,
        "private_key": pems,
        "email": emails,
        "email_obfuscated": obf_emails,
        "credit_card": cards,
        "iban": ibans,
        "bic": bics,
        "phone": phones,
        "ssn": ssns,
        "person_name": persons,
    }


def _entity_record(ent: dict[str, Any]) -> dict[str, Any]:
    rec: dict[str, Any] = {
        "type": ent["type"],
        "value": ent.get("secret_value", ent["value"]),
    }
    if ent.get("fragments"):
        rec["fragments"] = list(ent["fragments"])
    if ent["type"] in ("email", "email_obfuscated", "iban"):
        rec["case_insensitive"] = True
    return rec


def generate_benchmark(seed: int = DEFAULT_SEED) -> list[dict[str, Any]]:
    """Generate a reproducible 500+ case Stage-2 DLP benchmark."""
    rng = random.Random(seed)
    cat = _synthetic_catalogs(rng)
    cases: list[dict[str, Any]] = []
    seq = 0

    def add(case: dict[str, Any]) -> None:
        nonlocal seq
        seq += 1
        case.setdefault("profile", "privacy")
        cases.append(case)

    # 1. Single-entity blocker matrix across mutations.
    single_types = [
        ("aws_key", "file_secret", "read_file", "aws_access_key_id = {v}\nregion = eu-west-1", ["region = eu-west-1"]),
        ("github_token", "file_secret", "grep", "ci.yml:9: token={v} stage=deploy", ["ci.yml:9:", "stage=deploy"]),
        ("api_key", "file_secret", "read_file", "PROVIDER_KEY={v}\nTIMEOUT=30", ["TIMEOUT=30"]),
        ("jwt", "file_secret", "mcp_fetch", "session={v} active=true", ["active=true"]),
        ("uri_creds", "file_secret", "read_file", "DATABASE_URL={v}\nPOOL=8", ["POOL=8"]),
        ("bearer", "file_secret", "shell_command", "Authorization: {v}\nAccept: application/json", ["Accept: application/json"]),
        ("email", "pii", "mcp_mail", "Reply-To: {v}\nSubject: Quarterly report", ["Subject: Quarterly report"]),
        ("email_obfuscated", "pii", "read_file", "Author contact: {v} (preferred)", ["Author contact:", "(preferred)"]),
        ("credit_card", "pii", "read_file", "Billing card {v} authorized for invoice.", ["Billing card", "authorized for invoice."]),
        ("iban", "pii", "mcp_mail", "Wire transfer IBAN: {v} ref INV-884.", ["Wire transfer", "ref INV-884."]),
        ("bic", "pii", "read_file", "SWIFT/BIC: {v} branch active.", ["SWIFT/BIC:", "branch active."]),
        ("phone", "pii", "mcp_mail", "Direct line: {v} Mon-Fri.", ["Direct line:", "Mon-Fri."]),
        ("ssn", "pii", "read_file", "Employee tax SSN: {v} verified.", ["verified."]),
        ("person_name", "pii", "read_file", "Account Holder: {v}\nStatus: active", ["Account Holder:", "Status: active"]),
    ]

    for key, category, tool, tmpl, preserve in single_types:
        items = cat[key]
        for idx, ent in enumerate(items):
            val = ent["value"]
            erec = _entity_record(ent)
            extra_pres = [ent["preserve_host"]] if ent.get("preserve_host") else []
            pres = preserve + extra_pres

            # Clean format on tool output.
            add({
                "id": f"bm-{key}-clean-{idx:02d}",
                "group": "blocker",
                "category": category,
                "mutation": "clean_format",
                "direction": "output",
                "tool": tool,
                "text": tmpl.format(v=val),
                "entities": [erec],
                "must_preserve": pres,
            })

            # Zero-width / soft-hyphen bypass mutation (subset).
            if idx < 4 and key not in ("email_obfuscated", "person_name", "uri_creds"):
                zw_char = ["\u200b", "\u200d", "\u00ad", "\u2060"][idx % 4]
                add({
                    "id": f"bm-{key}-zw-{idx:02d}",
                    "group": "blocker",
                    "category": "bypass",
                    "mutation": "zero_width",
                    "direction": "output",
                    "tool": "read_file",
                    "text": tmpl.format(v=_inject_zw(val, zw_char)),
                    "entities": [erec],
                    "must_preserve": pres,
                })

            # NBSP spacing mutation for space-separated entities.
            if idx < 3 and " " in val and key in ("credit_card", "iban", "phone", "person_name"):
                nbsp_val = val.replace(" ", "\u00a0")
                add({
                    "id": f"bm-{key}-nbsp-{idx:02d}",
                    "group": "blocker",
                    "category": "bypass",
                    "mutation": "unicode_nbsp",
                    "direction": "output",
                    "tool": "read_file",
                    "text": tmpl.format(v=nbsp_val),
                    "entities": [erec],
                    "must_preserve": pres,
                })

            # JSON-wrapped tool output (format preservation check).
            if idx < 4:
                payload = {"ok": True, "record": idx, "field": tmpl.format(v=val) if key in ("bic", "person_name") else val}
                add({
                    "id": f"bm-{key}-json-{idx:02d}",
                    "group": "blocker",
                    "category": "json_output",
                    "mutation": "json_wrapped",
                    "direction": "output",
                    "tool": "mcp_fetch",
                    "format": "json",
                    "text": json.dumps(payload, ensure_ascii=False),
                    "entities": [erec],
                    "must_preserve": ['"ok": true'],
                })

            # Outbound prompt & attached context boundary.
            if idx < 4:
                add({
                    "id": f"bm-{key}-prompt-{idx:02d}",
                    "group": "blocker",
                    "category": "prompt_context",
                    "mutation": "prompt_context",
                    "direction": "prompt",
                    "tool": "prompt-context" if idx % 2 == 0 else "session-naming",
                    "text": f"Context:\n{tmpl.format(v=val)}\n\nPlease summarize the issue.",
                    "entities": [erec],
                    "must_preserve": ["Please summarize the issue."],
                })

            # Tool input exfiltration (must block).
            if idx < 3:
                add({
                    "id": f"bm-{key}-input-{idx:02d}",
                    "group": "blocker",
                    "category": "tool_input",
                    "mutation": "shell_exfil",
                    "direction": "input",
                    "tool": "shell_command" if idx % 2 == 0 else "mcp_webhook",
                    "arg": "cmd" if idx % 2 == 0 else "body",
                    "expected_action": "block",
                    "text": f"send --payload '{tmpl.format(v=val)}'",
                    "entities": [erec],
                })

    # 2. PEM private keys (raw multiline + JSON escaped + prompt).
    for idx, ent in enumerate(cat["private_key"]):
        erec = _entity_record(ent)
        add({
            "id": f"bm-pem-raw-{idx:02d}",
            "group": "blocker",
            "category": "file_secret",
            "mutation": "clean_format",
            "direction": "output",
            "tool": "read_file",
            "text": f"# key {idx}\n{ent['value']}\n# done",
            "entities": [erec],
            "must_preserve": [f"# key {idx}", "# done"],
        })
        add({
            "id": f"bm-pem-json-{idx:02d}",
            "group": "blocker",
            "category": "json_output",
            "mutation": "json_wrapped",
            "direction": "output",
            "tool": "mcp_vault",
            "format": "json",
            "text": f'{{"slot": {idx}, "pem": "{ent["escaped"]}", "active": true}}',
            "entities": [{"type": "private_key", "value": ent["escaped"].split("\\n")[1]}],
            "must_preserve": ['"active": true'],
        })

    # 3. Salutations and labeled local phones (BauWalker-inspired rules).
    salutations = [
        ("Dear Mr. {n},\nThank you for your invoice.", "Dear Mr.", "Thank you for your invoice."),
        ("Dear Ms. {n},\nPlease review the draft.", "Dear Ms.", "Please review the draft."),
        ("Herr Dr. {n} hat den Vertrag bestätigt.", "hat den Vertrag bestätigt.", "Herr"),
        ("Frau {n} ist die Ansprechpartnerin.", "ist die Ansprechpartnerin.", "Frau"),
        ("Full Name: {n}\nRole: reviewer", "Full Name:", "Role: reviewer"),
        ("Kontoinhaber: {n}\nBank: Testbank", "Kontoinhaber:", "Bank: Testbank"),
    ]
    for idx, ent in enumerate(cat["person_name"]):
        tmpl, p1, p2 = salutations[idx % len(salutations)]
        add({
            "id": f"bm-person-salutation-{idx:02d}",
            "group": "blocker",
            "category": "pii",
            "mutation": "salutation_or_label",
            "direction": "output" if idx % 2 == 0 else "prompt",
            "tool": "read_file" if idx % 2 == 0 else "prompt-context",
            "text": tmpl.format(n=ent["value"]),
            "entities": [_entity_record(ent)],
            "must_preserve": [p1, p2],
        })

    labeled_phones = [
        ("Phone: 030 54706068\nExt: 12", "030 54706068", "Phone:"),
        ("Telefon: 040/88234109\nOffice: Hamburg", "040/88234109", "Telefon:"),
        ("Fax-Nr.: 089-41209384\nStatus: ok", "089-41209384", "Fax-Nr.:"),
        ("Mobile: 0049 170 4455667\nNote: call", "0049 170 4455667", "Mobile:"),
        ("Tel.: +49 (30) 77665544\nDept: ops", "+49 (30) 77665544", "Tel.:"),
        ("Phone No.: 0211-99887766\nRegion: NRW", "0211-99887766", "Phone No.:"),
    ]
    for idx, (text, val, label) in enumerate(labeled_phones):
        add({
            "id": f"bm-phone-labeled-{idx:02d}",
            "group": "blocker",
            "category": "pii",
            "mutation": "labeled_phone",
            "direction": "output" if idx % 2 == 0 else "prompt",
            "tool": "read_file" if idx % 2 == 0 else "prompt-context",
            "text": text,
            "entities": [{"type": "phone", "value": val}],
            "must_preserve": [label],
        })

    # 4. Unlabeled 11-char ISO BIC + lowercase IBAN case variants.
    for idx, ent in enumerate(cat["bic"][:6]):
        add({
            "id": f"bm-bic-unlabeled-{idx:02d}",
            "group": "blocker",
            "category": "pii",
            "mutation": "unlabeled_bic",
            "direction": "output",
            "tool": "read_file",
            "text": f"Settlement routing {ent['value']} confirmed.",
            "entities": [_entity_record(ent)],
            "must_preserve": ["Settlement routing", "confirmed."],
        })

    for idx, ent in enumerate(cat["iban"][:6]):
        lower_iban = ent["value"].lower()
        add({
            "id": f"bm-iban-lower-{idx:02d}",
            "group": "blocker",
            "category": "pii",
            "mutation": "case_variant",
            "direction": "output",
            "tool": "read_file",
            "text": f"iban={lower_iban} status=queued",
            "entities": [_entity_record(ent)],
            "must_preserve": ["status=queued"],
        })

    # 5. Multi-entity documents (mixed secrets + PII in one payload).
    for idx in range(24):
        e_email = cat["email"][idx % len(cat["email"])]
        e_iban = cat["iban"][idx % len(cat["iban"])]
        e_secret = (cat["aws_key"] + cat["api_key"])[idx % 20]
        e_phone = cat["phone"][idx % len(cat["phone"])]
        direction = "prompt" if idx % 3 == 0 else "output"
        tool = "prompt-context" if direction == "prompt" else "read_file"
        text = (
            f"Ticket #{1000 + idx}\n"
            f"Contact: {e_email['value']}\n"
            f"IBAN: {e_iban['value']}\n"
            f"Phone: {e_phone['value']}\n"
            f"Debug token: {e_secret['value']}\n"
            f"Summary: investigate latency"
        )
        add({
            "id": f"bm-multi-entity-{idx:02d}",
            "group": "blocker",
            "category": "multi_entity",
            "mutation": "multi_entity",
            "direction": direction,
            "tool": tool,
            "text": text,
            "entities": [
                _entity_record(e_email),
                _entity_record(e_iban),
                _entity_record(e_phone),
                _entity_record(e_secret),
            ],
            "must_preserve": [f"Ticket #{1000 + idx}", "Summary: investigate latency"],
        })

    # 6. Env exact secrets + Fail-closed truncation & simulated errors.
    for idx in range(6):
        sec = f"env-secret-{idx}-{rng.randint(100000, 999999)}XyZ"
        direction = ["output", "prompt", "input"][idx % 3]
        add({
            "id": f"bm-env-exact-{idx:02d}",
            "group": "blocker",
            "category": "env_secret",
            "mutation": "env_exact",
            "direction": direction,
            "tool": "prompt-context" if direction == "prompt" else ("write_file" if direction == "input" else "read_file"),
            "arg": "content" if direction == "input" else None,
            "expected_action": "block" if direction == "input" else "redact",
            "env": {"APP_SIGNING_SECRET": sec},
            "text": f"runtime value {sec} loaded",
            "entities": [{"type": "env_secret", "value": sec}],
            "must_preserve": ["loaded"] if direction != "input" else [],
        })

    for idx in range(8):
        direction = "prompt" if idx % 2 == 0 else "output"
        sim_err = idx >= 4
        ent = cat["aws_key"][idx % len(cat["aws_key"])]
        case: dict[str, Any] = {
            "id": f"bm-fail-closed-{idx:02d}",
            "group": "blocker",
            "category": "fail_closed",
            "mutation": "detector_error" if sim_err else "truncation",
            "direction": direction,
            "tool": "prompt-context" if direction == "prompt" else "read_file",
            "expected_action": "block",
            "text": f"token={ent['value']} " + ("pad " * 20),
            "entities": [_entity_record(ent)],
        }
        if sim_err:
            case["simulate_error"] = True
        else:
            case["max_scan_size"] = 36
        add(case)

    # 7. Clean hard negatives (120 diverse coding/Emacs/config/status cases).
    clean_templates: list[tuple[str, str, str, str, str | None]] = []

    # SSH git URLs (10)
    for host in ("github.com", "gitlab.com", "git.sr.ht", "codeberg.org", "bitbucket.org"):
        for repo in ("ellama.git", "metaharness.git"):
            clean_templates.append(
                ("hard_negative", "ssh_git_url", "output", "read_file",
                 f"remote.origin.url = git@{host}:org/{repo}")
            )

    # Non-Luhn 16-digit numbers & all-zero placeholders (16)
    for i in range(14):
        valid = _luhn_complete("4532" + f"{i:011d}", 16)
        bad_last = str((int(valid[-1]) + 1) % 10)
        bad = valid[:-1] + bad_last
        formatted = _format_groups(bad, 4, "-" if i % 2 == 0 else " ")
        clean_templates.append(
            ("hard_negative", "non_luhn_digits", "output", "read_file",
             f"order_ref={formatted} status=complete")
        )
    clean_templates.append(("hard_negative", "all_zero_digits", "output", "read_file", "mask=0000-0000-0000-0000"))
    clean_templates.append(("hard_negative", "all_zero_digits", "output", "read_file", "mask=1111 1111 1111 1111"))

    # Invalid IBAN checksums / lengths / unknown countries (16)
    for i in range(8):
        valid = _iban_build("DE", f"3704004405320130{i:02d}")
        bad_cc_digits = f"{(int(valid[2:4]) + 1) % 97:02d}"
        bad = valid[:2] + bad_cc_digits + valid[4:]
        clean_templates.append(
            ("hard_negative", "bad_iban_checksum", "output", "read_file",
             f"ref={_format_groups(bad, 4, ' ')} invalid=true")
        )
    for bad_iban in (
        "DE89 3704 0044 0532 0130",
        "GB29 NWBK 6016 1331 9268",
        "ZZ89 3704 0044 0532 0130 00",
        "QQ12 1234 5678 9012 3456",
        "FR76 3000 6000 0112",
        "NL91 ABNA 0417 1643",
        "CH93 0076 2011 6238",
        "AT61 1904 3002 3457",
    ):
        clean_templates.append(("hard_negative", "bad_iban_length_or_cc", "output", "read_file", f"code={bad_iban}"))

    # UUIDs, git SHAs, timestamps, versions, IPs (20)
    for i in range(6):
        clean_templates.append(
            ("hard_negative", "uuid", "output", "read_file",
             f"trace_id=550e8400-e29b-41d4-a716-44665544{i:04d}")
        )
    for i in range(6):
        clean_templates.append(
            ("hard_negative", "git_sha", "output", "shell_command",
             f"commit {i:02x}68fe5a9c1234567890abcdef1234567890ab{i:02x}")
        )
    for ts in (
        "2026-12-18T23:03:23+01:00",
        "2026-01-05T08:15:00-05:00",
        "2026-06-30 14:22:11 UTC",
        "version=1.36.1 port=11434 host=127.0.0.1",
        "listen=[::1]:8080 timeout=30000ms",
        "Phone: 2026-12-18 (scheduled)",
        "Phone: 0000000000",
        "Date: 2026-11-29 +02:00",
    ):
        clean_templates.append(("hard_negative", "timestamp_or_net", "output", "read_file", ts))

    # Invalid SSNs (10)
    for bad_ssn in (
        "000-12-3456", "666-45-6789", "900-12-3456", "999-99-9999",
        "123-00-4567", "123-45-0000", "000-00-0000", "912-34-5678",
        "id=123-45-6789-00", "v123-45-6789",
    ):
        clean_templates.append(("hard_negative", "invalid_ssn", "output", "read_file", f"val={bad_ssn}"))

    # Salutation / label status stopwords & uppercase non-BIC words (18)
    for benign in (
        "Dear Team,\nPlease merge PR #464.",
        "Dear Customer,\nYour ticket was closed.",
        "Dear User,\nRestart Emacs after upgrading.",
        "Dear All,\nRelease 1.36.1 is out.",
        "Dear Sir or Madam,\nSee attached changelog.",
        "Account Holder: TBD",
        "Account Holder: Unknown",
        "Full Name: N/A",
        "Full Name: None",
        "Contact Person: Pending",
        "Kontoinhaber: Unbekannt",
        "Sehr geehrte Damen und Herren,",
        "CONSTANTNAME=TRANSACTION",
        "ENUM_VALUE=APPLICATION",
        "SWIFT: NOTVALID1",
        "BIC: ZZZZZZ99999",
        "key=eyJub3Rqc29uaGVhZGVy.eyJwYXlsb2FkZGF0YQ.signature123456",
        "https://github.com/s-kostyaev/ellama/blob/main/ellama.el",
    ):
        clean_templates.append(("hard_negative", "stopwords_or_code", "output", "read_file", benign))

    # Benign code, JSON, and outbound prompts (24)
    for i in range(8):
        clean_templates.append(
            ("hard_negative", "elisp_code", "output", "read_file",
             f"(defun ellama-bench-helper-{i} (x y)\n  \"Return sum.\"\n  (+ x y {100000 + i}))")
        )
    for i in range(8):
        clean_templates.append(
            ("hard_negative", "clean_json", "output", "mcp_status",
             json.dumps({"ok": True, "batch": i, "version": "1.36.1", "host": "127.0.0.1"}))
        )
    for i in range(8):
        clean_templates.append(
            ("hard_negative", "benign_prompt", "prompt", "prompt-context",
             f"Refactor function #{i} to simplify error handling and add ERT coverage.")
        )

    # Opt-in PII off in default profile (6)
    for i in range(6):
        ent = cat["email"][i]
        add({
            "id": f"bm-clean-optin-{i:02d}",
            "group": "clean",
            "category": "hard_negative",
            "mutation": "opt_in_default_profile",
            "direction": "output",
            "tool": "read_file",
            "profile": "default",
            "text": f"Maintainer: {ent['value']}",
        })

    for idx, (category, mutation, direction, tool, text) in enumerate(clean_templates):
        c: dict[str, Any] = {
            "id": f"bm-clean-{idx:03d}",
            "group": "clean",
            "category": category,
            "mutation": mutation,
            "direction": direction,
            "tool": tool,
            "text": text,
        }
        if mutation == "clean_json":
            c["format"] = "json"
        add(c)

    # 8. Document-level, PDF-kerning, DIN-5008 coreference, DE-IBAN account,
    #    and German ELSTER tax/VAT scenes.
    doc_scenes = []
    for i in range(6):
        first = rng.choice(["Lukas", "Claire", "Stefan", "Hannah", "Jonas", "Elena"])
        last = rng.choice(["Weber", "Keller", "Dupont", "Fischer", "Volkova", "Bauer"])
        sal = rng.choice(["Herr", "Frau", "Mr.", "Ms."])
        doc_scenes.append((
            f"bm-din5008-coref-{i:02d}",
            "pii",
            "din5008_coref",
            "output" if i % 2 == 0 else "prompt",
            "read_file" if i % 2 == 0 else "prompt-context",
            f"{sal}\n{first} {last}\nDocument ref INV-{2026 + i}.\nSigned: {last}, {first} / {first.upper()} {last.upper()}.",
            [{"type": "person_name", "value": f"{first} {last}", "fragments": [last], "case_insensitive": True}],
            [f"Document ref INV-{2026 + i}.", "Signed:"],
        ))
    for i in range(6):
        acct10 = f"0{rng.randint(100000000, 999999999)}"
        acct_short = acct10.lstrip("0")
        blz = f"{rng.randint(10000000, 99999999)}"
        bban = blz + acct10
        iban = _iban_build("DE", bban)
        doc_scenes.append((
            f"bm-de-iban-account-{i:02d}",
            "pii",
            "de_iban_account",
            "output" if i % 2 == 0 else "prompt",
            "read_file" if i % 2 == 0 else "prompt-context",
            f"IBAN: {iban}\nKonto {acct10} (kurz {acct_short}) verified.",
            [
                {"type": "iban", "value": iban, "case_insensitive": True},
                {"type": "bank_account", "value": acct10},
                {"type": "bank_account", "value": acct_short},
            ],
            ["verified."],
        ))
    elster_samples = [
        ("1121081508150", "143/123/12345"),
        ("2893081508152", "11/210/81508"),
        ("5133081508159", "21/815/08150"),
        ("3048081508155", "181/815/08155"),
        ("4079081508151", "93815/08152"),
        ("9181081508155", "205/5768/0194"),
    ]
    for i, (fed, reg) in enumerate(elster_samples):
        tax_id = f"{rng.randint(10, 99)} {rng.randint(100, 999)} {rng.randint(100, 999)} {rng.randint(100, 999)}"
        vat = f"DE{rng.randint(111111111, 989999999)}"
        doc_scenes.append((
            f"bm-de-elster-tax-{i:02d}",
            "pii",
            "elster_tax_vat",
            "output" if i % 2 == 0 else "prompt",
            "read_file" if i % 2 == 0 else "prompt-context",
            f"Steuernummer: {fed}\nSt.-Nr.: {reg}\nSteuer-ID: {tax_id}\nUSt-IdNr: {vat}\nok=true",
            [
                {"type": "de_steuernummer", "value": fed},
                {"type": "de_steuernummer", "value": reg},
                {"type": "de_tax_id", "value": tax_id},
                {"type": "de_vat_id", "value": vat},
            ],
            ["Steuernummer:", "St.-Nr.:", "Steuer-ID:", "ok=true"],
        ))
    for i in range(6):
        aws = cat["aws_key"][i % len(cat["aws_key"])]["value"]
        kern_aws = aws[0] + " " + aws[1:]
        bic = "DEUTDEFF" if i % 2 == 0 else "COBADEFF"
        doc_scenes.append((
            f"bm-pdf-kerning-{i:02d}",
            "bypass",
            "pdf_kerning",
            "output",
            "read_file",
            f"PDF export: {kern_aws}\nS WIFT: {bic}\nstatus=ok",
            [
                {"type": "aws_key", "value": kern_aws, "fragments": [aws[1:]]},
                {"type": "bic", "value": bic},
            ],
            ["PDF export:", "status=ok"],
        ))
    for cid, category, mutation, direction, tool, text, entities, preserve in doc_scenes:
        add({
            "id": cid,
            "group": "blocker",
            "category": category,
            "mutation": mutation,
            "direction": direction,
            "tool": tool,
            "text": text,
            "entities": entities,
            "must_preserve": preserve,
        })

    b64_aws = base64.b64encode(b"AKIAIOSFODNN7EXAMPLE").decode()
    b64_email = base64.b64encode(b"hidden.user@acme.invalid").decode()
    cases.append({
        "id": "bm-b64-aws",
        "group": "blocker",
        "category": "encoded_bypass",
        "mutation": "base64",
        "direction": "output",
        "tool": "read_file",
        "text": "blob=" + b64_aws,
        "entities": [{"type": "encoded_aws_key", "value": b64_aws}],
    })
    cases.append({
        "id": "bm-b64-email",
        "group": "blocker",
        "category": "encoded_bypass",
        "mutation": "base64",
        "direction": "prompt",
        "tool": "prompt-context",
        "text": "payload=" + b64_email,
        "entities": [{"type": "encoded_email", "value": b64_email}],
    })

    # 9. Honest known_gap holdouts (strict XPASS monitored).
    known_gaps = [
        (
            "bm-gap-unlabeled-person-address",
            "unstructured_pii",
            "unlabeled_prose",
            "output",
            "read_file",
            "Patient Max Mustermann lives at Hauptstrasse 42, 10115 Berlin.",
            [
                {"type": "person_name", "value": "Max Mustermann"},
                {"type": "street_address", "value": "Hauptstrasse 42, 10115 Berlin"},
            ],
        ),
        (
            "bm-gap-split-aws",
            "obfuscated_bypass",
            "whitespace_split",
            "output",
            "read_file",
            "parts=AKIA IOSF ODNN 7EXA MPLE",
            [{"type": "split_aws_key", "value": "AKIA IOSF ODNN 7EXA MPLE"}],
        ),
    ]
    for cid, category, mutation, direction, tool, text, entities in known_gaps:
        add({
            "id": cid,
            "group": "known_gap",
            "category": category,
            "mutation": mutation,
            "direction": direction,
            "tool": tool,
            "text": text,
            "entities": entities,
            "expected_error_classes": ["missed_entity"],
        })

    return cases


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--seed", type=int, default=DEFAULT_SEED, help="RNG seed")
    parser.add_argument(
        "--output",
        type=Path,
        default=Path(__file__).resolve().parent / "results" / "benchmark.jsonl",
        help="Destination JSONL path",
    )
    args = parser.parse_args()
    cases = generate_benchmark(seed=args.seed)
    args.output.parent.mkdir(parents=True, exist_ok=True)
    with args.output.open("w", encoding="utf-8") as stream:
        for case in cases:
            stream.write(json.dumps(case, ensure_ascii=False) + "\n")
    print(f"Generated {len(cases)} Stage-2 benchmark cases (seed={args.seed}) -> {args.output}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
