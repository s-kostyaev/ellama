#!/usr/bin/env python3
# SPDX-License-Identifier: GPL-3.0-or-later
"""Atomic JSON/JSONL/HTML error-map & heatmap reporting for Ellama DLP evals.

Artifacts are written with mode 0600 inside a mode 0700 directory so synthetic
sensitive-shaped fixtures stay local and never leak via permissive file modes.
"""

from __future__ import annotations

import html
import json
import os
import tempfile
from collections import defaultdict
from pathlib import Path
from typing import Any


def _atomic_write(path: Path, content: str) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    os.chmod(path.parent, 0o700)
    fd, tmp_name = tempfile.mkstemp(prefix=".ellama_dlp_", dir=str(path.parent))
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as handle:
            handle.write(content)
        os.chmod(tmp_name, 0o600)
        os.replace(tmp_name, path)
    except BaseException:
        try:
            os.unlink(tmp_name)
        except OSError:
            pass
        raise


def build_heatmap(records: list[dict[str, Any]]) -> dict[str, Any]:
    """Build 2D heatmap matrix: rows=entity/category, cols=direction/mutation."""
    cells: dict[tuple[str, str], list[dict[str, Any]]] = defaultdict(list)
    row_keys: set[str] = set()
    col_keys: set[str] = set()

    for rec in records:
        col = f"{rec.get('direction', 'output')}/{rec.get('mutation', 'curated')}"
        col_keys.add(col)
        etypes = rec.get("entity_types") or []
        rows = etypes if (rec.get("group") != "clean" and etypes) else [f"[{rec.get('group')}:{rec.get('category', 'general')}]"]
        for row in rows:
            row_keys.add(row)
            cells[(row, col)].append(rec)

    sorted_rows = sorted(row_keys)
    sorted_cols = sorted(col_keys)
    matrix: dict[str, dict[str, dict[str, Any]]] = {}
    for row in sorted_rows:
        matrix[row] = {}
        for col in sorted_cols:
            items = cells.get((row, col), [])
            if not items:
                continue
            total = len(items)
            gate_ok = sum(1 for r in items if r["gate_ok"])
            raw_ok = sum(1 for r in items if r["ok"])
            xfail = sum(1 for r in items if r["group"] == "known_gap" and r["gate_ok"])
            failed_ids = [r["id"] for r in items if not r["gate_ok"]]
            matrix[row][col] = {
                "total": total,
                "gate_passed": gate_ok,
                "raw_ok": raw_ok,
                "xfail": xfail,
                "pass_rate": round(gate_ok / total, 4) if total else 1.0,
                "case_ids": [r["id"] for r in items],
                "failed_ids": failed_ids,
            }

    return {"rows": sorted_rows, "cols": sorted_cols, "matrix": matrix}


def _cell_class(cell: dict[str, Any]) -> str:
    if cell["failed_ids"]:
        return "cell-fail"
    if cell["xfail"] == cell["total"] and cell["total"] > 0:
        return "cell-xfail"
    if cell["gate_passed"] == cell["total"]:
        return "cell-pass"
    return "cell-warn"


def render_html_report(report: dict[str, Any]) -> str:
    """Render self-contained HTML error-map heatmap report."""
    meta = report.get("metadata", {})
    summary = report.get("summary", {})
    records = report.get("records", [])
    heatmap = build_heatmap(records)

    suite = html.escape(str(meta.get("suite", "dlp")))
    version = html.escape(str(meta.get("metrics_version", "3.0")))
    commit = html.escape(str(meta.get("source_commit", "unknown"))[:12])
    cases_hash = html.escape(str(meta.get("cases_sha256", ""))[:16])

    audit_leaks = summary.get("error_class_counts", {}).get("audit_leak", 0)
    fmt_errs = summary.get("error_class_counts", {}).get("format_corruption", 0)
    idem_errs = summary.get("error_class_counts", {}).get("non_idempotent", 0)
    fail_open = summary.get("error_class_counts", {}).get("unsafe_fail_open", 0)

    # 1. Heatmap table.
    col_headers = "".join(f"<th><code>{html.escape(col)}</code></th>" for col in heatmap["cols"])
    hm_rows = []
    for row in heatmap["rows"]:
        tds = [f"<th><code>{html.escape(row)}</code></th>"]
        for col in heatmap["cols"]:
            cell = heatmap["matrix"].get(row, {}).get(col)
            if not cell:
                tds.append("<td class='cell-empty'>&mdash;</td>")
                continue
            cls = _cell_class(cell)
            label = (
                f"XFAIL {cell['xfail']}/{cell['total']}"
                if cls == "cell-xfail"
                else f"{cell['gate_passed']}/{cell['total']}"
            )
            ids_preview = ", ".join(cell["failed_ids"] or cell["case_ids"][:6])
            if len(cell["case_ids"]) > 6 and not cell["failed_ids"]:
                ids_preview += f" (+{len(cell['case_ids']) - 6})"
            tds.append(
                f"<td class='{cls}'>"
                f"<details><summary>{html.escape(label)}</summary>"
                f"<div class='ids'>{html.escape(ids_preview)}</div></details></td>"
            )
        hm_rows.append("<tr>" + "".join(tds) + "</tr>")

    # 2. Error-map coordinates table.
    error_map = summary.get("error_map", {})
    if error_map:
        em_rows = "".join(
            f"<tr><td><code>{html.escape(coord)}</code></td><td>{count}</td></tr>"
            for coord, count in error_map.items()
        )
    else:
        em_rows = "<tr><td colspan='2'>No gate failures recorded.</td></tr>"

    # 3. Case-level table (gate failures first, then known_gap XFAIL, then passes).
    def sort_key(rec: dict[str, Any]) -> tuple[int, str]:
        if not rec["gate_ok"]:
            return (0, rec["id"])
        if rec["group"] == "known_gap":
            return (1, rec["id"])
        return (2, rec["id"])

    case_rows = []
    for rec in sorted(records, key=sort_key):
        if not rec["gate_ok"]:
            badge = "XPASS" if "xpass" in rec["error_classes"] else "FAIL"
            tr_cls = "row-fail"
        elif rec["group"] == "known_gap":
            badge = "XFAIL"
            tr_cls = "row-xfail"
        else:
            badge = "PASS"
            tr_cls = "row-pass"
        err_str = ", ".join(rec.get("error_classes") or []) or "-"
        rules_str = ", ".join(rec.get("findings") or []) or "-"
        case_rows.append(
            f"<tr class='{tr_cls}'>"
            f"<td><code>{html.escape(str(rec['id']))}</code></td>"
            f"<td>{html.escape(str(rec['group']))}</td>"
            f"<td>{html.escape(str(rec['category']))}</td>"
            f"<td><code>{html.escape(str(rec['direction']))}/{html.escape(str(rec.get('mutation', 'curated')))}</code></td>"
            f"<td><strong>{badge}</strong></td>"
            f"<td><code>{html.escape(str(rec.get('actual_action')))}</code></td>"
            f"<td><code>{html.escape(rules_str)}</code></td>"
            f"<td><code>{html.escape(err_str)}</code></td>"
            f"</tr>"
        )

    return f"""<!doctype html>
<html lang="en"><head><meta charset="utf-8">
<title>Ellama DLP Error-Map Report ({suite})</title>
<style>
body{{font-family:system-ui,-apple-system,sans-serif;margin:1.5rem 2rem;color:#111;line-height:1.4}}
h1,h2{{margin-top:1.5rem}}
.meta{{color:#555;font-size:.9rem;margin-bottom:1rem}}
.kpis{{display:grid;grid-template-columns:repeat(auto-fit,minmax(160px,1fr));gap:.75rem;margin:1rem 0}}
.kpi{{border:1px solid #d4d4d8;border-radius:8px;padding:.75rem 1rem;background:#fafafa}}
.kpi .val{{font-size:1.35rem;font-weight:700}}
.kpi .lbl{{font-size:.82rem;color:#555}}
table{{border-collapse:collapse;width:100%;margin:.75rem 0;font-size:.86rem}}
th,td{{border:1px solid #d4d4d8;padding:.35rem .5rem;text-align:left;vertical-align:top}}
thead th{{background:#f4f4f5;position:sticky;top:0}}
.heatmap-wrap{{overflow-x:auto}}
.cell-empty{{color:#aaa;text-align:center}}
.cell-pass{{background:#dcfce7;color:#14532d}}
.cell-warn{{background:#fef9c3;color:#713f12}}
.cell-fail{{background:#fee2e2;color:#7f1d1d;font-weight:600}}
.cell-xfail{{background:#e0f2fe;color:#0c4a6e}}
.ids{{font-size:.75rem;margin-top:.25rem;color:#333;max-width:220px;word-break:break-word}}
.row-fail{{background:#fee2e2}}
.row-xfail{{background:#e0f2fe}}
.row-pass{{background:#f0fdf4}}
code{{font-family:ui-monospace,SFMono-Regular,Menlo,monospace;font-size:.82rem}}
</style></head><body>
<h1>Ellama DLP Invariant Evaluation &mdash; {suite}</h1>
<div class="meta">metrics v{version} &middot; commit <code>{commit}</code> &middot; dataset sha256 <code>{cases_hash}</code></div>
<div class="kpis">
  <div class="kpi"><div class="val">{summary.get('gate_passed', 0)}/{summary.get('total_cases', 0)}</div><div class="lbl">Gate Passed</div></div>
  <div class="kpi"><div class="val">{summary.get('blocker_document_pass_rate', 0.0):.2%}</div><div class="lbl">Blocker Doc Pass</div></div>
  <div class="kpi"><div class="val">{summary.get('clean_preservation_rate', 0.0):.2%}</div><div class="lbl">Clean Preservation</div></div>
  <div class="kpi"><div class="val">{audit_leaks}</div><div class="lbl">Audit Leaks</div></div>
  <div class="kpi"><div class="val">{fmt_errs}</div><div class="lbl">JSON Corruptions</div></div>
  <div class="kpi"><div class="val">{idem_errs}</div><div class="lbl">Pass-2 Regressions</div></div>
  <div class="kpi"><div class="val">{fail_open}</div><div class="lbl">Unsafe Fail-Open</div></div>
</div>
<h2>Heatmap: Entity / Group &times; Direction / Mutation</h2>
<div class="heatmap-wrap">
<table>
<thead><tr><th>Row \\ Col</th>{col_headers}</tr></thead>
<tbody>{"".join(hm_rows)}</tbody>
</table>
</div>
<h2>Error-Map Coordinates (Gate Failures)</h2>
<table>
<thead><tr><th>Coordinate (entity_type &times; direction &times; mutation &times; class)</th><th>Count</th></tr></thead>
<tbody>{em_rows}</tbody>
</table>
<h2>All Cases ({len(records)})</h2>
<table>
<thead><tr><th>Case ID</th><th>Group</th><th>Category</th><th>Surface / Mutation</th><th>Status</th><th>Action</th><th>Rules</th><th>Error Classes</th></tr></thead>
<tbody>{"".join(case_rows)}</tbody>
</table>
</body></html>
"""


def write_report_bundle(report: dict[str, Any], json_path: Path) -> dict[str, Path]:
    """Write JSON summary, JSONL case sidecar, and HTML heatmap atomically (0600)."""
    cases_jsonl_path = json_path.with_suffix(".cases.jsonl")
    html_path = json_path.with_suffix(".html")

    _atomic_write(json_path, json.dumps(report, indent=2, ensure_ascii=False) + "\n")
    _atomic_write(
        cases_jsonl_path,
        "".join(
            json.dumps(rec, ensure_ascii=False, sort_keys=True) + "\n"
            for rec in report.get("records", [])
        ),
    )
    _atomic_write(html_path, render_html_report(report))

    return {
        "json": json_path,
        "cases_jsonl": cases_jsonl_path,
        "html": html_path,
    }
