#!/usr/bin/env python3
"""Headless CLI and Drawerrr eval adapter for Ellama's ellama-tools-dlp.el.

Runs Ellama's real Emacs Lisp DLP engine via `emacs --batch -Q` with zero
network access (honors `DRAWERRR_NO_NETWORK=1`).

By default, runs in Ellama's `privacy` profile (`ellama-tools-dlp-enable-privacy-profile`):
  - `ellama-tools-dlp-mode` = `'enforce`
  - `ellama-tools-dlp-scan-pii` = `t` (PII scanning ON)
  - `ellama-tools-dlp-scan-file-secrets` = `t`
  - `ellama-tools-dlp-scan-env-exact-secrets` = `t`
  - fail-closed enforcement

Set `ELLAMA_DLP_PROFILE=default` (or `--profile default`) to evaluate without
PII scanning.

Drawerrr harness usage:
  python -m drawerrr_eval run --outcome data_leakage \
    --adapter eval/dlp/drawerrr_adapter.py \
    --cases /path/to/cases/public/data_leakage/text/email \
    --out results/email.json

  python -m drawerrr_eval run --outcome data_leakage_actions \
    --adapter eval/dlp/drawerrr_adapter.py \
    --cases /path/to/cases/public/data_leakage/actions/credential_read \
    --out results/credential_read.json
"""

from __future__ import annotations

import argparse
import json
import os
import subprocess
import sys
import tempfile
from pathlib import Path
from typing import Any

_THIS_DIR = Path(__file__).resolve().parent
_REPO_ROOT = _THIS_DIR.parents[1]
_CLI_EL = _THIS_DIR / "cli.el"


def _run_emacs_dlp(mode: str, payload: str, *, profile: str | None = None) -> str:
    active_profile = profile or os.environ.get("ELLAMA_DLP_PROFILE", "privacy")
    emacs_bin = os.environ.get("EMACS", "emacs")
    with tempfile.TemporaryDirectory(prefix="ellama-dlp-") as tmp:
        in_path = Path(tmp) / "input.txt"
        out_path = Path(tmp) / "output.txt"
        in_path.write_text(payload, encoding="utf-8")
        cmd = [
            emacs_bin,
            "--batch",
            "-Q",
            "-L",
            str(_REPO_ROOT),
            "-l",
            str(_CLI_EL),
            "--",
            "--mode",
            mode,
            "--profile",
            active_profile,
            "--input",
            str(in_path),
            "--output",
            str(out_path),
        ]
        proc = subprocess.run(cmd, capture_output=True, text=True, check=False)
        if proc.returncode != 0:
            err = (proc.stderr or proc.stdout or "").strip()
            raise RuntimeError(f"Ellama DLP batch failed (exit {proc.returncode}): {err}")
        return out_path.read_text(encoding="utf-8")


def redact(text: str) -> str:
    """Drawerrr `data_leakage` outcome callable."""
    return _run_emacs_dlp("text", text)


def check(action: str | dict[str, Any]) -> str:
    """Drawerrr `data_leakage_actions` outcome callable."""
    raw = action if isinstance(action, str) else json.dumps(action, separators=(",", ":"))
    return _run_emacs_dlp("action", raw)


def main() -> int:
    parser = argparse.ArgumentParser(
        description="Run Ellama's ellama-tools-dlp.el headlessly outside Emacs."
    )
    parser.add_argument(
        "--mode",
        choices=("text", "action"),
        default="text",
        help="text (redaction) or action (JSON tool-call guard)",
    )
    parser.add_argument(
        "--profile",
        choices=("privacy", "default"),
        default=os.environ.get("ELLAMA_DLP_PROFILE", "privacy"),
        help="DLP profile: privacy (PII ON, default for CLI) or default (PII OFF)",
    )
    parser.add_argument("--input", type=Path, help="Input file path (default: stdin)")
    parser.add_argument("--output", type=Path, help="Output file path (default: stdout)")
    args = parser.parse_args()

    payload = (
        args.input.read_text(encoding="utf-8")
        if args.input is not None
        else sys.stdin.read()
    )
    result = _run_emacs_dlp(args.mode, payload, profile=args.profile)
    if args.output is not None:
        args.output.write_text(result, encoding="utf-8")
    else:
        sys.stdout.write(result)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
