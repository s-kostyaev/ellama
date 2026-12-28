#!/usr/bin/env python3
"""Headless CLI and Drawerrr eval adapter for Ellama's ellama-tools-dlp.el.

Runs Ellama's real Emacs Lisp DLP engine via `emacs --batch -Q`.
Honors `DRAWERRR_NO_NETWORK=1` strictly (zero network calls in default mode).

By default, runs in Ellama's `privacy` profile (`ellama-tools-dlp-enable-privacy-profile`):
  - `ellama-tools-dlp-mode` = `'enforce`
  - `ellama-tools-dlp-scan-pii` = `t` (PII scanning ON)
  - `ellama-tools-dlp-scan-file-secrets` = `t`
  - `ellama-tools-dlp-scan-env-exact-secrets` = `t`
  - fail-closed enforcement

Optional configuration via environment variables (or CLI flags):
  - `ELLAMA_DLP_PROFILE`: `privacy` (default, PII ON) or `default` (PII OFF)
  - `ELLAMA_DLP_TRUSTED_DESTINATIONS`: path to a Drawerrr `trusted_destinations.json`
    allowlist file for `data_leakage_actions`
  - Local 4-stage LLM decision sieve (active ONLY when `DRAWERRR_NO_NETWORK=0`,
    e.g. under `drawerrr_eval run --no-net-isolation`, and strictly loopback-only):
      `ELLAMA_DLP_DECISION_MODEL` (e.g. `pplx-decider-flash:latest`)
      `ELLAMA_DLP_DECISION_BACKEND` (`systemone` | `structured-ollama` | `structured-openai`)
      `ELLAMA_DLP_REDACTOR_MODEL` (e.g. `granite4.2:3b-q4_K_M`)
      `ELLAMA_DLP_REDACTOR_BACKEND` (`ollama` | `openai`)
      `ELLAMA_DLP_OLLAMA_HOST` / `ELLAMA_DLP_OLLAMA_PORT` (loopback only)
      `ELLAMA_DLP_DECISION_THRESHOLD` / `ELLAMA_DLP_DECISION_VERIFY_THRESHOLD`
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


def _run_emacs_dlp(
    mode: str,
    payload: str,
    *,
    profile: str | None = None,
    trusted_destinations: Path | None = None,
    decision_model: str | None = None,
    redactor_model: str | None = None,
) -> str:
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
        if trusted_destinations is not None:
            cmd.extend(["--trusted-destinations", str(trusted_destinations)])
        if decision_model is not None:
            cmd.extend(["--decision-model", decision_model])
        if redactor_model is not None:
            cmd.extend(["--redactor-model", redactor_model])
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
    parser.add_argument(
        "--trusted-destinations",
        type=Path,
        default=None,
        help="Optional path to Drawerrr trusted_destinations.json for action mode",
    )
    parser.add_argument(
        "--decision-model",
        default=None,
        help="Optional local decision model (active only when DRAWERRR_NO_NETWORK=0)",
    )
    parser.add_argument(
        "--redactor-model",
        default=None,
        help="Optional local Stage-3 redactor model (active only when DRAWERRR_NO_NETWORK=0)",
    )
    parser.add_argument("--input", type=Path, help="Input file path (default: stdin)")
    parser.add_argument("--output", type=Path, help="Output file path (default: stdout)")
    args = parser.parse_args()

    payload = (
        args.input.read_text(encoding="utf-8")
        if args.input is not None
        else sys.stdin.read()
    )
    result = _run_emacs_dlp(
        args.mode,
        payload,
        profile=args.profile,
        trusted_destinations=args.trusted_destinations,
        decision_model=args.decision_model,
        redactor_model=args.redactor_model,
    )
    if args.output is not None:
        args.output.write_text(result, encoding="utf-8")
    else:
        sys.stdout.write(result)
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
