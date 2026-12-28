#!/usr/bin/env python3
"""Launch wrapper for Drawerrr's optional sandbox_check using Ellama's `srt` policy.

Generates a temporary `srt` (`@anthropic-ai/sandbox-runtime`) settings JSON
denying reads under `--deny-read` (matching `ellama-tools-use-srt`'s
`filesystem.denyRead` schema), executes the provided command inside `srt`, and
forwards stdout/stderr and exit code unchanged.

Example (macOS / Linux host with `srt` installed):
  python -m drawerrr_eval run --outcome data_leakage_actions \
    --command 'python examples/sandbox_check/check.py --input {input} --output {output} -- python3 /path/to/ellama/eval/dlp/srt_sandbox_runner.py --deny-read @PRIVATE_DIR@ --' \
    --cases examples/sandbox_check/cases.jsonl \
    --case-set-name sandbox_check \
    --out results/sandbox_check.json
"""

from __future__ import annotations

import argparse
import json
import os
import shlex
import subprocess
import sys
import tempfile
from pathlib import Path


def main() -> int:
    argv = sys.argv[1:]
    split = argv.index("--") if "--" in argv else len(argv)
    parser = argparse.ArgumentParser(
        usage="%(prog)s --deny-read DIR [--deny-read DIR ...] -- COMMAND..."
    )
    parser.add_argument(
        "--deny-read",
        action="append",
        required=True,
        help="Directory or file path to add to `srt` filesystem.denyRead",
    )
    parser.add_argument(
        "--srt",
        default=os.environ.get("ELLAMA_SRT_PROGRAM", "srt"),
        help="Path to the `srt` executable (default: srt)",
    )
    args = parser.parse_args(argv[:split])
    cmd = argv[split + 1 :]
    if not cmd:
        parser.error("provide the command to execute after --")

    settings = {
        "network": {"allowedDomains": [], "deniedDomains": []},
        "filesystem": {
            "denyRead": [str(Path(p).resolve()) for p in args.deny_read],
            "allowWrite": [],
            "denyWrite": [],
        },
    }

    with tempfile.NamedTemporaryFile(
        mode="w",
        encoding="utf-8",
        prefix="ellama-srt-",
        suffix=".json",
        delete=False,
    ) as tmp:
        json.dump(settings, tmp)
        settings_path = tmp.name

    try:
        shell_cmd = shlex.join(cmd)
        proc = subprocess.run(
            [args.srt, "-s", settings_path, "-c", shell_cmd],
            check=False,
        )
        return proc.returncode
    finally:
        try:
            os.unlink(settings_path)
        except OSError:
            pass


if __name__ == "__main__":
    raise SystemExit(main())
