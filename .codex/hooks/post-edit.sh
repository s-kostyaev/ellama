#!/bin/sh
set -eu

file=${ELLAMA_FILE_NAME:-}

if [ -z "$file" ]; then
	cat >&2 <<'EOF'
Missing ELLAMA_FILE_NAME for edit hook.
Next action: set ELLAMA_FILE_NAME=<path> or run: sh .codex/hooks/check-files.sh <path>
EOF
	exit 1
fi

sh .codex/hooks/check-files.sh "$file"
