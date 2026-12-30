#!/bin/bash
# check-transient-dup-keys.sh - Check transient menus for duplicate keys
#
# Usage: ./scripts/check-transient-dup-keys.sh [project-dir]
# If project-dir is omitted, uses the current directory.
#
# Exit code 0 = no duplicates found, 1 = duplicates found or error

set -euo pipefail

# Determine project root (resolve to absolute path)
PROJECT_DIR="${1:-$(pwd)}"
PROJECT_DIR="$(cd "$PROJECT_DIR" && pwd)"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
TRANSIENT_FILE="$PROJECT_DIR/ellama-transient.el"

# Validate ellama-transient.el exists
if [ ! -f "$TRANSIENT_FILE" ]; then
    echo "ERROR: ellama-transient.el not found at $TRANSIENT_FILE" >&2
    exit 1
fi

# Validate Elisp script exists
if [ ! -f "$SCRIPT_DIR/check-transient-dup-keys.el" ]; then
    echo "ERROR: Elisp script not found at $SCRIPT_DIR/check-transient-dup-keys.el" >&2
    exit 1
fi

# Create temp file for output
OUTPUT_FILE=$(mktemp)

trap "rm -f '$OUTPUT_FILE'" EXIT

# Run Emacs in batch mode to check for duplicate keys
if ! ELLAMA_DIR="$PROJECT_DIR" emacs -Q -batch \
	     -l "$SCRIPT_DIR/check-transient-dup-keys.el" \
	     > "$OUTPUT_FILE" 2>&1; then
    echo "ERROR: check-transient-dup-keys failed during Emacs execution:" >&2
    cat "$OUTPUT_FILE" >&2
    exit 1
fi

# Check if any duplicates were found
if [ -s "$OUTPUT_FILE" ] && grep -q '^=== ' "$OUTPUT_FILE"; then
    echo "FAIL: Duplicate keys found in transient menus:" >&2
    awk '/^=== /{show=1} show' "$OUTPUT_FILE" >&2
    exit 1
fi

MENU_COUNT=$(sed -n 's/^Parsed [0-9]* forms, found \([0-9]*\) transient-define-prefix definitions$/\1/p' "$OUTPUT_FILE" | tail -n 1)
echo "check-transient-dup-keys: OK (${MENU_COUNT:-0} menus)"
exit 0
