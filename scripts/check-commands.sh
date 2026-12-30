#!/bin/bash
# check-commands.sh - Verify interactive command documentation coverage
#
# Usage: ./scripts/check-commands.sh [project-dir]
# If project-dir is omitted, uses the current directory.
#
# Performs two checks:
#   1. Verify all public commands are documented in README.org
#   2. Verify all documented commands in README.org correspond to real commands
#
# Exit code 0 = all checks pass, 1 = discrepancies found

set -euo pipefail

# Determine project root (resolve to absolute path)
PROJECT_DIR="${1:-$(pwd)}"
PROJECT_DIR="$(cd "$PROJECT_DIR" && pwd)"
README_FILE="$PROJECT_DIR/README.org"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"

# Validate README.org exists
if [ ! -f "$README_FILE" ]; then
    echo "ERROR: README.org not found at $README_FILE" >&2
    exit 1
fi

# Validate Elisp extraction script exists
if [ ! -f "$SCRIPT_DIR/extract-commands.el" ]; then
    echo "ERROR: Elisp extraction script not found at $SCRIPT_DIR/extract-commands.el" >&2
    exit 1
fi

# Create temp files
CMD_FILE=$(mktemp)
DOCUMENTED_FILE=$(mktemp)
TMP_RAW_DOCS=$(mktemp)
ERR_FILE=$(mktemp)

trap "rm -f '$CMD_FILE' '$DOCUMENTED_FILE' '$TMP_RAW_DOCS' '$ERR_FILE'" EXIT

# --- Step 1: Extract public commands using Emacs batch mode ---
if ! ELLAMA_DIR="$PROJECT_DIR" emacs -Q -batch -l "$SCRIPT_DIR/extract-commands.el" 2>"$ERR_FILE" > "$CMD_FILE"; then
    echo "ERROR: Failed to extract public commands:" >&2
    cat "$ERR_FILE" >&2
    exit 1
fi
CMD_COUNT=$(wc -l < "$CMD_FILE" | tr -d ' ')

# --- Step 2: Extract documented commands from README.org Commands section ---
COMMANDS_SECTION_RANGE=""
if command -v oq >/dev/null 2>&1; then
    COMMANDS_SECTION_RANGE=$(oq "$README_FILE" ".section('Commands')" 2>/dev/null | head -1 || true)
fi

START_LINE=""
END_LINE=""
if [ -n "$COMMANDS_SECTION_RANGE" ]; then
    START_LINE=$(echo "$COMMANDS_SECTION_RANGE" | sed -n 's/.*lines \([0-9][0-9]*\):.*/\1/p')
    END_LINE=$(echo "$COMMANDS_SECTION_RANGE" | sed -n 's/.*lines [0-9][0-9]*:\([0-9][0-9]*\)).*/\1/p')
fi

# Extract lines from Commands section
if [ -n "$START_LINE" ] && [ -n "$END_LINE" ]; then
    sed -n "${START_LINE},${END_LINE}p" "$README_FILE" \
        | grep -oE '~ellama-[a-zA-Z0-9_-]+~' \
        | sed 's/~//g' \
        | sort -u > "$TMP_RAW_DOCS" || true
else
    sed -n '/^\* Commands$/,/^\* /p' "$README_FILE" \
        | grep -oE '~ellama-[a-zA-Z0-9_-]*~' \
        | sed 's/~//g' \
        | sort -u > "$TMP_RAW_DOCS" || true
fi

sort -u "$TMP_RAW_DOCS" > "$DOCUMENTED_FILE"
DOCUMENTED_COUNT=$(wc -l < "$DOCUMENTED_FILE" | tr -d ' ')

# --- Step 3: Compare and report ---
UNDOCUMENTED=$(comm -23 "$CMD_FILE" "$DOCUMENTED_FILE")
EXTRA=$(comm -13 "$CMD_FILE" "$DOCUMENTED_FILE")

if [ -n "$UNDOCUMENTED" ] || [ -n "$EXTRA" ]; then
    if [ -n "$UNDOCUMENTED" ]; then
        echo "ERROR: Public commands NOT documented in README.org:" >&2
        echo "$UNDOCUMENTED" | sed 's/^/  - /' >&2
    fi
    if [ -n "$EXTRA" ]; then
        echo "ERROR: Commands documented in README.org that do not exist:" >&2
        echo "$EXTRA" | sed 's/^/  - /' >&2
    fi
    echo "FAIL: Command documentation coverage issues detected ($CMD_COUNT public, $DOCUMENTED_COUNT documented)." >&2
    exit 1
fi

echo "check-commands: OK ($CMD_COUNT commands)"
exit 0
