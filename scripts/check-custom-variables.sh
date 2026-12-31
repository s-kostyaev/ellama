#!/bin/bash
# check-custom-variables.sh - Verify defcustom documentation coverage
#
# Usage: ./scripts/check-custom-variables.sh [project-dir]
# If project-dir is omitted, uses the current directory.
#
# Performs two checks:
#   1. Verify all defcustom symbols are documented in README.org
#   2. Verify all documented variables in README.org correspond to defcustoms
#
# Exit code 0 = all checks pass, 1 = discrepancies found

set -euo pipefail

# Determine project root
PROJECT_DIR="${1:-$(pwd)}"
README_FILE="$PROJECT_DIR/README.org"

# Validate README.org exists
if [ ! -f "$README_FILE" ]; then
    echo "ERROR: README.org not found at $README_FILE" >&2
    exit 1
fi

# Create temp files for symbol lists
DEF_CUSTOM_FILE=$(mktemp)
DEF_VAR_FILE=$(mktemp)
DOCUMENTED_FILE=$(mktemp)
TMP_RAW_DOCS=$(mktemp)
DOC_LIST_ITEMS=$(mktemp)

trap "rm -f '$DEF_CUSTOM_FILE' '$DEF_VAR_FILE' '$DOCUMENTED_FILE' '$TMP_RAW_DOCS' '$DOC_LIST_ITEMS'" EXIT

# --- Step 1: Extract defcustom symbols from .el files ---
python3 - "$PROJECT_DIR" <<'PYEOF' | grep -v '\-template$' | sort -u > "$DEF_CUSTOM_FILE"
import pathlib, re, sys
root = pathlib.Path(sys.argv[1])
pat = re.compile(r"\(defcustom\s+([a-zA-Z0-9_-]+)")
for p in sorted(root.glob("*.el")):
    if p.name == ".dir-locals.el":
        continue
    for m in pat.finditer(p.read_text(encoding="utf-8", errors="ignore")):
        print(m.group(1))
PYEOF

python3 - "$PROJECT_DIR" <<'PYEOF' | sort -u > "$DEF_VAR_FILE"
import pathlib, re, sys
root = pathlib.Path(sys.argv[1])
pat = re.compile(r"\((?:defcustom|defvar|defvar-local)\s+([a-zA-Z0-9_-]+)")
for p in sorted(root.glob("*.el")):
    if p.name == ".dir-locals.el":
        continue
    for m in pat.finditer(p.read_text(encoding="utf-8", errors="ignore")):
        print(m.group(1))
PYEOF

DEF_COUNT=$(wc -l < "$DEF_CUSTOM_FILE" | tr -d ' ')

# --- Step 2: Extract documented variables from README.org Configuration section ---
CONFIG_SECTION_RANGE=""
if command -v oq >/dev/null 2>&1; then
    CONFIG_SECTION_RANGE=$(oq "$README_FILE" ".section('Configuration')" 2>/dev/null | head -1 || true)
fi

START_LINE=""
END_LINE=""
if [ -n "$CONFIG_SECTION_RANGE" ]; then
    START_LINE=$(echo "$CONFIG_SECTION_RANGE" | sed -n 's/.*lines \([0-9][0-9]*\):.*/\1/p')
    END_LINE=$(echo "$CONFIG_SECTION_RANGE" | sed -n 's/.*lines [0-9][0-9]*:\([0-9][0-9]*\)).*/\1/p')
fi

# Extract Configuration section text
if [ -n "$START_LINE" ] && [ -n "$END_LINE" ]; then
    CONFIG_SECTION=$(sed -n "${START_LINE},${END_LINE}p" "$README_FILE")
else
    CONFIG_SECTION=$(sed -n '/^\* Configuration$/,/^\* /p' "$README_FILE")
fi

# Extract all ~ellama-variablename~ mentions for Check 1, and list-item headings
# ("- ~ellama-...~:") for Check 2 so stale removed defcustoms are caught.
echo "$CONFIG_SECTION" \
    | grep -oE '~ellama-[a-zA-Z0-9_-]+~' \
    | sed 's/~//g' \
    | grep -v '\-template$' \
    | sort -u > "$TMP_RAW_DOCS" || true

echo "$CONFIG_SECTION" \
    | sed -n 's/^[[:space:]]*- ~\(ellama-[a-zA-Z0-9_-]*\)~:.*/\1/p' \
    | grep -v '\-template$' \
    | sort -u > "$DOC_LIST_ITEMS" || true

# Filter raw mentions to actual defcustoms for Check 1
while IFS= read -r var; do
    [ -z "$var" ] && continue
    if grep -qx "$var" "$DEF_CUSTOM_FILE"; then
        echo "$var" >> "$DOCUMENTED_FILE"
    fi
done < "$TMP_RAW_DOCS"
sort -u -o "$DOCUMENTED_FILE" "$DOCUMENTED_FILE"

DOC_COUNT=$(wc -l < "$DOCUMENTED_FILE" | tr -d ' ')

# --- Step 3: Compare and report ---
UNDOCUMENTED=$(comm -23 "$DEF_CUSTOM_FILE" "$DOCUMENTED_FILE")
NO_DEF_CUSTOM=$(comm -23 "$DOC_LIST_ITEMS" "$DEF_VAR_FILE")

if [ -n "$UNDOCUMENTED" ] || [ -n "$NO_DEF_CUSTOM" ]; then
    if [ -n "$UNDOCUMENTED" ]; then
        UNDOCUMENTED_COUNT=$(echo "$UNDOCUMENTED" | wc -l | tr -d ' ')
        echo "FAIL: $UNDOCUMENTED_COUNT defcustom symbol(s) NOT documented in README.org:" >&2
        echo "$UNDOCUMENTED" | sed 's/^/  - /' >&2
    fi
    if [ -n "$NO_DEF_CUSTOM" ]; then
        NO_DEF_CUSTOM_COUNT=$(echo "$NO_DEF_CUSTOM" | wc -l | tr -d ' ')
        echo "FAIL: $NO_DEF_CUSTOM_COUNT documented variable(s) do NOT correspond to defcustom/defvar:" >&2
        echo "$NO_DEF_CUSTOM" | sed 's/^/  - /' >&2
    fi
    exit 1
fi

echo "check-custom-variables: OK ($DEF_COUNT defcustoms, $DOC_COUNT documented)"
exit 0
