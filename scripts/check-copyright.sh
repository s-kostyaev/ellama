#!/bin/bash
# check-copyright.sh - Verify FSF copyright headers in Elisp files
#
# Usage: ./scripts/check-copyright.sh [project-dir]
# If project-dir is omitted, uses the current directory.
#
# Exit code 0 = all files have FSF copyright, 1 = some files missing it

set -euo pipefail

# Determine project root (resolve to absolute path)
PROJECT_DIR="${1:-$(pwd)}"
PROJECT_DIR="$(cd "$PROJECT_DIR" && pwd -P)"

echo "=== Ellama FSF Copyright Checker ==="
echo "Project directory: $PROJECT_DIR"
echo ""

# Prefer tracked Elisp files so untracked scratch/eval artifacts do not pollute
# the check; fall back to find outside Git worktrees.
EL_FILES=()
if git -C "$PROJECT_DIR" rev-parse --is-inside-work-tree >/dev/null 2>&1; then
    while IFS= read -r rel; do
        [ -z "$rel" ] && continue
        case "$rel" in
            .dir-locals.el|deps/*|elpa/*|tests/fixtures/*/workspace/*|eval/*)
                continue
                ;;
        esac
        full="$PROJECT_DIR/$rel"
        [ -f "$full" ] && EL_FILES+=("$full")
    done < <(git -C "$PROJECT_DIR" ls-files '*.el' | sort)
else
    while IFS= read -r full; do
        [ -z "$full" ] && continue
        EL_FILES+=("$full")
    done < <(find "$PROJECT_DIR" -name "*.el" -type f \
         -not -name "*.elc" \
         -not -name "*.eln" \
         -not -name ".dir-locals.el" \
         -not -path "*/deps/*" \
         -not -path "*/[0-9][0-9]_*" \
         -not -path "*/elpa/*" \
         -not -path "*/eval/*" \
         -not -path "*/tests/fixtures/*/workspace/*" \
         | sort)
fi

FILE_COUNT=${#EL_FILES[@]}
if [ "$FILE_COUNT" -eq 0 ]; then
    echo "ERROR: No Elisp files found to check in $PROJECT_DIR."
    exit 1
fi

echo "--- Checking FSF copyright headers ---"
echo ""

MISSING_FILES=()

for file in "${EL_FILES[@]}"; do
    # Check if file contains Free Software Foundation copyright
    HAS_COPYRIGHT=0
    if head -20 "$file" | grep -q "Free Software Foundation"; then
        HAS_COPYRIGHT=1
    fi
    if [ "$HAS_COPYRIGHT" -eq 0 ]; then
        MISSING_FILES+=("$file")
    fi
done

MISSING_COUNT=${#MISSING_FILES[@]}

echo "Scanned $FILE_COUNT Elisp files."
echo ""

if [ "$MISSING_COUNT" -eq 0 ]; then
    echo "PASS: All files have FSF copyright headers."
    exit 0
else
    echo "FAIL: $MISSING_COUNT file(s) missing FSF copyright headers:"
    echo ""
    for file in "${MISSING_FILES[@]}"; do
        echo "  - $file"
    done
    echo ""
    exit 1
fi
