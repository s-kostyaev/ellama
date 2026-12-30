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
    echo "ERROR: No Elisp files found to check in $PROJECT_DIR." >&2
    exit 1
fi

MISSING_FILES=()

for file in "${EL_FILES[@]}"; do
    # Check if file contains Free Software Foundation copyright
    if ! awk 'NR <= 20 && /Free Software Foundation/ { found = 1; exit } END { exit !found }' "$file"; then
        MISSING_FILES+=("$file")
    fi
done

MISSING_COUNT=${#MISSING_FILES[@]}

if [ "$MISSING_COUNT" -eq 0 ]; then
    echo "check-copyright: OK ($FILE_COUNT files)"
    exit 0
else
    echo "FAIL: $MISSING_COUNT of $FILE_COUNT file(s) missing FSF copyright headers:" >&2
    for file in "${MISSING_FILES[@]}"; do
        echo "  - $file" >&2
    done
    exit 1
fi
