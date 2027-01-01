#!/bin/sh
set -eu

check_elisp=false
check_ast=false
ast_scan_all=false
check_readme=false
check_news=false
elisp_files=
ast_files=
max_failure_lines=${ELLAMA_CHECK_FAILURE_LINES:-80}

append_file() {
	files=$1
	file=$2
	if [ -n "$files" ]; then
		printf '%s %s' "$files" "$file"
	else
		printf '%s' "$file"
	fi
}

for file in "$@"
do
	case "$file" in
		"$PWD"/*) rel=${file#"$PWD"/} ;;
		*) rel=$file ;;
	esac

	case "$rel" in
		*.el)
			check_elisp=true
			check_ast=true
			elisp_files=$(append_file "$elisp_files" "$rel")
			ast_files=$(append_file "$ast_files" "$rel")
			;;
		sgconfig.yml|rules/*.yml|rule-tests/*.yml)
			check_ast=true
			ast_scan_all=true
			ast_files=$(append_file "$ast_files" "$rel")
			;;
		README.org)
			check_readme=true
			;;
		NEWS.org)
			check_news=true
			;;
	esac
done

report_changes() {
	target=$1
	shift
	changed=$(git diff --name-only -- "$@" || true)
	if [ -z "$changed" ]; then
		return 0
	fi

	if [ "${ELLAMA_BLOCK_ON_CHECK_CHANGES:-}" = 1 ]; then
		cat >&2 <<EOF
CHECK FAILED: make $target modified tracked files.
Modified files:
$changed

Next action:
1. Inspect the diff with: git diff -- $(printf '%s' "$changed" | tr '\n' ' ')
2. Stage and commit the updates, then retry the push.
EOF
		exit 1
	fi

	printf 'Note: make %s updated files on disk:\n%s\n' "$target" "$changed"
}

run_check() {
	target=$1
	label=$2
	shift 2
	output=$(mktemp)
	printf '%s\n' "Running make $target for $label..."
	if make "$target" >"$output" 2>&1; then
		rm -f "$output"
		printf '%s\n' "$target passed for $label."
	else
		status=$?
		total_lines=$(wc -l <"$output" | tr -d ' ')
		printf 'CHECK FAILED: make %s (for %s, exit %s)\n' "$target" "$label" "$status" >&2
		if [ "$total_lines" -gt "$max_failure_lines" ]; then
			printf 'Relevant output (last %s of %s lines; full log kept at %s):\n\n' \
				"$max_failure_lines" "$total_lines" "$output" >&2
			tail -n "$max_failure_lines" "$output" >&2
		else
			printf 'Relevant output:\n\n' >&2
			cat "$output" >&2
			rm -f "$output"
		fi
		printf '\nNext action:\n1. Fix the diagnostic reported above.\n2. Re-run: make %s\n' "$target" >&2
		exit "$status"
	fi
	report_changes "$target" "$@"
}

ensure_ast_grammar() {
	label=$1
	grammar_output=$(mktemp)
	status=0
	./scripts/ensure-ast-grep-grammars.sh --langs elisp >"$grammar_output" 2>&1 || status=$?
	if [ "$status" -eq 0 ]; then
		rm -f "$grammar_output"
		return 0
	fi
	if [ "$status" -eq 3 ]; then
		printf '%s\n' "Note: ast-grep elisp grammar unavailable (offline or missing C compiler; exit 3); skipping make check-ast for $label." >&2
		cat "$grammar_output" >&2
		printf '%s\n' "Next action: run ./scripts/ensure-ast-grep-grammars.sh --langs elisp once online, or set AST_GREP_PREBUILT_DIR / AST_GREP_GRAMMAR_CACHE." >&2
		rm -f "$grammar_output"
		return 3
	fi
	cat "$grammar_output" >&2
	rm -f "$grammar_output"
	return "$status"
}

if [ "$check_elisp" = true ]; then
	run_check check-elisp "$elisp_files" '*.el' 'tests/*.el'
fi

if [ "$check_ast" = true ]; then
	if command -v ast-grep >/dev/null 2>&1; then
		ast_target=$ast_files
		if [ "$ast_scan_all" = true ] || [ -z "$ast_target" ]; then
			ast_target=.
		fi
		grammar_status=0
		ensure_ast_grammar "$ast_files" || grammar_status=$?
		if [ "$grammar_status" -eq 0 ]; then
			(
				AST_GREP_FILES=$ast_target
				AST_GREP_MIN_SEVERITY=error
				export AST_GREP_FILES AST_GREP_MIN_SEVERITY
				run_check check-ast "$ast_files" '*.el' 'sgconfig.yml' 'rules/*.yml' 'rule-tests/*.yml'
			)
		elif [ "$grammar_status" -ne 3 ]; then
			exit "$grammar_status"
		fi
	else
		printf '%s\n' "Note: ast-grep not installed; skipping make check-ast for $ast_files."
	fi
fi

if [ "$check_readme" = true ]; then
	run_check check-readme README.org README.org ellama.texi ellama.info
fi

if [ "$check_news" = true ]; then
	run_check check-news NEWS.org NEWS.org
fi
