#!/usr/bin/env bash
# Provision Tree-sitter shared libraries for ast-grep custom languages
# (ocaml, ocamli, elisp) with an immutable commit-SHA-keyed per-platform cache.
#
# Supply-chain & cache hygiene:
#   - Source builds pin immutable 40-char commit SHAs (never mutable tags) and
#     verify `git rev-parse HEAD` before compiling.
#   - Compiled libraries are built in a temporary directory, checked for the
#     expected `tree_sitter_<sym>` export, and moved atomically into
#     `$CACHE_ROOT/<os>-<arch>/<group>-<short_sha>/libtree-sitter-<lib>.<ext>`.
#   - Optional prebuilt directories (`--prebuilt-dir` / `--allow-prebuilt`) are
#     never written into the SHA-keyed source cache; matching `.<native_ext>`
#     libraries are symbol-checked and linked directly into `--dest`.
#   - Destination files use a uniform `.so` filename inside `--dest` so one
#     `sgconfig.yml` `libraryPath` works on both macOS (Mach-O) and Linux (ELF).
#
# Exit codes:
#   0  Success
#   2  Invalid CLI usage
#   3  Environment blocker (network/git clone or missing compiler)
#   1  Build or verification error

set -euo pipefail

DEST_DIR=".ast-grep/parsers"
LANGS_CSV="ocaml,ocamli,elisp"
COPY_MODE=0
DRY_RUN=0
FORCE_BUILD=0
ALLOW_PREBUILT=0
PREBUILT_DIR="${AST_GREP_PREBUILT_DIR:-}"
PRINT_CACHE_KEY=0
CC_BIN="${CC:-cc}"

# Pinned immutable upstream commit SHAs
OCAML_REPO="${OCAML_GRAMMAR_REPO:-https://github.com/tree-sitter/tree-sitter-ocaml.git}"
OCAML_COMMIT="${OCAML_GRAMMAR_COMMIT:-0cc270ff90ca09c29d0f2f9dec69ddfef55a3eff}" # v0.24.2
ELISP_REPO="${ELISP_GRAMMAR_REPO:-https://github.com/Wilfred/tree-sitter-elisp.git}"
ELISP_COMMIT="${ELISP_GRAMMAR_COMMIT:-6c90728516072d3f2172ffd390317d34bf0e4b47}" # 1.5.0

OS_NAME="$(uname -s)"
ARCH_NAME="$(uname -m)"
PLATFORM="${OS_NAME}-${ARCH_NAME}"
CACHE_ROOT="${AST_GREP_GRAMMAR_CACHE:-${XDG_CACHE_HOME:-$HOME/.cache}/ast-grep-grammars}"

usage() {
  cat <<'EOF'
Usage: ensure_grammars.sh [OPTIONS]

Options:
  --langs LIST       Comma-separated subset of: ocaml,ocamli,elisp (default: all)
  --dest DIR         Destination directory (default: .ast-grep/parsers)
  --cache-dir DIR    Persistent SHA-keyed cache root (default: $XDG_CACHE_HOME/ast-grep-grammars)
  --prebuilt-dir DIR Optional local directory of prebuilt .<native_ext> libs (linked directly, never cached)
  --allow-prebuilt   Allow linking local Emacs tree-sitter libs directly into --dest (never cached)
  --copy             Copy libraries into --dest instead of symlinking
  --dry-run          Print planned actions without writing files or compiling
  --force-build      Bypass cache and recompile from pinned commit SHA into cache
  --print-cache-key  Print deterministic cache key scoped to --langs and exit
  -h, --help         Show this help message

Environment:
  AST_GREP_GRAMMAR_CACHE  Override persistent cache root
  AST_GREP_PREBUILT_DIR   Optional prebuilt directory (implies --allow-prebuilt, never written to cache)
  CC                      C compiler for source builds (default: cc)
EOF
}

require_value() {
  if [[ "$2" -lt 2 ]]; then
    echo "Missing value for option: $1" >&2
    usage >&2
    exit 2
  fi
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --langs)
      require_value "$1" "$#"
      LANGS_CSV="$2"
      shift 2
      ;;
    --dest)
      require_value "$1" "$#"
      DEST_DIR="$2"
      shift 2
      ;;
    --cache-dir)
      require_value "$1" "$#"
      CACHE_ROOT="$2"
      shift 2
      ;;
    --prebuilt-dir)
      require_value "$1" "$#"
      PREBUILT_DIR="$2"
      ALLOW_PREBUILT=1
      shift 2
      ;;
    --allow-prebuilt)
      ALLOW_PREBUILT=1
      shift
      ;;
    --copy)
      COPY_MODE=1
      shift
      ;;
    --dry-run)
      DRY_RUN=1
      shift
      ;;
    --force-build)
      FORCE_BUILD=1
      shift
      ;;
    --print-cache-key)
      PRINT_CACHE_KEY=1
      shift
      ;;
    -h|--help)
      usage
      exit 0
      ;;
    *)
      echo "Unknown argument: $1" >&2
      usage >&2
      exit 2
      ;;
  esac
done

case "$OS_NAME" in
  Darwin) NATIVE_EXT="dylib" ;;
  Linux)  NATIVE_EXT="so" ;;
  *)
    echo "Unsupported OS: $OS_NAME" >&2
    exit 1
    ;;
esac

if [[ -n "$PREBUILT_DIR" ]]; then
  ALLOW_PREBUILT=1
fi

WANT_OCAML=0
WANT_OCAMLI=0
WANT_ELISP=0

IFS=',' read -r -a REQUESTED_LANGS <<< "$LANGS_CSV"
for raw_lang in "${REQUESTED_LANGS[@]}"; do
  lang="${raw_lang//[[:space:]]/}"
  case "$lang" in
    ocaml)  WANT_OCAML=1 ;;
    ocamli|ocaml-interface) WANT_OCAMLI=1 ;;
    elisp)  WANT_ELISP=1 ;;
    "")     ;;
    *)
      echo "Unsupported language '$lang'. Expected one of: ocaml, ocamli, elisp" >&2
      exit 2
      ;;
  esac
done

if [[ "$WANT_OCAML" -eq 0 && "$WANT_OCAMLI" -eq 0 && "$WANT_ELISP" -eq 0 ]]; then
  echo "No languages selected." >&2
  exit 2
fi

OCAML_SHORT="${OCAML_COMMIT:0:12}"
ELISP_SHORT="${ELISP_COMMIT:0:12}"

if [[ "$PRINT_CACHE_KEY" -eq 1 ]]; then
  key="ast-grep-grammars-${PLATFORM}"
  if [[ "$WANT_OCAML" -eq 1 || "$WANT_OCAMLI" -eq 1 ]]; then
    key="${key}-ocaml-${OCAML_SHORT}"
  fi
  if [[ "$WANT_ELISP" -eq 1 ]]; then
    key="${key}-elisp-${ELISP_SHORT}"
  fi
  printf '%s\n' "$key"
  exit 0
fi

run_cmd() {
  if [[ "$DRY_RUN" -eq 1 ]]; then
    printf '[dry-run]'
    printf ' %q' "$@"
    printf '\n'
  else
    "$@"
  fi
}

symbol_for() {
  case "$1" in
    ocaml)           printf 'tree_sitter_ocaml\n' ;;
    ocaml-interface) printf 'tree_sitter_ocaml_interface\n' ;;
    elisp)           printf 'tree_sitter_elisp\n' ;;
  esac
}

verify_library_symbol() {
  local lib_path="$1"
  local expected_sym="$2"
  if [[ "$DRY_RUN" -eq 1 ]]; then
    return 0
  fi
  if ! command -v nm >/dev/null 2>&1; then
    return 0
  fi
  local nm_out=""
  if [[ "$OS_NAME" == "Darwin" ]]; then
    nm_out="$(nm -gU "$lib_path" 2>/dev/null || true)"
  else
    nm_out="$(nm -D --defined-only "$lib_path" 2>/dev/null || true)"
  fi
  if ! printf '%s\n' "$nm_out" | grep -Eq "(^|[[:space:]])_?${expected_sym}$"; then
    echo "ERROR: $lib_path does not export required symbol ${expected_sym}" >&2
    return 1
  fi
}

cache_path_for() {
  local lib_name="$1"
  case "$lib_name" in
    ocaml|ocaml-interface)
      printf '%s/%s/ocaml-%s/libtree-sitter-%s.%s\n' \
        "$CACHE_ROOT" "$PLATFORM" "$OCAML_SHORT" "$lib_name" "$NATIVE_EXT"
      ;;
    elisp)
      printf '%s/%s/elisp-%s/libtree-sitter-%s.%s\n' \
        "$CACHE_ROOT" "$PLATFORM" "$ELISP_SHORT" "$lib_name" "$NATIVE_EXT"
      ;;
  esac
}

find_prebuilt() {
  local lib_name="$1"
  local expected_sym dir candidate
  expected_sym="$(symbol_for "$lib_name")"
  local search_dirs=()

  if [[ -n "$PREBUILT_DIR" ]]; then
    search_dirs+=("$PREBUILT_DIR")
  else
    search_dirs+=("$HOME/.emacs.d/tree-sitter" "$HOME/.config/emacs/tree-sitter")
  fi

  for dir in "${search_dirs[@]}"; do
    [[ -d "$dir" ]] || continue
    candidate="$dir/libtree-sitter-${lib_name}.${NATIVE_EXT}"
    if [[ -f "$candidate" ]] && verify_library_symbol "$candidate" "$expected_sym" 2>/dev/null; then
      printf '%s\n' "$candidate"
      return 0
    fi
  done
  return 1
}

link_or_copy_to_dest() {
  local src_file="$1"
  local dest_file="$2"
  if [[ "$COPY_MODE" -eq 1 ]]; then
    run_cmd cp -f "$src_file" "$dest_file"
  else
    run_cmd ln -sfn "$src_file" "$dest_file"
  fi
}

fetch_pinned_commit() {
  local repo_url="$1"
  local commit_sha="$2"
  local target_dir="$3"

  run_cmd mkdir -p "$target_dir"
  run_cmd git -C "$target_dir" init -q
  run_cmd git -C "$target_dir" remote add origin "$repo_url"
  if ! run_cmd git -C "$target_dir" fetch --depth 1 origin "$commit_sha"; then
    echo "ERROR: Failed to fetch ${repo_url} @ ${commit_sha} (offline or unreachable)." >&2
    exit 3
  fi
  run_cmd git -C "$target_dir" checkout -q --detach FETCH_HEAD
  if [[ "$DRY_RUN" -eq 0 ]]; then
    local actual_sha
    actual_sha="$(git -C "$target_dir" rev-parse HEAD)"
    if [[ "$actual_sha" != "$commit_sha" ]]; then
      echo "ERROR: Commit mismatch for ${repo_url}: expected ${commit_sha}, got ${actual_sha}" >&2
      exit 1
    fi
  fi
}

install_built_to_cache() {
  local built_file="$1"
  local cache_file="$2"
  local expected_sym="$3"
  verify_library_symbol "$built_file" "$expected_sym"
  run_cmd mkdir -p "$(dirname "$cache_file")"
  run_cmd mv -f "$built_file" "$cache_file"
}

compile_ocaml_into_cache() {
  local need_ocaml="$1"
  local need_interface="$2"
  local workdir="$3"
  local src_dir="$workdir/tree-sitter-ocaml"

  echo "Fetching tree-sitter-ocaml @ ${OCAML_SHORT}..."
  fetch_pinned_commit "$OCAML_REPO" "$OCAML_COMMIT" "$src_dir"

  if [[ "$need_ocaml" -eq 1 ]]; then
    local cache_file tmp_out
    cache_file="$(cache_path_for ocaml)"
    tmp_out="$workdir/libtree-sitter-ocaml.${NATIVE_EXT}"
    echo "Compiling ocaml grammar -> $cache_file"
    run_cmd "$CC_BIN" -shared -fPIC -O2 \
      -I "$src_dir/grammars/ocaml/src" \
      -I "$src_dir/common" \
      "$src_dir/grammars/ocaml/src/parser.c" \
      "$src_dir/grammars/ocaml/src/scanner.c" \
      -o "$tmp_out"
    install_built_to_cache "$tmp_out" "$cache_file" "tree_sitter_ocaml"
  fi

  if [[ "$need_interface" -eq 1 ]]; then
    local cache_file tmp_out
    cache_file="$(cache_path_for ocaml-interface)"
    tmp_out="$workdir/libtree-sitter-ocaml-interface.${NATIVE_EXT}"
    echo "Compiling ocaml-interface grammar -> $cache_file"
    run_cmd "$CC_BIN" -shared -fPIC -O2 \
      -I "$src_dir/grammars/interface/src" \
      -I "$src_dir/common" \
      "$src_dir/grammars/interface/src/parser.c" \
      "$src_dir/grammars/interface/src/scanner.c" \
      -o "$tmp_out"
    install_built_to_cache "$tmp_out" "$cache_file" "tree_sitter_ocaml_interface"
  fi
}

compile_elisp_into_cache() {
  local workdir="$1"
  local src_dir="$workdir/tree-sitter-elisp"
  local cache_file tmp_out
  cache_file="$(cache_path_for elisp)"
  tmp_out="$workdir/libtree-sitter-elisp.${NATIVE_EXT}"

  echo "Fetching tree-sitter-elisp @ ${ELISP_SHORT}..."
  fetch_pinned_commit "$ELISP_REPO" "$ELISP_COMMIT" "$src_dir"
  echo "Compiling elisp grammar -> $cache_file"
  run_cmd "$CC_BIN" -shared -fPIC -O2 \
    -I "$src_dir/src" \
    "$src_dir/src/parser.c" \
    -o "$tmp_out"
  install_built_to_cache "$tmp_out" "$cache_file" "tree_sitter_elisp"
}

run_cmd mkdir -p "$DEST_DIR"

BUILD_OCAML=0
BUILD_OCAMLI=0
BUILD_ELISP=0

ACTIVE_LIBS=()
[[ "$WANT_OCAML" -eq 1 ]] && ACTIVE_LIBS+=("ocaml")
[[ "$WANT_OCAMLI" -eq 1 ]] && ACTIVE_LIBS+=("ocaml-interface")
[[ "$WANT_ELISP" -eq 1 ]] && ACTIVE_LIBS+=("elisp")

RESOLVED_SOURCES=()

for lib in "${ACTIVE_LIBS[@]}"; do
  cache_file="$(cache_path_for "$lib")"
  expected_sym="$(symbol_for "$lib")"
  if [[ "$FORCE_BUILD" -eq 0 && -f "$cache_file" ]]; then
    verify_library_symbol "$cache_file" "$expected_sym"
    echo "Cache hit ($lib): $cache_file"
    RESOLVED_SOURCES+=("${lib}|${cache_file}")
  elif [[ "$FORCE_BUILD" -eq 0 && "$ALLOW_PREBUILT" -eq 1 ]] && prebuilt="$(find_prebuilt "$lib")"; then
    echo "Using local prebuilt ($lib, uncached): $prebuilt"
    RESOLVED_SOURCES+=("${lib}|${prebuilt}")
  else
    case "$lib" in
      ocaml)           BUILD_OCAML=1 ;;
      ocaml-interface) BUILD_OCAMLI=1 ;;
      elisp)           BUILD_ELISP=1 ;;
    esac
    RESOLVED_SOURCES+=("${lib}|${cache_file}")
  fi
done

if [[ "$BUILD_OCAML" -eq 1 || "$BUILD_OCAMLI" -eq 1 || "$BUILD_ELISP" -eq 1 ]]; then
  if [[ "$DRY_RUN" -eq 0 ]] && ! command -v "$CC_BIN" >/dev/null 2>&1; then
    echo "ERROR: C compiler '$CC_BIN' not found (required to build missing Tree-sitter grammars)." >&2
    exit 3
  fi
  if [[ "$DRY_RUN" -eq 1 ]]; then
    TMP_BUILD_DIR="/tmp/ast-grep-grammars-dryrun"
  else
    TMP_BUILD_DIR="$(mktemp -d "${TMPDIR:-/tmp}/ast-grep-grammars.XXXXXX")"
    trap 'rm -rf "$TMP_BUILD_DIR"' EXIT
  fi

  if [[ "$BUILD_OCAML" -eq 1 || "$BUILD_OCAMLI" -eq 1 ]]; then
    compile_ocaml_into_cache "$BUILD_OCAML" "$BUILD_OCAMLI" "$TMP_BUILD_DIR"
  fi
  if [[ "$BUILD_ELISP" -eq 1 ]]; then
    compile_elisp_into_cache "$TMP_BUILD_DIR"
  fi
fi

for entry in "${RESOLVED_SOURCES[@]}"; do
  lib="${entry%%|*}"
  src_file="${entry#*|}"
  dest_file="$DEST_DIR/libtree-sitter-${lib}.so"
  link_or_copy_to_dest "$src_file" "$dest_file"
done

echo "Grammars ready in: $DEST_DIR (cache: $CACHE_ROOT/$PLATFORM)"
