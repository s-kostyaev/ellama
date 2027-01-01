#!/usr/bin/env bash
# Provision Tree-sitter shared libraries for ast-grep custom languages
# (ocaml, ocamli, elisp) with a persistent per-platform versioned cache so
# grammars are never rebuilt unnecessarily across repos, worktrees, or CI runs.
#
# Lookup order per language:
#   1. Persistent cache: $CACHE_DIR/<os>-<arch>/<group>-<ref>/libtree-sitter-<lib>.<native_ext>
#   2. Existing local installation ($AST_GREP_GRAMMAR_DIR, ~/.emacs.d/tree-sitter,
#      ~/.config/emacs/tree-sitter) -> copied into cache, then linked to --dest
#   3. Source build from pinned upstream tag using `cc -shared -fPIC -O2` ->
#      installed atomically into cache, then linked to --dest
#
# Destination files use a uniform `.so` filename inside --dest so a single
# sgconfig.yml libraryPath works identically on macOS (Mach-O) and Linux (ELF).

set -euo pipefail

DEST_DIR=".ast-grep/parsers"
LANGS_CSV="ocaml,ocamli,elisp"
COPY_MODE=0
DRY_RUN=0
FORCE_BUILD=0
PRINT_CACHE_KEY=0
CC_BIN="${CC:-cc}"

OCAML_REPO="${OCAML_GRAMMAR_REPO:-https://github.com/tree-sitter/tree-sitter-ocaml.git}"
OCAML_REF="${OCAML_GRAMMAR_REF:-v0.24.2}"
ELISP_REPO="${ELISP_GRAMMAR_REPO:-https://github.com/Wilfred/tree-sitter-elisp.git}"
ELISP_REF="${ELISP_GRAMMAR_REF:-1.5.0}"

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
  --cache-dir DIR    Persistent cache root (default: $XDG_CACHE_HOME/ast-grep-grammars)
  --copy             Copy from cache into --dest instead of symlinking
  --dry-run          Print planned actions without writing files or compiling
  --force-build      Bypass cache and prebuilt lookup, recompile from source into cache
  --print-cache-key  Print deterministic cache key (for CI actions/cache) and exit
  -h, --help         Show this help message

Environment:
  AST_GREP_GRAMMAR_CACHE  Override persistent cache root
  AST_GREP_GRAMMAR_DIR    Optional local directory checked before Emacs tree-sitter dir
  CC                      C compiler for source builds (default: cc)
EOF
}

while [[ $# -gt 0 ]]; do
  case "$1" in
    --langs)
      LANGS_CSV="$2"
      shift 2
      ;;
    --dest)
      DEST_DIR="$2"
      shift 2
      ;;
    --cache-dir)
      CACHE_ROOT="$2"
      shift 2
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

if [[ "$PRINT_CACHE_KEY" -eq 1 ]]; then
  printf 'ast-grep-grammars-%s-ocaml-%s-elisp-%s\n' "$PLATFORM" "$OCAML_REF" "$ELISP_REF"
  exit 0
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

run_cmd() {
  if [[ "$DRY_RUN" -eq 1 ]]; then
    printf '[dry-run]'
    printf ' %q' "$@"
    printf '\n'
  else
    "$@"
  fi
}

cache_path_for() {
  local lib_name="$1"
  case "$lib_name" in
    ocaml|ocaml-interface)
      printf '%s/%s/ocaml-%s/libtree-sitter-%s.%s\n' \
        "$CACHE_ROOT" "$PLATFORM" "$OCAML_REF" "$lib_name" "$NATIVE_EXT"
      ;;
    elisp)
      printf '%s/%s/elisp-%s/libtree-sitter-%s.%s\n' \
        "$CACHE_ROOT" "$PLATFORM" "$ELISP_REF" "$lib_name" "$NATIVE_EXT"
      ;;
  esac
}

find_prebuilt() {
  local lib_name="$1"
  local dir candidate ext
  local search_dirs=()

  if [[ -n "${AST_GREP_GRAMMAR_DIR:-}" ]]; then
    search_dirs+=("$AST_GREP_GRAMMAR_DIR")
  fi
  search_dirs+=("$HOME/.emacs.d/tree-sitter" "$HOME/.config/emacs/tree-sitter")

  for dir in "${search_dirs[@]}"; do
    [[ -d "$dir" ]] || continue
    for ext in "$NATIVE_EXT" dylib so; do
      candidate="$dir/libtree-sitter-${lib_name}.${ext}"
      if [[ -f "$candidate" ]]; then
        printf '%s\n' "$candidate"
        return 0
      fi
    done
  done
  return 1
}

seed_cache_atomic() {
  local src="$1"
  local cache_file="$2"
  local cache_dir tmp_file
  cache_dir="$(dirname "$cache_file")"
  tmp_file="${cache_file}.tmp.$$"
  run_cmd mkdir -p "$cache_dir"
  run_cmd cp -f "$src" "$tmp_file"
  run_cmd mv -f "$tmp_file" "$cache_file"
}

link_or_copy_to_dest() {
  local cache_file="$1"
  local dest_file="$2"
  if [[ "$COPY_MODE" -eq 1 ]]; then
    run_cmd cp -f "$cache_file" "$dest_file"
  else
    run_cmd ln -sfn "$cache_file" "$dest_file"
  fi
}

compile_ocaml_into_cache() {
  local need_ocaml="$1"
  local need_interface="$2"
  local workdir="$3"
  local src_dir="$workdir/tree-sitter-ocaml"

  echo "Cloning tree-sitter-ocaml ($OCAML_REF)..."
  run_cmd git clone --depth 1 --branch "$OCAML_REF" "$OCAML_REPO" "$src_dir"

  if [[ "$need_ocaml" -eq 1 ]]; then
    local cache_file tmp_out
    cache_file="$(cache_path_for ocaml)"
    tmp_out="${cache_file}.tmp.$$"
    run_cmd mkdir -p "$(dirname "$cache_file")"
    echo "Compiling ocaml grammar -> $cache_file"
    run_cmd "$CC_BIN" -shared -fPIC -O2 \
      -I "$src_dir/grammars/ocaml/src" \
      -I "$src_dir/common" \
      "$src_dir/grammars/ocaml/src/parser.c" \
      "$src_dir/grammars/ocaml/src/scanner.c" \
      -o "$tmp_out"
    run_cmd mv -f "$tmp_out" "$cache_file"
  fi

  if [[ "$need_interface" -eq 1 ]]; then
    local cache_file tmp_out
    cache_file="$(cache_path_for ocaml-interface)"
    tmp_out="${cache_file}.tmp.$$"
    run_cmd mkdir -p "$(dirname "$cache_file")"
    echo "Compiling ocaml-interface grammar -> $cache_file"
    run_cmd "$CC_BIN" -shared -fPIC -O2 \
      -I "$src_dir/grammars/interface/src" \
      -I "$src_dir/common" \
      "$src_dir/grammars/interface/src/parser.c" \
      "$src_dir/grammars/interface/src/scanner.c" \
      -o "$tmp_out"
    run_cmd mv -f "$tmp_out" "$cache_file"
  fi
}

compile_elisp_into_cache() {
  local workdir="$1"
  local src_dir="$workdir/tree-sitter-elisp"
  local cache_file tmp_out
  cache_file="$(cache_path_for elisp)"
  tmp_out="${cache_file}.tmp.$$"

  echo "Cloning tree-sitter-elisp ($ELISP_REF)..."
  run_cmd git clone --depth 1 --branch "$ELISP_REF" "$ELISP_REPO" "$src_dir"
  run_cmd mkdir -p "$(dirname "$cache_file")"
  echo "Compiling elisp grammar -> $cache_file"
  run_cmd "$CC_BIN" -shared -fPIC -O2 \
    -I "$src_dir/src" \
    "$src_dir/src/parser.c" \
    -o "$tmp_out"
  run_cmd mv -f "$tmp_out" "$cache_file"
}

run_cmd mkdir -p "$DEST_DIR"

BUILD_OCAML=0
BUILD_OCAMLI=0
BUILD_ELISP=0

ACTIVE_LIBS=()
[[ "$WANT_OCAML" -eq 1 ]] && ACTIVE_LIBS+=("ocaml")
[[ "$WANT_OCAMLI" -eq 1 ]] && ACTIVE_LIBS+=("ocaml-interface")
[[ "$WANT_ELISP" -eq 1 ]] && ACTIVE_LIBS+=("elisp")

for lib in "${ACTIVE_LIBS[@]}"; do
  cache_file="$(cache_path_for "$lib")"
  if [[ "$FORCE_BUILD" -eq 0 && -f "$cache_file" ]]; then
    echo "Cache hit ($lib): $cache_file"
  elif [[ "$FORCE_BUILD" -eq 0 ]] && prebuilt="$(find_prebuilt "$lib")"; then
    echo "Seeding cache ($lib) from prebuilt: $prebuilt"
    seed_cache_atomic "$prebuilt" "$cache_file"
  else
    case "$lib" in
      ocaml)           BUILD_OCAML=1 ;;
      ocaml-interface) BUILD_OCAMLI=1 ;;
      elisp)           BUILD_ELISP=1 ;;
    esac
  fi
done

if [[ "$BUILD_OCAML" -eq 1 || "$BUILD_OCAMLI" -eq 1 || "$BUILD_ELISP" -eq 1 ]]; then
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

for lib in "${ACTIVE_LIBS[@]}"; do
  cache_file="$(cache_path_for "$lib")"
  dest_file="$DEST_DIR/libtree-sitter-${lib}.so"
  link_or_copy_to_dest "$cache_file" "$dest_file"
done

echo "Grammars ready in: $DEST_DIR (cache: $CACHE_ROOT/$PLATFORM)"
