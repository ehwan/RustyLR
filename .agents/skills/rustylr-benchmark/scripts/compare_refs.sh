#!/usr/bin/env bash
set -euo pipefail

usage() {
    cat <<'EOF'
Usage:
  compare_refs.sh <base-ref> <head-ref> [--investigate | --single] [--output-dir DIR] [bench args...]

Compare two release builds at two code layouts, four pairs per layout.
  --investigate  Four layouts, eight pairs each, plus user instruction counts
  --single       Original Cargo comparison at the default layout
  --output-dir   New directory for raw trials, addresses and summary.tsv
  --save PATH    Save the first unshifted head run as a benchmark TSV

Layout comparisons require Linux x86-64, Python 3.9+, cc, nm and rust-lld.
Use --single for other linkers or older builds without parser symbols.
Special ref value:
  WORKTREE   Use the current repository working tree as-is (including uncommitted changes).

Notes:
  - Both refs must contain their own benchmark/Cargo.toml.
  - Set `CARGO_NET_OFFLINE=true` to force `--offline` Cargo builds.

Examples:
  ./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main feat/linear-shift-chain --quick
  ./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main WORKTREE --investigate --filter calc_u8/deep_parens
EOF
}

if [[ $# -lt 2 ]] || [[ "${1:-}" == "-h" ]] || [[ "${1:-}" == "--help" ]]; then
    usage
    exit 0
fi

BASE_REF="$1"
HEAD_REF="$2"
shift 2

# Separate `--save <path>` so it applies only to the head comparison run.
single=false
multi=false
BASE_ARGS=()
HEAD_ARGS=()
while [[ $# -gt 0 ]]; do
    case "$1" in
        --single) single=true; shift; continue ;;
        --list|--help|-h) single=true ;;
        --investigate|--output-dir|--output-dir=*) multi=true ;;
    esac
    if [[ "$1" == "--save" && $# -ge 2 ]]; then
        HEAD_ARGS+=("$1" "$2")
        shift 2
    else
        BASE_ARGS+=("$1")
        HEAD_ARGS+=("$1")
        shift
    fi
done

REPO_ROOT="$(git rev-parse --show-toplevel)"
BENCH_SRC="$REPO_ROOT/benchmark"
if [[ ! -f "$BENCH_SRC/Cargo.toml" ]]; then
    echo "Error: benchmark/Cargo.toml not found in $REPO_ROOT" >&2
    exit 1
fi

TMP_DIR="$(mktemp -d "${TMPDIR:-/tmp}/rustylr-bench-compare.XXXXXX")"
BASE_TSV="$TMP_DIR/base.tsv"

cleanup() {
    rm -rf "$TMP_DIR"
}
trap cleanup EXIT

CARGO_EXTRA=()
if [[ "${CARGO_NET_OFFLINE:-}" == "true" ]]; then
    CARGO_EXTRA+=(--offline)
fi

PREPARED_WT=""
prepare_worktree() {
    local ref="$1"
    local wt_dir="$2"
    if [[ "$ref" == "WORKTREE" ]]; then
        PREPARED_WT="$REPO_ROOT"
        return 0
    fi
    mkdir -p "$wt_dir"
    git -C "$REPO_ROOT" archive --format=tar "$ref" | tar -xf - -C "$wt_dir"
    if [[ -f "$REPO_ROOT/Cargo.lock" && ! -f "$wt_dir/Cargo.lock" ]]; then
        cp "$REPO_ROOT/Cargo.lock" "$wt_dir/Cargo.lock"
    fi
    if [[ ! -f "$wt_dir/benchmark/Cargo.toml" ]]; then
        echo "Cannot benchmark $ref because it has no benchmark/Cargo.toml" >&2
        exit 1
    fi
    PREPARED_WT="$wt_dir"
}

run_bench_in() {
    local wt_dir="$1"
    local target_dir="$2"
    shift 2
    local manifest="$wt_dir/benchmark/Cargo.toml"
    CARGO_TARGET_DIR="$target_dir" \
        cargo run --quiet --release "${CARGO_EXTRA[@]}" --manifest-path "$manifest" -- "$@"
}

echo "==> Preparing base ref: $BASE_REF"
prepare_worktree "$BASE_REF" "$TMP_DIR/wt-base"
BASE_WT="$PREPARED_WT"

echo "==> Preparing head ref: $HEAD_REF"
prepare_worktree "$HEAD_REF" "$TMP_DIR/wt-head"
HEAD_WT="$PREPARED_WT"

echo "==> Comparing $HEAD_REF against $BASE_REF ..."
echo
if ! $single && { [[ "$(uname -sm)" != "Linux x86_64" ]] || ! command -v python3 >/dev/null; }; then
    echo "Layout comparison unavailable here. Falling back to --single." >&2
    single=true
fi
if $single; then
    if $multi; then
        echo "--investigate and --output-dir require layout comparison." >&2
        exit 2
    fi
    run_bench_in "$BASE_WT" "$TMP_DIR/target-base" "${BASE_ARGS[@]}" --save "$BASE_TSV" >/dev/null
    run_bench_in "$HEAD_WT" "$TMP_DIR/target-head" "${HEAD_ARGS[@]}" --compare "$BASE_TSV"
else
    python3 -B "$BENCH_SRC/scripts/compare.py" "$TMP_DIR" "$BASE_WT" "$HEAD_WT" "${HEAD_ARGS[@]}"
fi
