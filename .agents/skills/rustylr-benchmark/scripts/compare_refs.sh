#!/usr/bin/env bash
set -euo pipefail

usage() {
    cat <<'EOF'
Usage:
  compare_refs.sh <base-ref> <head-ref> [rusty_lr_bench args...]

Benchmarks two git refs using `rusty_lr_bench` in temporary exported trees
(`git archive`, never mutating `.git/` or your working copy) and prints a
side-by-side comparison table (`--compare`).

Special ref value:
  WORKTREE   Use the current repository working tree as-is (including uncommitted changes).

Notes:
  - If a ref does not yet contain `benchmark/`, the current repo's `benchmark/`
    directory is temporarily overlaid inside that exported tree so older
    commits or unmerged branches can be benchmarked without rebasing.
  - Set `CARGO_NET_OFFLINE=true` to force `--offline` Cargo builds.

Examples:
  ./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main feat/linear-shift-chain --quick
  ./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main WORKTREE --mode det --filter json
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
BASE_ARGS=()
HEAD_ARGS=()
while [[ $# -gt 0 ]]; do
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
        cp -R "$BENCH_SRC" "$wt_dir/benchmark"
        # Standalone workspace marker prevents Cargo from rejecting a crate
        # placed under a root Cargo.toml whose workspace.members omits it.
        printf '\n[workspace]\n' >> "$wt_dir/benchmark/Cargo.toml"
        if [[ -f "$REPO_ROOT/Cargo.lock" ]]; then
            cp "$REPO_ROOT/Cargo.lock" "$wt_dir/benchmark/Cargo.lock"
        fi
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

echo "==> Running baseline benchmark on $BASE_REF ..."
run_bench_in "$BASE_WT" "$TMP_DIR/target-base" "${BASE_ARGS[@]}" --save "$BASE_TSV" >/dev/null

echo "==> Preparing head ref: $HEAD_REF"
prepare_worktree "$HEAD_REF" "$TMP_DIR/wt-head"
HEAD_WT="$PREPARED_WT"

echo "==> Comparing $HEAD_REF against $BASE_REF ..."
echo
run_bench_in "$HEAD_WT" "$TMP_DIR/target-head" "${HEAD_ARGS[@]}" --compare "$BASE_TSV"
