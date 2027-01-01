#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../../verification"
study=../research/semantic-stack
export CARGO_TARGET_DIR="$PWD/../target/semantic-stack"
mkdir -p "$CARGO_TARGET_DIR"
lake build RustyLR.Stack
export LEAN_PATH="$PWD/.lake/build/lib/lean"
cargo run --quiet --manifest-path "$study/Cargo.toml" | lean --run "$study/Replay.lean"

if [[ ${1:-} == --corpus ]]; then
    lake build RustyLR.GeneratorHeader
    evidence="$CARGO_TARGET_DIR/plans.jsonl"
    (
        cd ..
        mapfile -d '' -t inputs < <(find example scripts rusty_lr_parser benchmark/grammars \
            research/semantic-stack -name '*.rustylr' -not -path '*/target/*' -print0)
        cargo run --quiet --manifest-path research/semantic-stack/Cargo.toml \
            --example emission -- "$evidence" "${inputs[@]}" | sha256sum
    )
    lean --run "$study/Corpus.lean" < "$evidence"
fi
