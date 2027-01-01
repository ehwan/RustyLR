#!/bin/sh
set -eu
cd "$(dirname "$0")/.."
lake build +Main RustyLR

# CI supplies the native checker. For a focused local run, use the same
# Main module without compiling and linking the full native executable.
mkdir -p recovery/target
sample=$(mktemp recovery/target/observations.XXXXXX)
trap 'rm -f "$sample"' EXIT
if [ -z "${RUSTYLR_CHECKER:-}" ]; then
    export RUSTYLR_CHECKER="$PWD/recovery/target/checker"
    cat > "$sample" <<'EOF'
#!/bin/sh
set -eu
cd "$(dirname "$0")/../.."
exec lake env lean --run Main.lean "$@"
EOF
    # Cargo tracks this file. Keep its timestamp on unchanged runs.
    if ! cmp -s "$sample" "$RUSTYLR_CHECKER"; then
        cp "$sample" "$RUSTYLR_CHECKER"
    fi
    chmod +x "$RUSTYLR_CHECKER"
fi

cargo run --quiet --manifest-path recovery/Cargo.toml \
    --target-dir "${CARGO_TARGET_DIR:-../target}" > "$sample"
lake env lean --run recovery/Check.lean "$sample"
