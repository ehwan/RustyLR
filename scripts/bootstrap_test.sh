#!/bin/sh

# Bootstrap rusty_lr_parser/src/parser/parser.rustylr with different configurations
# and check if the output files are identical.

compare_files() {
    # Check if both arguments are provided
    if [ $# -ne 2 ]; then
        echo "Usage: compare_files <file1> <file2>"
        return 1
    fi

    local file1="$1"
    local file2="$2"

    # Check if both files exist
    if [ ! -f "$file1" ]; then
        echo "Error: File '$file1' does not exist"
        return 1
    fi

    if [ ! -f "$file2" ]; then
        echo "Error: File '$file2' does not exist"
        return 1
    fi

    # Run diff and capture the exit code
    if diff "$file1" "$file2" > /dev/null; then
        echo "Files are identical"
        return 0
    else
        echo "Error: Files are different"
        diff "$file1" "$file2"
        return 1
    fi
}

# Get the directory where this script is located and go up one level
script_dir="$(dirname "$0")"
rustylr_path="$(realpath "$script_dir/..")"
is_from_github_actions=$1
grammar="$rustylr_path/rusty_lr_parser/src/parser/parser.rustylr"
parser_rel="rusty_lr_parser/src/parser/parser_expanded.rs"
expanded="$rustylr_path/$parser_rel"

process_and_compare() {
    local config="$1"
    # The first generation still uses the previous parser. Save the exact
    # certificate for the layout installed below.
    cargo run --quiet --bin rustylr -- --require-verification --emit-certificate "$self_cert" \
        "$grammar" out.tab.rs $config > /dev/null || exit 1
    mv out.tab.rs "$expanded" || exit 1
    # Exercise the optional path with the same binary and a missing checker.
    RUSTYLR_CHECKER="$rustylr_path/target/missing-bootstrap-checker" \
        cargo run --quiet --bin rustylr -- "$grammar" out.tab.rs $config > /dev/null || exit 1
    compare_files "$expanded" out.tab.rs || exit 1
    # Recheck with the new parser in the regular CLI as well. The
    # instrumented test below deliberately enables extra features.
    cargo run --quiet --bin rustylr -- --require-verification --verify-certificate "$self_cert" \
        "$grammar" "$expanded" $config > /dev/null || exit 1
    # Compile the new parser and observe its own strict execution. A byte
    # comparison alone cannot see the runtime take a different reduction.
    local controls=""
    if [ "$config" = "--layout auto" ]; then controls="--controls"; fi
    python3 -B "$rustylr_path/verification/bootstrap.py" "$self_cert" $controls || exit 1
    local test_out=$(mktemp)
    # Each bootstrapped parser must parse the grammar language. Exercise
    # the full optimizer and its witnesses separately below.
    cargo test --quiet -p rusty_lr_parser --lib grammar::tests::parsing:: > "$test_out" 2>&1
    local status=$?
    if [ $status -ne 0 ] || ! grep -Eq 'test result: ok[.] [1-9][0-9]* passed' "$test_out"; then
        cat "$test_out"
        echo "Error: cargo test failed with config '$config'"
        rm "$test_out"
        exit 1
    fi
    rm "$test_out"
}

rustylr_bin="${CARGO_TARGET_DIR:-$rustylr_path/target}/debug/rustylr"

check_diff_sample() {
    local grammar_rel="$1"
    local stem="$2"
    local new_file="$rustylr_path/scripts/diff/${stem}_new.rs"
    local target_file="$rustylr_path/scripts/diff/${stem}.rs"

    if [ "$is_from_github_actions" = "true" ]; then
        if ! "$rustylr_bin" --require-verification --check "$rustylr_path/$grammar_rel" "$target_file" > /dev/null; then
            echo "Check failed for ${stem}.rs. Run scripts/bootstrap_test.sh locally to refresh snapshots."
            exit 1
        fi
        return
    fi

    "$rustylr_bin" --require-verification "$rustylr_path/$grammar_rel" "$new_file" > /dev/null
    if [ $? -ne 0 ]; then
        echo "Error: failed to generate diff snapshot for '$grammar_rel'"
        rm -f "$new_file"
        exit 1
    fi

    mv "$new_file" "$target_file"
}

echo "RustyLR path: $rustylr_path"

if [ "$is_from_github_actions" = "true" ]; then
    # Check the checkout before bootstrap overwrites and formats the parser.
    cargo fmt --all --manifest-path "$rustylr_path/Cargo.toml" -- --check || exit 1
fi

# Always rebuild after source changes. Lake reuses the CI build when current.
(
    cd "$rustylr_path/verification" &&
    lake env lean Style.lean &&
    lake build &&
    lake env lean Audit.lean &&
    lake env lean ChoiceTests.lean &&
    lake env lean FrontendTests.lean
) || exit 1
export RUSTYLR_CHECKER="$rustylr_path/verification/.lake/build/bin/rustylr-check"
sh "$rustylr_path/verification/recovery/check.sh" || exit 1
cargo build --quiet --bin rustylr --manifest-path "$rustylr_path/Cargo.toml"
if [ $? -ne 0 ]; then
    echo "Error: failed to build rustylr binary"
    exit 1
fi

# To briefly see the difference of generated parsers in PRs, snapshot representative example and benchmark grammars
python3 -B "$rustylr_path/verification/check.py" "$rustylr_bin" || exit 1

check_diff_sample "example/calculator/src/parser.rustylr" "calculator"
check_diff_sample "example/calculator_u8/src/parser.rustylr" "calculator_u8"
check_diff_sample "example/json/src/parser.rustylr" "json"
check_diff_sample "benchmark/grammars/ambiguous_glr.rustylr" "ambiguous_glr"
check_diff_sample "benchmark/grammars/c_ambig_glr.rustylr" "c_ambig_glr"
check_diff_sample "benchmark/grammars/ast_lang.rustylr" "ast_lang"
check_diff_sample "benchmark/grammars/calc_range_loc.rustylr" "calc_range_loc"
check_diff_sample "benchmark/grammars/error_recovery.rustylr" "error_recovery"
check_diff_sample "benchmark/grammars/large_dsl_sparse.rustylr" "large_dsl_sparse"
check_diff_sample "benchmark/grammars/repetition_stress.rustylr" "repetition_stress"
check_diff_sample "benchmark/grammars/token_lang.rustylr" "token_lang"

self_cert=$(mktemp) || exit 1
trap 'rm -f "$self_cert"' EXIT

echo "Setting Layout = sparse (DFS)"
process_and_compare "--layout sparse"

echo "Setting Layout = dense (DFS)"
process_and_compare "--layout dense"

echo "Setting Layout = dense (DirectDense) (DFS)"
process_and_compare "--layout dense --dense-limit 1048576"

echo "Setting Layout = auto (DFS)"
process_and_compare "--layout auto"

# The CLI rebuilt with the auto parser must emit the same bytes by default.
# This lets us reuse the parser test above without another rebuild.
echo "Normal configuration (checking the default layout against auto)"
if ! cargo run --quiet --bin rustylr -- --require-verification --check "$grammar" "$expanded" > /dev/null; then
    echo "Error: could not verify the default parser against --layout auto" >&2
    exit 1
fi
rm -f out.tab.rs || exit 1

run_tests() {
    local test_out=$(mktemp)
    if ! cargo test --quiet --manifest-path "$rustylr_path/Cargo.toml" "$@" > "$test_out" 2>&1; then
        cat "$test_out"
        echo "Error: cargo test $* failed"
        rm "$test_out"
        exit 1
    fi
    rm "$test_out"
}

# Test each opt-in separately so workspace feature unification cannot mask missing features.
echo "Testing rusty_lr with derive"
run_tests -p rusty_lr --features derive
echo "Testing the opt-in DFS profiler"
run_tests -p rusty_lr --features derive,profile --test integration profile
echo "Testing syntax witnesses without std and with tree snapshots"
run_tests -p rusty_lr_core -p rusty_lr --no-default-features --features rusty_lr/derive,rusty_lr/witness \
    --lib --test witness --test lookahead_merge --test allocator
run_tests -p rusty_lr --features derive,witness,tree --test witness
echo "Testing source reports without std"
run_tests -p rusty_lr --no-default-features --features derive,source --test source_report --test allocator
echo "Testing the macro example"
run_tests -p glr

echo "Testing generated parsers without std"
run_tests -p rusty_lr_core -p rusty_lr -p no_std_parser --no-default-features --features rusty_lr/derive

# Host tests can still link std. Check both Shared<T> implementations on
# bare-metal targets without installing extra toolchains on developers' machines.
if [ "$is_from_github_actions" = "true" ]; then
    rustup target add thumbv6m-none-eabi thumbv7em-none-eabi || exit 1
    cargo check --manifest-path "$rustylr_path/Cargo.toml" -p no_std_parser \
        --target thumbv6m-none-eabi --target thumbv7em-none-eabi || exit 1
fi

echo "Running ordinary workspace tests"
run_tests --workspace

# Exercise incomplete translations in generator tests, then opt all macros
# in the integration suite into strict checks without changing the fixtures.
echo "Checking generator translations"
run_tests -p rusty_lr_parser --features verification-tests --lib
RUSTYLR_REQUIRE_MACRO_VERIFICATION=1 cargo check --tests --quiet -p rusty_lr \
    --features derive,verification --manifest-path "$rustylr_path/Cargo.toml" || exit 1

echo "Comparing generated parsers across optimization levels and layouts"
GRAMMAR_SEED=42 cargo test --quiet --manifest-path "$rustylr_path/scripts/grammar-diff/Cargo.toml" || exit 1
python3 -B "$rustylr_path/scripts/grammar-diff/test_minimize.py" || exit 1
python3 -B "$rustylr_path/scripts/grammar-diff/test_run_seeds.py" || exit 1
mode=fixed
if [ "${GITHUB_EVENT_NAME:-}" = "pull_request" ]; then
    mode=pr
fi
python3 -B "$rustylr_path/scripts/grammar-diff/run_seeds.py" "$mode" || exit 1

echo "Checking diagnostic examples"
python3 -B "$rustylr_path/example/diagnostics/sync.py" --check || exit 1

if [ "$is_from_github_actions" = "true" ]; then
    echo "Checking generated parsers against the previous release"
    # The default Actions checkout has only the commit under test.
    if ! git -C "$rustylr_path" show-ref --verify --quiet refs/tags/v5.1.0; then
        git -C "$rustylr_path" fetch --depth=1 origin refs/tags/v5.1.0:refs/tags/v5.1.0 || exit 1
    fi
    python3 "$rustylr_path/scripts/check_compatibility.py" || exit 1
fi

echo "Formatting project"
cargo fmt --all --quiet --manifest-path "$rustylr_path/Cargo.toml" || exit 1

if [ "$is_from_github_actions" = "true" ]; then
    # The committed parser includes rustfmt changes to the raw CLI output.
    if ! git -C "$rustylr_path" diff --exit-code HEAD -- "$parser_rel"; then
        echo "Run ./scripts/bootstrap_test.sh locally and review changes to $parser_rel." >&2
        exit 1
    fi
fi

echo "All tests passed."
