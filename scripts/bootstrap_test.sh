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

process_and_compare() {
    local config="$1"
    local rustflags="$2"
    cargo run --quiet --bin rustylr -- "$rustylr_path/rusty_lr_parser/src/parser/parser.rustylr" out.tab.rs $config > /dev/null
    mv out.tab.rs "$rustylr_path/rusty_lr_parser/src/parser/parser_expanded.rs"
    RUSTFLAGS="$rustflags" cargo run --quiet --bin rustylr -- "$rustylr_path/rusty_lr_parser/src/parser/parser.rustylr" out.tab.rs $config > /dev/null
    compare_files "$rustylr_path/rusty_lr_parser/src/parser/parser_expanded.rs" out.tab.rs
    if [ $? -ne 0 ]; then
        exit 1
    fi
    local test_out=$(mktemp)
    RUSTFLAGS="$rustflags" cargo test --quiet -p rusty_lr_parser > "$test_out" 2>&1
    local status=$?
    if [ $status -ne 0 ]; then
        cat "$test_out"
        echo "Error: cargo test failed with config '$config' (RUSTFLAGS='$rustflags')"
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

    "$rustylr_bin" "$rustylr_path/$grammar_rel" "$new_file" > /dev/null
    if [ $? -ne 0 ]; then
        echo "Error: failed to generate diff snapshot for '$grammar_rel'"
        rm -f "$new_file"
        exit 1
    fi

    if [ "$is_from_github_actions" = "true" ]; then
        diff "$target_file" "$new_file" > /dev/null
        if [ $? -ne 0 ]; then
            echo "scripts/diff/ is not updated (${stem}.rs). Please run scripts/bootstrap_test.sh locally and commit the changes."
            rm -f "$new_file"
            exit 1
        fi
    fi

    mv "$new_file" "$target_file"
}

echo "RustyLR path: $rustylr_path"

cargo build --quiet --bin rustylr --manifest-path "$rustylr_path/Cargo.toml"
if [ $? -ne 0 ]; then
    echo "Error: failed to build rustylr binary"
    exit 1
fi

# To briefly see the difference of generated parsers in PRs, snapshot representative example and benchmark grammars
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

# Group RUSTFLAGS="" configs together to avoid Cargo cache thrashing
echo "Setting Layout = sparse, GLR = false (Deterministic)"
process_and_compare "--layout sparse --glr false" ""

echo "Setting Layout = sparse, GLR = true (DFS)"
process_and_compare "--layout sparse --glr true" ""

echo "Setting Layout = dense, GLR = false (Deterministic)"
process_and_compare "--layout dense --glr false" ""

echo "Setting Layout = dense, GLR = true (DFS)"
process_and_compare "--layout dense --glr true" ""

echo "Setting Layout = dense (DirectDense), GLR = false (Deterministic)"
process_and_compare "--layout dense --dense-limit 1048576 --glr false" ""

echo "Setting Layout = dense (DirectDense), GLR = true (DFS)"
process_and_compare "--layout dense --dense-limit 1048576 --glr true" ""

echo "Setting Layout = auto, GLR = true (DFS)"
process_and_compare "--layout auto --glr true" ""

# Group RUSTFLAGS="--cfg rustylr_bootstrap_bfs" configs together
echo "Setting Layout = sparse, GLR = true (BFS)"
process_and_compare "--layout sparse --glr true" "--cfg rustylr_bootstrap_bfs"

echo "Setting Layout = dense, GLR = true (BFS)"
process_and_compare "--layout dense --glr true" "--cfg rustylr_bootstrap_bfs"

echo "Setting Layout = dense (DirectDense), GLR = true (BFS)"
process_and_compare "--layout dense --dense-limit 1048576 --glr true" "--cfg rustylr_bootstrap_bfs"

echo "Setting Layout = auto, GLR = true (BFS)"
process_and_compare "--layout auto --glr true" "--cfg rustylr_bootstrap_bfs"

echo "Normal configuration (Layout = auto, GLR = false)"
process_and_compare "" ""
mv out.tab.rs "$rustylr_path/rusty_lr_parser/src/parser/parser_expanded.rs"

echo "Running full workspace tests"
test_out=$(mktemp)
cargo test --quiet --workspace --manifest-path "$rustylr_path/Cargo.toml" > "$test_out" 2>&1
status=$?
if [ $status -ne 0 ]; then
    cat "$test_out"
    echo "Error: cargo test --workspace failed"
    rm "$test_out"
    exit 1
fi
rm "$test_out"

echo "All tests passed."

echo "Formatting project"
cargo fmt --all --quiet --manifest-path "$rustylr_path/Cargo.toml" || true
