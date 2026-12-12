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
    RUSTFLAGS="$rustflags" cargo test --quiet > "$test_out" 2>&1
    local status=$?
    if [ $status -ne 0 ]; then
        cat "$test_out"
        echo "Error: cargo test failed with config '$config' (RUSTFLAGS='$rustflags')"
        rm "$test_out"
        exit 1
    fi
    rm "$test_out"
}

echo "RustyLR path: $rustylr_path"


# to briefly see the difference of the generated parser in the PR, run for the sample calculator and json parsers
cargo run --quiet --bin rustylr -- "$rustylr_path/example/calculator/src/parser.rustylr" "$rustylr_path/scripts/diff/calculator_new.rs" > /dev/null
cargo run --quiet --bin rustylr -- "$rustylr_path/example/calculator_u8/src/parser.rustylr" "$rustylr_path/scripts/diff/calculator_u8_new.rs" > /dev/null
cargo run --quiet --bin rustylr -- "$rustylr_path/example/json/src/parser.rustylr" "$rustylr_path/scripts/diff/json_new.rs" > /dev/null
if [ "$is_from_github_actions" = "true" ]; then
    diff "$rustylr_path/scripts/diff/calculator.rs" "$rustylr_path/scripts/diff/calculator_new.rs" >/dev/null
    if [ $? -ne 0 ]; then
        echo "scripts/diff/ is not updated. Please run scripts/bootstrap_test.sh locally and commit the changes."
        exit 1
    fi

    diff "$rustylr_path/scripts/diff/calculator_u8.rs" "$rustylr_path/scripts/diff/calculator_u8_new.rs" >/dev/null
    if [ $? -ne 0 ]; then
        echo "scripts/diff/ is not updated. Please run scripts/bootstrap_test.sh locally and commit the changes."
        exit 1
    fi

    diff "$rustylr_path/scripts/diff/json.rs" "$rustylr_path/scripts/diff/json_new.rs" >/dev/null
    if [ $? -ne 0 ]; then
        echo "scripts/diff/ is not updated. Please run scripts/bootstrap_test.sh locally and commit the changes."
        exit 1
    fi
fi

mv "$rustylr_path/scripts/diff/calculator_new.rs" "$rustylr_path/scripts/diff/calculator.rs"
mv "$rustylr_path/scripts/diff/calculator_u8_new.rs" "$rustylr_path/scripts/diff/calculator_u8.rs"
mv "$rustylr_path/scripts/diff/json_new.rs" "$rustylr_path/scripts/diff/json.rs"

echo "Setting Dense = false, GLR = false (Deterministic)"
process_and_compare "--layout sparse --glr false" ""

echo "Setting Dense = false, GLR = true (BFS)"
process_and_compare "--layout sparse --glr true" ""

echo "Setting Dense = false, GLR = true (DFS)"
process_and_compare "--layout sparse --glr true" "--cfg rustylr_bootstrap_dfs"

echo "Setting Dense = true, GLR = false (Deterministic)"
process_and_compare "--layout dense --glr false" ""

echo "Setting Dense = true, GLR = true (BFS)"
process_and_compare "--layout dense --glr true" ""

echo "Setting Dense = true, GLR = true (DFS)"
process_and_compare "--layout dense --glr true" "--cfg rustylr_bootstrap_dfs"

echo "Normal configuration"
process_and_compare "" ""
mv out.tab.rs "$rustylr_path/rusty_lr_parser/src/parser/parser_expanded.rs"

test_out=$(mktemp)
cargo test --quiet --bin glr > "$test_out" 2>&1
status=$?
if [ $status -ne 0 ]; then
    cat "$test_out"
    rm "$test_out"
    exit 1
fi
rm "$test_out"

echo "All tests passed."

echo "Formatting project"
cargo fmt --all --quiet --manifest-path "$rustylr_path/Cargo.toml" || true
