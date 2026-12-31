#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"

c=3ba286acd37e8e540f74f3aca2857fe7e3bfcfe9
lua=a74abc5ea6809154f72713050a908e245145919a
if [[ -e sources ]]; then
    echo "Move benchmark/real/sources aside before preparing a fresh copy." >&2
    exit 1
fi
stage=$(mktemp -d "$PWD/.stage.XXXXXXXX")
trap 'rm -rf -- "$stage"' EXIT
mkdir "$stage/c" "$stage/lua"
git -C "${C_REPO:-../../../C-language-Parser-In-Rust}" archive "$c" \
    LICENSE samples src/token src/ast src/preprocess | tar -x -C "$stage/c"
git -C "${LUA_REPO:-../../../lua_rust}" archive "$lua" \
    LICENSE-MIT LICENSE-APACHE parser/src tokenizer complex.lua sample.lua test.lua |
    tar -x -C "$stage/lua"

cd "$stage"

# Repetition lists now use the parser's allocator. Collect at the boundary
# with the original AST constructors, which take ordinary Vec<T>.
sed -Ei '
    /statements: |specs: |decls: /s/\b(statement_or_declaration|external_declaration|declaration_specifier|specifier_qualifier|struct_declaration)\b/\1.into_iter().collect()/g
' c/src/ast/parser.rustylr
sed -i '
    s/name, parameter_tokens, replacement/name, parameter_tokens.into_iter().collect(), replacement/
    s/^        tokens$/        tokens.into_iter().collect()/
' c/src/preprocess/parser.rustylr
sed -Ei '
    /::new\(/s/\b(stmts|vars|elseifs|names|args)\b/\1.into_iter().collect()/g
    /ReturnStatement::new/s/\bvalues\b/values.into_iter().collect()/
    s/^ExpList\(_\) : (.*);$/ExpList(Vec<Expression>) : list=\1 { list.into_iter().collect() };/
    s/^NameList\(_\) : (.*);$/NameList(Vec<SpannedString>) : list=\1 { list.into_iter().collect() };/
' lua/parser/src/parser.rustylr

# Use local code generation in place of the checked-in expansions.
sed -i '/^%glr;$/d; /^#!\[/d' c/src/ast/parser.rustylr
sed -i '/^pub use parser_lr::/d; s/^mod parser_lr_expanded;/pub mod parser_lr_expanded;/' c/src/ast/mod.rs
# RustyLR 5 needs Clone for DFS. These preprocessing nodes are immutable.
sed -i 's/\bBox\b/std::rc::Rc/g; /^#!\[/d' c/src/preprocess/{parser.rustylr,expression.rs,parser.rs}
sed -i 's/Context::new(())/Context::new()/g; /^ *\.0$/d' c/src/preprocess/parser.rs
for name in ast preprocess; do
    echo "include!(concat!(env!(\"OUT_DIR\"), \"/$name.rs\"));" > "c/src/$name/parser_lr_expanded.rs"
done

# The tokenizer's original workspace root is outside this archive.
printf '\n[workspace]\n' >> lua/tokenizer/Cargo.toml

# Keep the REPL result enum and AST exports. Bypass the chunk-only driver.
sed -Ei '
    /^\/\/\/ parse lua source code to AST/,$d
    s/^mod (expression|statement|parser_expanded);/pub mod \1;/
' lua/parser/src/lib.rs
echo 'include!(concat!(env!("OUT_DIR"), "/lua.rs"));' > lua/parser/src/parser_expanded.rs
cd ..
mv -T "$stage" sources
