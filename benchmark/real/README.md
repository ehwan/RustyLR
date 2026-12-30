# Real-language parser benchmarks

This opt-in workspace measures AST construction in two downstream parsers.
It has its own lockfile and never runs during the [synthetic suite](../README.md)
or a root workspace build.

## Reproduce a run

Use Rust 1.101 or newer, Bash, Git, GNU sed, GNU coreutils and tar. Provide
local repositories containing these commits. Their working files and current
branches are irrelevant.

| Default sibling of RustyLR | Revision and grammar | License in the archive |
| --- | --- | --- |
| `C-language-Parser-In-Rust` | [3ba286a · src/ast/parser.rustylr](https://github.com/ehwan/C-language-Parser-In-Rust/blob/3ba286acd37e8e540f74f3aca2857fe7e3bfcfe9/src/ast/parser.rustylr) | MIT (`LICENSE`) |
| `lua_rust` | [a74abc5 · parser/src/parser.rustylr](https://github.com/ehwan/lua_rust/blob/a74abc5ea6809154f72713050a908e245145919a/parser/src/parser.rustylr) | MIT or Apache-2.0 (`LICENSE-MIT`, `LICENSE-APACHE`) |

From the RustyLR root, run the following commands. To use other locations,
set `C_REPO` and `LUA_REPO` to absolute paths before preparation.

```bash
cd benchmark/real
./prepare.sh
cargo test --locked --offline
cargo build --release --locked --offline
./target/release/languages > target/medians.tsv
```

Preparation uses `git archive` and never fetches sources. A cold Cargo cache
requires a one-time `cargo fetch --locked` after preparation. On a shared
host, serialize measurements and avoid concurrent builds. If you set
`CARGO_TARGET_DIR`, adjust both paths in the final command.

The [preparation script](prepare.sh) only edits the extracted copies. It leaves
them under the ignored `sources/` directory with their license files. Move
that directory aside to prepare again. No LLVM installation is required.
All parsers are regenerated with the local RustyLR. The adapters remove
C's obsolete `%glr`, use `Rc` for immutable C preprocessor nodes that DFS
must clone, and collect allocator-aware repetition lists into the original
AST constructors' `Vec` types. These conversions are part of action cost.

## What is verified

[The corpus](cases.tsv) pins the token count and one 64-bit FNV-1a
fingerprint per complete AST in DFS order, including duplicates. The digest
covers the original AST's Rust `Debug` representation. If that representation
changes, inspect the trees before changing the expected values. These regression
checks use RustyLR `307d1825` on x86-64. They cover syntactic results only.

* C uses the upstream lexer, preprocessor and all 16 files under `samples/`,
  including `tobe/struct.c`. They yield 38 syntactic ASTs before type checking.
  The additional `c/decl` input, `typedef int T; int f() { T * x; }`, yields
  four. The parser can treat the first `T` as a type specifier or declarator.
  For each interpretation the function body produces a product followed by
  a pointer declaration. No semantic filtering, LLVM lowering or execution runs.
* Lua uses the original tokenizer, `sample.lua`, `test.lua`, `complex.lua`
  and the REPL call `a:b(1, 2)`. The first three each yield one chunk. The
  REPL context returns a chunk and then an expression list. The upstream
  chunk-only wrapper would hide the latter. Tests inspect the method, arity
  and span as well as both C ambiguity decisions.

## Reading the TSV

Each AST case uses one generated parser and identical pretokenized input for
`parse` and exhaustive `parse_all`. `total_results` is the full count in both
rows. `peak_stk` samples the active state stack between incremental feeds on
a separate first-result pass. It excludes saved checkpoints, replay and
temporary stacks. A dash marks an inapplicable or unavailable measurement.

The [build script](build.rs) counts state and terminal-class pairs with
multiple reductions, including cells with a competing shift. A cell qualifies
for [shared continuation planning](../README.md#recursive-reducereduce-conflicts)
when all reductions have the same left-hand side and right-hand side length.

| Grammar at `307d1825` | States | RR cells | Qualifying cells |
| --- | ---: | ---: | ---: |
| C translation unit | 341 | 11 | 0 |
| Lua chunk or expressions | 226 | 4 | 0 |

These static counts are independent of how often a conflict is encountered. Use the
[recursive synthetic example](../examples/shared_reductions.rs) for a
positive case of sharing and the two downstream parsers to watch for overhead.

### Stopping after the first few results

After [preparing the sources](#reproduce-a-run), run this command from
`benchmark/real` to include bounded searches alongside `parse` and `parse_all`.

```bash
cargo run --release --locked --offline --features prefixes
```

The extra rows measure `parse_all(input)?.take(n)` for limits of 1, 2 and 4
up to the number of available results. For example, `take_2` on `c/array`
answers whether a second interpretation exists while leaving six ASTs
unvisited. On `lua/repl` it returns both interpretations and skips the final
call to `next()` that would check for exhaustion. `total_results` always
reports the full count.

The timer starts with a prepared context and input. It covers parsing
through EOF, consuming and dropping the requested results, and dropping
the iterator and context. `parse_all` finds the first result before
returning, so `take_1` includes the cost of retaining any alternatives
until drop. The untimed checks compare each prefix with the
[ordered fingerprints](cases.tsv) and verify the returned user data.
The real-language tests run these checks by default.

Compare revisions with the same feature settings. Enabling `prefixes`
can change code layout and the work done before and between measurements,
including for the original `parse` and `parse_all` rows.

### Additional workloads

* `userdata/*` repeats the REPL case with a second Lua parser whose only
  grammar change is `%userdata Vec<u8>;`. Empty and 64 KiB vectors share
  those tables. Both results must return the original bytes. This measures
  checkpoint costs for owned data without simulating a symbol table.
* `lua/editor` measures a syntax error at token index 6 in `a:b(1,)` and
  separately queries `can_feed` and `expected_token` on the prefix `a:b(1,`.
  The diagnostic and query must agree on expected terminals. Completing
  the prefix after the queries must still yield the original call.
* `rustylr/self` runs `Grammar::parse_args` on the grammar section of
  [RustyLR's own parser](../../rusty_lr_parser/src/parser/parser.rustylr).
  Rust token stream construction is outside timing. RustyLR's recursive
  lexer, span handling and grammar argument construction run together
  through this public entry point. This row excludes table generation.

Each median covers 30 samples after five warmups. File I/O, preprocessing,
input clones, initial user data, AST checks and stack sampling stay outside
the clock. Timed AST runs include parser execution, semantic actions and
destruction of returned values. Compare like rows across revisions with
the same compiler, inputs, result order and host conditions. Repeat short
queries and any apparent regressions before drawing conclusions.
