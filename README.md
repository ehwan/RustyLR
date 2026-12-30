# RustyLR

[![crates.io](https://img.shields.io/crates/v/rusty_lr.svg)](https://crates.io/crates/rusty_lr)
[![docs.rs](https://docs.rs/rusty_lr/badge.svg)](https://docs.rs/rusty_lr)

**RustyLR is an LR parser generator for Rust.** Write a grammar with typed Rust actions and let the parser explore ambiguous input.

[Get started](#your-first-parser) · [Allocators](#allocators-and-allocation-failures) · [Benchmarks](#parsing-benchmarks) · [Grammar reference](SYNTAX.md) · [CLI](rusty_lr_executable/README.md) · [`no_std`](#no_std-support) · [Examples](#examples)

## Expressive grammar syntax

Parse `add(x,y);` into `("add", ["x", "y"])` directly from characters. The [`$sep` pattern](SYNTAX.md#repetition-and-lists) collects arguments into a vector and handles empty calls like `ping();` too.

```rust
%%
%tokentype char;
%start Call;

Call((String, Vec<String, $allocator>))
    : name=Word '(' args=$sep(Word, ',') ')' ';' { (name, args) }
    ;

Word(String) : letters=Letter+ { letters.into_iter().collect() };
Letter(char) : ['a'-'z'];
```

The generated `CallContext` accepts the whole string in one call. With the default allocator, `Vec<String, $allocator>` becomes an ordinary `Vec<String>`.

> The examples in this README use the unreleased [allocation API](#allocators-and-allocation-failures). In `rusty_lr` 5.1, constructors and `reset` return `Result`. Use the unprefixed names with `?` in that version.

```rust
let mut context = parser::CallContext::new(());
let ((name, args), _) = context.parse("add(x,y);")?;
assert_eq!(name, "add");
assert_eq!(args, ["x", "y"]);
```

## Diagnostics

A Rust action in the [RGB parser](rusty_lr/examples/rgb.rs) rejects channel values above `255`. The [unreleased `source` feature](SYNTAX.md#showing-the-source-of-an-error) underlines the exact digits the action rejected.

![RGB channel out of range in rgb(255, 256, 32). The underline marks 256 and the label gives the allowed range of 0 to 255.](images/rgb.svg)

[Conflict diagnostics](#understanding-a-conflict) show which grammar rules compete and how the same input can produce two parse trees.

<a name="how-backtracking-works"></a>

## Lazy backtracking

Pass the input to `parse()`. RustyLR explores alternatives depth first, so you can [take the first parse or iterate on demand](#one-result-or-many).

After `4+5`, the parser expects `*` but sees `+`. Watch it return to checkpoint **CP2** and try the other branch while keeping the first expression on the stack.

![Animation of the parser restoring CP2, replaying two buffered tokens and accepting the input](images/glr_dfs.svg)

<a name="keeping-two-readings-in-one-subtree"></a>

## Selective merging

In `f(x);`, `x` could be a variable or a type. Use [`%merge Name`](SYNTAX.md#merge) to keep both readings in one list and build the call **just once**. The order of the readings is unspecified.

```rust
%merge Name {
    let mut choices = lhs;
    choices.extend(rhs);
    choices
};
```

![DFS saves the type reading at CP1, reduces x as a variable, then combines both Name values before shifting the closing parenthesis](images/glr_merge.svg)

## Parsing benchmarks

Across 11 grammars, RustyLR took at least 2% less time than GNU Bison on **45 of 54 inputs** with the default batch parser and **46 of 54** with [`%optimize speed;`](SYNTAX.md#optimization-levels). On whitespace-heavy JSON, passing a byte slice directly to `parse()` in speed mode delivered **13.83× Bison's throughput**.

![Time per parse in microseconds for six selected inputs. GNU Bison is on the left of each pair and RustyLR in speed mode is on the right. Lower is faster.](benchmark/bison/comparison.svg)

In speed mode, RustyLR took **52.15% of Bison's time** at the median and **60.17%** by geometric mean. One input was within 2% of Bison. Bison was faster on four cases involving empty inputs or lists and on three [ambiguous declaration workloads](benchmark/bison/README.md#reading-the-results).

[All 54 results](benchmark/bison/results.md) · [Paired grammars](benchmark/bison/README.md#paired-sources)

## Your first parser

What is the extension of `archive.tar.gz`? A file browser might want `gz`. An archive tool might recognize `tar.gz`. One grammar can express both readings.

| Stem | Extension | How to get it |
| --- | --- | --- |
| `archive.tar` | `gz` | Try the longest stem first |
| `archive` | `tar.gz` | Try the shortest stem first, or reject `gz` in a Rust action |

### 1. Create a project

We recommend the [`rustylr` command-line tool](rusty_lr_executable/README.md). It checks your grammar, explains conflicts and generates a Rust module you can commit alongside the grammar. The `rusty_lr` crate includes only the runtime by default.

Use Rust 1.101 or later.

```sh
cargo new extensions
cd extensions
cargo install rustylr
cargo add rusty_lr
```

The CLI and runtime have [separate version numbers](#version-compatibility). To try unreleased changes, use both from the same checkout. If you installed `rusty_lr` 5.1 from crates.io, add `?` after the constructor call in step 4.

### 2. Write the grammar

Create `src/grammar.rustylr`. Rust items above `%%` go into the generated module. We only need a grammar here, so the file starts with `%%`.

<!-- source: grammar -->
```rust
%%
%tokentype char;
%start Name;

Name((String, String))
    : stem=.+ '.' suffix=.+ {
        (stem.into_iter().collect(), suffix.into_iter().collect())
    }
    ;
```

In this grammar, `%tokentype char;` makes each character a token. The pattern `.+` matches one or more characters, including dots. The quoted `'.'` matches one literal dot. Both sides must be nonempty. The Rust block turns the two character vectors into a pair of strings.

### 3. Generate the parser

```sh
rustylr src/grammar.rustylr src/parser.rs
```

Expect a **shift/reduce conflict** on `'.'`. At a dot, the parser can keep extending the stem (shift) or finish the stem here (reduce). The generator finds an input where both choices work and warns about the ambiguity. We want both, so we can use the generated parser as it stands.

<a name="one-result-or-many"></a>

### 4. Parse the filename

`%start Name;` generates a `NameContext`. `parse()` reads through the end of input and returns the first successful result. Replace `src/main.rs` with the following code.

<!-- source: main -->
```rust
mod parser;

fn main() -> Result<(), parser::ParseError> {
    let mut context = parser::NameContext::new(());
    let ((stem, extension), _) = context.parse("archive.tar.gz")?;
    println!("{stem} -> {extension}");
    Ok(())
}
```

Run `cargo run`.

<!-- generated: extensions -->
```text
archive.tar -> gz
```

The `_` ignores the successful branch's [user data](SYNTAX.md#userdata-type-optional). To see both results, replace the call to `parse()` and the `println!` with this loop.

```rust
for item in context.parse_all("archive.tar.gz")? {
    let ((stem, extension), _) = item?;
    println!("{stem} -> {extension}");
}
```

```text
archive.tar -> gz
archive -> tar.gz
```

`parse_all()` finds the same first result as `parse()`. Its iterator explores the remaining branches on demand. Each item can report an allocation error during backtracking. Stopping early skips any unexplored branches.

To get `tar.gz` first, change `stem=.+` to [`stem=.+?`](SYNTAX.md#greedy-and-lazy-quantifiers) and regenerate the parser. Both parses are still available.

Both methods accept token iterators. Pass a string directly to parse it as Unicode scalar values with `%tokentype char;` or as UTF-8 bytes with `%tokentype u8;`. A byte parser also accepts `&[u8]`. For tokens with source spans, use [`parse_with_locations()` or `parse_all_with_locations()`](SYNTAX.md#location-tracking).

If input arrives in chunks or you need to inspect the parser between tokens, use `feed_many()` or `feed()` and finish with `accept()` or `accept_all()`.

## Allocators and allocation failures

Every context constructor returns the context directly unless its name starts with `try_`. Use a `try_` constructor to handle an `AllocationError` yourself. See the [upgrade guide](rusty_lr_executable/README.md#upgrading-an-existing-parser) for changes since 5.1.

| Initial state | Returns the context | Returns `Result` |
| --- | --- | --- |
| User data and `Global` | `new(data)` | `try_new(data)` |
| Default user data and `Global` | `default()` or `with_default_userdata()` | `try_with_default_userdata()` |
| User data and an explicit allocator | `new_in(data, alloc)` | `try_new_in(data, alloc)` |
| Stack capacity and `Global` | `with_stack_capacity(data, n)` | `try_with_stack_capacity(data, n)` |
| Stack capacity and an explicit allocator | `with_stack_capacity_in(data, n, alloc)` | `try_with_stack_capacity_in(data, n, alloc)` |

Constructors that return a context directly and `reset` use Rust's standard allocation error handler, which normally aborts the process with `std`. Capacity overflow causes a panic. The `try_` variants report both failures, even with `Global`.

Use `context.reset(data)` to start over, or `context.try_reset(data)?` to handle a failure to allocate fresh stacks. Both methods reuse stack storage. After a large input followed by several short ones, a default context may return unusually large buffers to its allocator. To keep them available for another large input, supply a nonzero stack capacity or an explicit allocator when constructing the context.

Queries follow the same naming convention. For example, `context.can_accept()` returns a boolean and `context.try_can_accept()?` propagates allocation failures. Queries, debugging methods and `discard_branch()` panic on allocation failure unless you use their `try_` variants.

During parsing, the generated `ParseError` always distinguishes allocation failures from syntax errors.

For example, the filename parser can report invalid input to the user and let its caller handle allocation failures.

```rust
use rusty_lr::parser::{AllocationError, Failure};

fn print_name(input: &str) -> Result<(), AllocationError> {
    let mut context = parser::NameContext::try_new(())?;
    match context.parse(input) {
        Ok(((stem, extension), _)) => println!("{stem} -> {extension}"),
        Err(Failure::Syntax(error)) => eprintln!("Invalid filename at token {}", error.input_index),
        Err(Failure::Allocation(error)) => return Err(error),
    }
    Ok(())
}
```

On a syntax error, use `error.expected_tokens()` for terminal classes or `error.expected_token_str()` for their names. The parser [computes these diagnostics](rusty_lr_core/src/parser/nondeterministic/error.rs) from the failed branches without running their actions again.

An allocation failure during parsing stops the entire search, including pending alternatives. Call `context.reset(())` before parsing again. If you use `try_reset` and it fails, retry with fresh user data or drop the context. A [`parse_all()` iterator](#one-result-or-many) can also report an allocation failure after yielding earlier results.

The [call grammar](#expressive-grammar-syntax) uses `$allocator` so the returned argument vector keeps the allocator you chose. Here `?` converts a construction error into `Failure::Allocation`.

```rust
use std::alloc::System;

fn arguments(input: &str) -> Result<Vec<String, System>, parser::ParseError<System>> {
    let mut context = parser::CallContext::try_new_in((), System)?;
    let ((_, args), _) = context.parse(input)?;
    Ok(args)
}
```

The context allocator backs parser stacks, checkpoints, replay buffers, generated lists and automatic boxes. The `String` values built by the grammar's Rust actions still use `Global`. See [choosing an allocator](SYNTAX.md#allocator-type-optional) for custom types, the `allocator` binding in actions and fallible copies during backtracking.

<a name="conflict-diagnostics"></a>

## Understanding a conflict

A conflict means the parser has a choice. Sometimes later input settles it. Sometimes the same input has two complete parses, as with `archive.tar.gz`.

```sh
rustylr --analyze src/grammar.rustylr
```

For the filename grammar, the report shows two ways to use a dot. In the [addition grammar](example/diagnostics/multiple.rustylr), RustyLR marks the conflicting rule and shows both parses of `n+n+n` in search order.

![Terminal output showing the conflict on plus and the two groupings of three operands](images/ambiguity.svg)

A report of `k <= 3` means that at most three tokens, counting the current one, suffice to distinguish a pair of actions.

RustyLR can also show **why no fixed amount of lookahead will work**. In the [recursive example](example/diagnostics/multiple.rustylr), each extra `a` lets both branches read one more `d` before they need different endings.

![Terminal output showing two reductions that can share arbitrarily long runs of d](images/lookahead.svg)

[Read the diagnostic examples](example/diagnostics/README.md#reading-conflict-diagnostics) to reproduce these reports and see where the analysis can stop.

| What you want | What to use |
| --- | --- |
| Resolve operator precedence and associativity | [`%left`, `%right` and `%prec`](SYNTAX.md#operator-precedence) |
| Match a fixed number or range of items | [Counted repetition such as `Hex{8}` and `Digit{2,4}`](SYNTAX.md#counted-repetition) |
| Prefer one match and keep alternatives available | [Greedy and lazy patterns](SYNTAX.md#greedy-and-lazy-quantifiers) |
| Decide using information available at runtime | [`return Err(...)` in an action](SYNTAX.md#reduce-action-errors) |
| Keep alternatives inside one subtree and parse the rest once | [`%merge` actions](SYNTAX.md#merge) |
| Recover from a syntax error and continue parsing | [`error` productions](SYNTAX.md#panic-mode-error-recovery) |
| Fail the build on any unresolved conflict or only on confirmed ambiguity | [`%deny conflicts;` or `%deny ambiguity;`](SYNTAX.md#diagnostic-suppression) |

## Using RustyLR in a project

Run `rustylr src/grammar.rustylr src/parser.rs` whenever you change the grammar. The [same executable](rusty_lr_executable/README.md) also supports these workflows.

| Task | Command |
| --- | --- |
| [Check a committed parser in CI](rusty_lr_executable/README.md#check-a-generated-parser-in-ci) (unreleased) | `rustylr --check src/grammar.rustylr src/parser.rs` |
| [Check for new conflicts in CI](rusty_lr_executable/README.md#check-for-new-conflicts-in-ci) (unreleased) | `rustylr --check-conflicts conflicts.json src/grammar.rustylr` |
| Check the grammar without writing code | `rustylr --analyze src/grammar.rustylr` |
| Inspect a [state from a lookahead report](example/diagnostics/README.md#inspecting-a-conflict-state) | `rustylr --analyze src/grammar.rustylr --analysis-state N` |
| Inspect the initial parser state | `rustylr --analyze src/grammar.rustylr --state 0` |
| Start the language server | `rustylr lsp` |

For VS Code, install [RustyLR LSP](https://marketplace.visualstudio.com/items?itemName=ehwan.rustylr-lsp) and put `rustylr` on your `PATH`. See [editor setup](editors/vscode-rustylr/README.md).

### `no_std` support

RustyLR enables `std` by default. To run a generated parser on a target with `alloc` but no standard library, disable the default features in your application's `Cargo.toml`.

```toml
[dependencies]
rusty_lr = { version = "5", default-features = false }
```

The final application must provide a global allocator for `alloc`. Parser stacks, automatic `Box` values and lists such as `Item+` use it by default. See [choosing an allocator](SYNTAX.md#allocator-type-optional) for per-context allocation. Call `context.reset(userdata)` to reuse stack storage between inputs. The thread-local stack cache requires `std`.

Regenerate any checked-in parsers with a [compatible generator](#version-compatibility). In a `#![no_std]` crate, add `extern crate alloc;` at the crate root if your grammar or actions import types such as `alloc::vec::Vec`.

The CLI, procedural macros and build scripts run on the host. For `lr1!`, add `features = ["derive"]` to the dependency above. For `build.rs`, enable `build` only under `[build-dependencies]`. Both `build` and `tree` enable `std`, even with `default-features = false`. Check that other dependencies do not enable `std` for the target runtime.

The [`no_std` example](example/no_std) uses both generation methods and tests error recovery and multiple results.

### Version compatibility

Generated code records the internal generator version. When you create a context, `rusty_lr` checks its major and minor components and ignores patch differences. On a mismatch, context creation panics with the compatible runtime and CLI versions. Update the runtime or regenerate the parser with the indicated CLI.

The development checkout still reports the same versions as `v5.1.0`. Its generated error types have changed. When switching between the release and this checkout, use the CLI and runtime from the same revision, regenerate checked-in parsers and follow the [upgrade notes](rusty_lr_executable/README.md#upgrading-an-existing-parser).

## Examples

- [Calculator with lexer tokens](example/calculator/src/parser.rustylr) and [calculator with character input](example/calculator_u8/src/parser.rustylr)
- [JSON validator](example/json/src/parser.rustylr)
- [Conflict diagnostics and example grammars](example/diagnostics/README.md)
- [RustyLR's own grammar](rusty_lr_parser/src/parser/parser.rustylr)
- [Lua 5.4 parser](https://github.com/ehwan/lua_rust/blob/main/parser/src/parser.rs) and [C parser](https://github.com/ehwan/C-language-Parser-In-Rust/blob/3ba286acd37e8e540f74f3aca2857fe7e3bfcfe9/src/ast/parser.rustylr)

## Contributing

CI [tests both generators against both runtimes](scripts/compatibility/README.md). Run `python3 scripts/check_compatibility.py` to reproduce the results locally with the `v5.1.0` tag available.

Issues and pull requests are welcome. Run [`./scripts/bootstrap_test.sh`](scripts/bootstrap_test.sh) to check self-hosting, [diagnostic examples](example/diagnostics/README.md#maintaining-the-examples) and workspace tests. The script also runs a [seeded grammar comparison](scripts/grammar-diff/README.md) across optimization levels and table layouts.

The [chunk tests](rusty_lr/tests/chunks.rs) compare complete and incremental parses across every partition of short inputs and 16 seeded partitions per long input. To replay a mismatch, run `CHUNK_SEED=42 cargo test -p rusty_lr --features derive --test chunks` with the reported seed (default 42). Cuts are UTF-8 byte offsets. Repeated offsets mark empty chunks.

CI runs the bootstrap tests on the latest stable Rust and checks the minimum supported Rust version (MSRV) separately. To run the same MSRV tests used before [publishing](scripts/release.py), install the toolchain with `rustup toolchain install 1.101.0 --profile minimal` and run `python3 scripts/release.py msrv`. CI also compiles the [Bison comparison](benchmark/bison/README.md#reproduce) on the MSRV.

## License

RustyLR is available under either the [Apache License 2.0](LICENSE-APACHE) or the [MIT License](LICENSE-MIT).
