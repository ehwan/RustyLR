# RustyLR

[![crates.io](https://img.shields.io/crates/v/rusty_lr.svg)](https://crates.io/crates/rusty_lr)
[![docs.rs](https://docs.rs/rusty_lr/badge.svg)](https://docs.rs/rusty_lr)

**RustyLR is an LR parser generator for Rust.** Write a grammar with typed Rust actions and let the parser explore ambiguous input.

[Get started](#your-first-parser) · [Benchmarks](#parsing-benchmarks) · [Grammar reference](SYNTAX.md) · [CLI](rusty_lr_executable/README.md) · [`no_std`](#no_std-support) · [Examples](#examples)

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

```rust
let mut context = parser::CallContext::with_default_userdata()?;
let ((name, args), _) = context.parse("add(x,y);")?;
assert_eq!(name, "add");
assert_eq!(args, ["x", "y"]);
```

## Conflict diagnostics

RustyLR [pinpoints the conflicting rule](example/diagnostics/README.md) and shows both parses of `n+n+n` in the order it tries them. [Conflict analysis](#understanding-a-conflict) can also explain why no fixed lookahead resolves a choice.

![Terminal output showing the conflict on plus and the two groupings of three operands](images/ambiguity.svg)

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

The CLI and runtime have [separate version numbers](#version-compatibility). To try unreleased changes, use both from the same checkout.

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
    let mut context = parser::NameContext::with_default_userdata()?;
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

The generated `ParseError` covers both syntax and allocation failures, including when using the default `Global` allocator. Match `rusty_lr::parser::Failure::Syntax(error)` to inspect `error.input_index` or `Failure::Allocation(error)` if the parser could not obtain storage. See [choosing an allocator](SYNTAX.md#allocator-type-optional) to use `new_in`.

To get `tar.gz` first, change `stem=.+` to [`stem=.+?`](SYNTAX.md#greedy-and-lazy-quantifiers) and regenerate the parser. Both parses are still available.

Both methods accept token iterators. Pass a string directly to parse it as Unicode scalar values with `%tokentype char;` or as UTF-8 bytes with `%tokentype u8;`. A byte parser also accepts `&[u8]`. For tokens with source spans, use [`parse_with_locations()` or `parse_all_with_locations()`](SYNTAX.md#location-tracking).

If input arrives in chunks or you need to inspect the parser between tokens, use `feed_many()` or `feed()` and finish with `accept()` or `accept_all()`.

## Understanding a conflict

A conflict means the parser has a choice. Sometimes later input settles it. Sometimes the same input has two complete parses, as with `archive.tar.gz`.

```sh
rustylr --analyze src/grammar.rustylr
```

For the filename grammar, the report shows two ways to use a dot. In other grammars you might see `k <= 3`. That means at most three tokens, counting the current one, suffice to distinguish this pair of actions.

RustyLR can also show **why no fixed amount of lookahead will work**. In the [recursive example](example/diagnostics/multiple.rustylr), each extra `a` lets both branches read one more `d` before they need different endings.

![Terminal output showing two reductions that can share arbitrarily long runs of d](images/lookahead.svg)

[Read the diagnostic examples](example/diagnostics/README.md#reading-conflict-diagnostics) to reproduce these reports and see where the analysis can stop.

| What you want | What to use |
| --- | --- |
| Resolve operator precedence and associativity | [`%left`, `%right` and `%prec`](SYNTAX.md#operator-precedence) |
| Prefer one match and keep alternatives available | [Greedy and lazy patterns](SYNTAX.md#greedy-and-lazy-quantifiers) |
| Decide using information available at runtime | [`return Err(...)` in an action](SYNTAX.md#reduce-action-errors) |
| Keep alternatives inside one subtree and parse the rest once | [`%merge` actions](SYNTAX.md#merge) |
| Recover from a syntax error and continue parsing | [`error` productions](SYNTAX.md#panic-mode-error-recovery) |
| Fail the build on any unresolved conflict or only on confirmed ambiguity | [`%deny conflicts;` or `%deny ambiguity;`](SYNTAX.md#diagnostic-suppression) |

## Using RustyLR in a project

Run `rustylr src/grammar.rustylr src/parser.rs` whenever you change the grammar. The [same executable](rusty_lr_executable/README.md) also supports these workflows.

| Task | Command |
| --- | --- |
| Check the grammar without writing code | `rustylr --analyze src/grammar.rustylr` |
| Inspect the initial parser state | `rustylr --analyze src/grammar.rustylr --state 0` |
| Start the language server | `rustylr lsp` |

For VS Code, install [RustyLR LSP](https://marketplace.visualstudio.com/items?itemName=ehwan.rustylr-lsp) and put `rustylr` on your `PATH`. See [editor setup](editors/vscode-rustylr/README.md).

### `no_std` support

RustyLR enables `std` by default. To run a generated parser on a target with `alloc` but no standard library, disable the default features in your application's `Cargo.toml`.

```toml
[dependencies]
rusty_lr = { version = "6", default-features = false }
```

The final application must provide a global allocator for `alloc`. Parser stacks, automatic `Box` values and lists such as `Item+` use it by default. See [choosing an allocator](SYNTAX.md#allocator-type-optional) for per-context allocation. Call `context.reset(userdata)?` to reuse stack storage between inputs. The thread-local stack cache requires `std`.

Regenerate any checked-in parsers with a [compatible generator](#version-compatibility). In a `#![no_std]` crate, add `extern crate alloc;` at the crate root if your grammar or actions import types such as `alloc::vec::Vec`.

The CLI, procedural macros and build scripts run on the host. For `lr1!`, add `features = ["derive"]` to the dependency above. For `build.rs`, enable `build` only under `[build-dependencies]`. Both `build` and `tree` enable `std`, even with `default-features = false`. Check that other dependencies do not enable `std` for the target runtime.

The [`no_std` example](example/no_std) uses both generation methods and tests error recovery and multiple results.

### Version compatibility

Generated code records the internal generator version. When you create a context, `rusty_lr` checks its major and minor components and ignores patch differences. On a mismatch, context creation panics with the compatible runtime and CLI versions. Update the runtime or regenerate the parser with the indicated CLI.

See the [upgrade notes](rusty_lr_executable/README.md#upgrading-an-existing-parser) when updating an existing project.

## Examples

- [Calculator with lexer tokens](example/calculator/src/parser.rustylr) and [calculator with character input](example/calculator_u8/src/parser.rustylr)
- [JSON validator](example/json/src/parser.rustylr)
- [Conflict diagnostics and example grammars](example/diagnostics/README.md)
- [RustyLR's own grammar](rusty_lr_parser/src/parser/parser.rustylr)
- [Lua 5.4 parser](https://github.com/ehwan/lua_rust/blob/main/parser/src/parser.rs) and [C parser](https://github.com/ehwan/C-language-Parser-In-Rust/blob/3ba286acd37e8e540f74f3aca2857fe7e3bfcfe9/src/ast/parser.rustylr)

## Contributing

Issues and pull requests are welcome. Run [`./scripts/bootstrap_test.sh`](scripts/bootstrap_test.sh) to check self-hosting, [diagnostic examples](example/diagnostics/README.md#maintaining-the-examples) and workspace tests.

## License

RustyLR is available under either the [Apache License 2.0](LICENSE-APACHE) or the [MIT License](LICENSE-MIT).
