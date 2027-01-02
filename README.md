# RustyLR

[![crates.io](https://img.shields.io/crates/v/rusty_lr.svg)](https://crates.io/crates/rusty_lr)
[![docs.rs](https://docs.rs/rusty_lr/badge.svg)](https://docs.rs/rusty_lr)

**RustyLR is an LR parser generator for Rust.** Write a grammar with typed Rust actions. When input has several valid interpretations, take the first, explore them all or combine them in the grammar.

[Get started](#your-first-parser) · [Playground](#playground) · [Grammar reference](SYNTAX.md) · [Runtime](RUNTIME.md) · [CLI](rusty_lr_executable/README.md) · [Verification](#verification-with-lean) · [Benchmarks](#parsing-benchmarks) · [`no_std`](RUNTIME.md#no_std-support) · [Examples](#examples)

## Expressive grammar syntax

Parse `add(x,y);` into `("add", ["x", "y"])` directly from characters. The [`$sep` pattern](SYNTAX.md#repetition-and-lists) collects arguments into a vector and handles empty calls like `ping();` too.

```rust
%%
%tokentype char;
%start Call;

Call(_) : name=Word '(' args=$sep(Word, ',') ')' ';' { (name, args) };
Word(String) : letters=['a'-'z']+ { letters.into_iter().collect() };
```

RustyLR [infers the result type](SYNTAX.md#result-types) of `Call(_)` from `(name, args)`.

```rust
let mut context = parser::CallContext::new();
let (name, args) = context.parse("add(x,y);")?;
assert_eq!(name, "add");
assert_eq!(args, ["x", "y"]);
```

## Verification with Lean

The CLI can [export a certificate](verification/README.md#build-and-replay) for each parser it generates. The [Lean checker](verification/README.md#what-is-checked) reconstructs the LR tables and checks that optimization preserves [syntax acceptance and rejection](verification/Grammar.md#syntax-recognition) under the declared conflict policy. It verifies [DFS order and termination](verification/README.md#ordered-syntax-paths) for each start and every finite input. On request it also [bounds the depth of each logical LR stack](verification/README.md#optional-logical-stack-bound). These guarantees cover syntax before user actions and recovery.

On Linux x86-64 (glibc) and Windows x64, run `rustylr checker install` after `cargo install rustylr` when a matching binary release is available. The CLI and Cargo build scripts find the checker without a Lean installation or a change to `PATH`. Use `rustylr checker status` to see the selected executable. See [checker setup and source builds](verification/README.md#install-the-checker) for other platforms and unreleased versions.

The CLI and Cargo build scripts automatically run `rustylr-check` during generation, including [the parse of the grammar file](verification/Frontend.md) and [ambiguity replay](verification/README.md#ambiguity-replay). Use `--require-verification` in CI to fail if the checker is missing. The generated parser needs no checker and `parse()` does no extra work.

Use [`--require-path-equivalence`](verification/Paths.md#compare-syntax-paths-for-every-input) to compare syntax path counts and ordered builder choices with the unoptimized grammar for every start and input, including ambiguous inputs.

Use [`--require-action-contract FILE`](verification/Actions.md#check-all-productions-without-an-input) to check a separate specification of pure actions and merge operators for all original parse trees. Arbitrary Rust callbacks remain outside the proof. For an individual application input, [record and check a path witness](verification/Paths.md#check-one-path).

To require **at most one accepting LR path** per start and complete input, use [`--require-unique`](verification/Uniqueness.md). Optimized builds must also prove preservation from `%optimize none;`. An incomplete proof fails the build.

## Diagnostics

The [RGB parser](rusty_lr/examples/rgb.rs) rejects channel values above `255`. Its Rust action selects the digits to underline with the [`source` feature](SYNTAX.md#showing-the-source-of-an-error).

![RGB channel out of range in rgb(255, 256, 32). The underline marks 256 and the label gives the allowed range of 0 to 255.](images/rgb.svg)

<a name="how-backtracking-works"></a>

## Lazy backtracking

RustyLR explores alternatives depth first, finding [one result or many](#one-result-or-many) on demand. Here the parser expects `*` after `4+5`, sees `+` and returns to a checkpoint to try another path.

![Animation of the parser restoring CP2, replaying two buffered tokens and accepting the input](images/glr_dfs.svg)

Use the [backtracking profile](playground/README.md#profile-backtracking) to compare DFS choices across inputs. Enable the [`profile` feature](RUNTIME.md#profile-a-generated-parser) to count actual checkpoint resumes, buffered token attempts and Rust action rejections.

<a name="keeping-two-readings-in-one-subtree"></a>

## Selective merging

In `f(x);`, `x` could name a variable or a type. Use [`%merge Name`](SYNTAX.md#merge) to keep both readings in one value and build the call once.

![DFS saves the type reading at CP1, reduces x as a variable, then combines both Name values before shifting the closing parenthesis](images/glr_merge.svg)

## Parsing benchmarks

Across 11 grammars, RustyLR's default batch parser took at least 2% less time than GNU Bison on **42 of 54 inputs**. Each time is the geometric mean across [four code layouts](benchmark/bison/README.md#code-layouts). The chart shows six selected inputs with [`%optimize speed;`](SYNTAX.md#optimization-levels).

![Time per parse in microseconds for six selected inputs. GNU Bison is on the left of each pair and RustyLR in speed mode is on the right. Lower is faster.](benchmark/bison/comparison.svg)

[All 54 results from January 1, 2027](benchmark/bison/results.md) · [Methodology and trade-offs](benchmark/bison/README.md#reading-the-results)

## Your first parser

What is the extension of `archive.tar.gz`? A file browser might want `gz`. An archive tool might recognize `tar.gz`. One grammar can express both readings.

### 1. Create a project

Use Rust 1.101 or later. The `rustylr` CLI generates a Rust module and the `rusty_lr` crate supplies the runtime.

```sh
cargo new extensions
cd extensions
cargo install rustylr
cargo add rusty_lr
```

> This example uses `rustylr` 2.2 and `rusty_lr` 5.2. If you have a parser generated with an earlier CLI, follow the [upgrade guide](rusty_lr_executable/README.md#upgrading-an-existing-parser).

### 2. Write the grammar

Create `src/grammar.rustylr`. The `%%` line separates optional Rust items from the grammar.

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

Each character is a token. The pattern `.+` matches one or more characters, including dots. The literal `'.'` separates the stem from the suffix. The Rust action collects each part into a string.

### 3. Generate the parser

```sh
rustylr src/grammar.rustylr src/parser.rs
```

Expect a **shift/reduce conflict** on `'.'`. The parser can include a dot in the stem (shift) or finish the stem there (reduce). Both choices are intentional, so keep the generated parser.

If the [Lean checker](#verification-with-lean) is missing, the CLI warns and continues generating the parser.

### 4. Parse the filename

`%start Name;` generates a `NameContext`. `parse()` reads through the end of input and returns the first successful result. Replace `src/main.rs` with the following code.

<!-- source: main -->
```rust
mod parser;

fn main() -> Result<(), parser::ParseError> {
    let mut context = parser::NameContext::new();
    let (stem, extension) = context.parse("archive.tar.gz")?;
    println!("{stem} -> {extension}");
    Ok(())
}
```

Run `cargo run`.

<!-- generated: extensions -->
```text
archive.tar -> gz
```

## One result or many

The [greedy `.+`](SYNTAX.md#greedy-and-lazy-quantifiers) tries the longest stem first. To see both results, replace the `parse()` and `println!` lines with this loop.

```rust
for item in context.parse_all("archive.tar.gz")? {
    let (stem, extension) = item?;
    println!("{stem} -> {extension}");
}
```

```text
archive.tar -> gz
archive -> tar.gz
```

`parse_all()` finds the same first result as `parse()` and explores the remaining branches on demand. Splitting the input into chunks preserves [result order](RUNTIME.md#result-order) for the same generated parser. Stopping early skips unexplored branches. Each item can report an [allocation failure](RUNTIME.md#allocators-and-allocation-failures).

To try `tar.gz` first, change `stem=.+` to `stem=.+?` and regenerate the parser. Both results remain available.

### Rejecting a branch

Suppose your archive tool must reject `gz` on its own. Add `%error &'static str;` after `%start Name;` and replace the Rust action with this block.

```rust
{
    let extension: String = suffix.into_iter().collect();
    if extension == "gz" {
        return Err("gz is not an allowed extension");
    }
    (stem.into_iter().collect(), extension)
}
```

Regenerate the parser. With the original greedy rule, `parse("archive.tar.gz")` now returns `archive` and `tar.gz`. The action rejected only the first interpretation.

Each result is the start symbol’s value. To distinguish interpretations, include a label in the value, as in the [date parser](rusty_lr/examples/debugger.rs). See [values in reduce actions](SYNTAX.md#values-in-reduce-actions) for how to pass information from children to parents.

<a name="conflict-diagnostics"></a>

## Understanding a conflict

Run `rustylr --analyze src/grammar.rustylr` to inspect the choice at a dot. In this [addition example](example/diagnostics/multiple.rustylr), RustyLR highlights the conflicting rule and shows both parses of `n+n+n` in search order.

![Terminal output showing the conflict on plus and the two groupings of three operands](images/ambiguity.svg)

Keep both parses or use [precedence](SYNTAX.md#operator-precedence) to choose a grouping. The [diagnostics guide](example/diagnostics/README.md#reading-conflict-diagnostics) explains how to tell whether reading more input can resolve a conflict.

If no branch can process a token, an [`error` production](SYNTAX.md#panic-mode-error-recovery) can let parsing resume at a boundary such as a semicolon. Rejecting a branch in a Rust action does not trigger this recovery.

<a name="allocators-and-allocation-failures"></a>
<a name="no_std-support"></a>
<a name="version-compatibility"></a>

## Using RustyLR in a project

| Task | Where to start |
| --- | --- |
| Generate a parser and check it in CI | [CLI guide](rusty_lr_executable/README.md) · [Upgrading a parser](rusty_lr_executable/README.md#upgrading-an-existing-parser) |
| Generate a parser during compilation | [`lr1!` macro](example/glr/src/parser.rs) · [`build.rs`](example/calculator/build.rs) |
| Edit grammars with the language server | [VS Code setup](editors/vscode-rustylr/README.md) · [Other editors](rusty_lr_executable/README.md#language-server) |
| Parse tokens as they arrive | [Incremental input](RUNTIME.md#incremental-input) |
| Choose a custom allocator | [Allocators and allocation failures](RUNTIME.md#allocators-and-allocation-failures) |
| Run without `std` | [`no_std` with `alloc` and a global allocator](RUNTIME.md#no_std-support) |

## Examples

- [Calculator with lexer tokens](example/calculator/src/parser.rustylr) and [calculator with character input](example/calculator_u8/src/parser.rustylr)
- [JSON validator](example/json/src/parser.rustylr)
- [Configuration parser](rusty_lr/examples/zero_copy.rs) with [zero-copy keys and values](SYNTAX.md#borrowing-text-from-the-source)
- [Step through a live date parser](RUNTIME.md#stepping-through-a-live-parser) to inspect checkpoints and action errors
- [Travel search](rusty_lr/examples/completion.rs) with [keyword completion](RUNTIME.md#suggesting-the-next-word)
- [Symbol table](rusty_lr/examples/shared_values.rs) with [copy-on-write semantic values](SYNTAX.md#sharing-large-semantic-values)
- [Expression groupings](rusty_lr/examples/groupings.rs) under enumeration, merging and left associativity
- [RGB parser with source diagnostics](rusty_lr/examples/rgb.rs)
- [Conflict diagnostics and example grammars](example/diagnostics/README.md)
- [RustyLR's own grammar](rusty_lr_parser/src/parser/parser.rustylr)
- [Lua 5.4 parser](https://github.com/ehwan/lua_rust/blob/main/parser/src/parser.rs) and [C parser](https://github.com/ehwan/C-language-Parser-In-Rust/blob/3ba286acd37e8e540f74f3aca2857fe7e3bfcfe9/src/ast/parser.rustylr)

## Playground

[Open the Playground](https://ehwan.github.io/RustyLR/) to step through `2+3*4` and switch between its two trees. Try your own `.rustylr` file. The parser runs in your browser and skips Rust actions. [Playground guide](playground/README.md)

[![RustyLR Playground showing the two groupings of 2+3*4 and the tree for (2+3)*4](playground/preview.png)](https://ehwan.github.io/RustyLR/)

## Contributing

Issues and pull requests are welcome. See the [contributing guide](CONTRIBUTING.md) for bootstrap tests, documentation checks and the minimum supported Rust version.

## License

RustyLR is available under either the [Apache License 2.0](LICENSE-APACHE) or the [MIT License](LICENSE-MIT).
