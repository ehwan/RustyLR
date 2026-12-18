# RustyLR

[![crates.io](https://img.shields.io/crates/v/rusty_lr.svg)](https://crates.io/crates/rusty_lr)
[![docs.rs](https://docs.rs/rusty_lr/badge.svg)](https://docs.rs/rusty_lr)

**RustyLR is an LR parser generator for Rust.** Write a grammar with typed Rust actions and let the parser explore ambiguous input.

[Get started](#your-first-parser) · [Benchmarks](#parsing-benchmarks) · [Grammar reference](SYNTAX.md) · [CLI](rusty_lr_executable/README.md) · [Examples](#examples)

## Expressive grammar syntax

Parse `add(x,y);` into `("add", ["x", "y"])` directly from characters. The [`$sep` pattern](SYNTAX.md#repetition-and-lists) collects arguments into a vector and handles empty calls like `ping();` too.

```rust
%%
%tokentype char;
%start Call;

Call((String, Vec<String>))
    : name=Word '(' args=$sep(Word, ',') ')' ';' { (name, args) }
    ;

Word(String) : letters=Letter+ { letters.into_iter().collect() };
Letter(char) : ['a'-'z'];
```

## Conflict diagnostics

RustyLR [pinpoints the conflicting rule](example/diagnostics/README.md) and shows both parses of `n+n+n` in the order it tries them. [Conflict analysis](#understanding-a-conflict) can also explain why no fixed lookahead resolves a choice.

![Terminal output showing the conflict on plus and the two groupings of three operands](images/ambiguity.svg)

## Lazy backtracking

Feed each token once. Take the first parse or [explore alternatives on demand](#how-backtracking-works).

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

With [`%optimize speed;`](SYNTAX.md#optimization-levels) and batch input, RustyLR parsed **36 of 54 inputs** faster than GNU Bison across 11 grammars. On a JSON string with 1,024 Unicode escapes, RustyLR reached **4.31× Bison's throughput**.

![Time per parse for six selected inputs, with Bison on the left and RustyLR on the right.](benchmark/bison/comparison.svg)

Across all inputs, RustyLR took **79.2% of Bison's time** at the median and **94.0%** by geometric mean.

[All 54 results](benchmark/bison/results.md) · [Paired grammars](benchmark/bison/README.md#paired-sources)

## Your first parser

What is the extension of `archive.tar.gz`? A file browser might want `gz`. An archive tool might recognize `tar.gz`. One grammar can express both readings.

| Stem | Extension | How to get it |
| --- | --- | --- |
| `archive.tar` | `gz` | Try the longest stem first |
| `archive` | `tar.gz` | Try the shortest stem first, or reject `gz` in a Rust action |

### 1. Create a project

We recommend the [`rustylr` command-line tool](rusty_lr_executable/README.md). It checks your grammar, explains conflicts and generates a Rust module you can commit alongside the grammar. The `rusty_lr` crate includes only the runtime by default.

Use Rust 1.85 or later.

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

### 4. See both results

`%start Name;` generates a `NameContext`. Replace `src/main.rs` with the following code.

<!-- source: main -->
```rust
mod parser;

fn main() -> Result<(), parser::ParseError> {
    let mut context = parser::NameContext::with_default_userdata();
    for ch in "archive.tar.gz".chars() {
        context.feed(ch)?;
    }

    for ((stem, extension), _) in context.accept_all()? {
        println!("{stem} -> {extension}");
    }
    Ok(())
}
```

Run `cargo run`.

<!-- generated: extensions -->
```text
archive.tar -> gz
archive -> tar.gz
```

Change `stem=.+` to `stem=.+?`, regenerate the parser and run it again. The two lines swap places. [Greedy and lazy patterns](SYNTAX.md#greedy-and-lazy-quantifiers) change which choice runs first while keeping the fallback.

## One result or many

Use `accept()` for the first result or `accept_all()` to explore alternatives. Both signal EOF, search for the first success and end the current parse, even on error. Each result pairs the start value with its branch's [user data](SYNTAX.md#userdata-type-optional).

```rust
let ((stem, extension), _) = context.accept()?;
println!("{stem} -> {extension}");
```

The `accept_all()` iterator resumes depth-first search on demand and preserves duplicates. Use `.take(2)` to check for ambiguity. Dropping the iterator skips the remaining paths.

## How backtracking works

RustyLR saves a **checkpoint** at each choice. If a path fails, it returns to the most recent untried choice and replays buffered tokens. With no live checkpoints, it skips replay buffering and stack cloning.

### Using Rust to choose a parse

Suppose the archive tool supports only `.tar.gz` and `.tar.xz`. Start with the original greedy grammar. Add `%error &'static str;` below `%start Name;` and replace the action with this block.

```rust
{
    let extension: String = suffix.into_iter().collect();
    if extension != "tar.gz" && extension != "tar.xz" {
        return Err("unsupported archive format");
    }
    (stem.into_iter().collect(), extension)
}
```

The action rejects `gz`, so RustyLR tries the earlier dot and accepts `tar.gz`. The generator still reports the ambiguity because it never runs your actions.

### Keeping state across branches

Declare [`%userdata`](SYNTAX.md#userdata-type-optional) and pass your initial state to `NameContext::new(state)`. Tokens, semantic values and user data must implement `Clone`.

Checkpoints clone user data, so each branch can collect diagnostics in its own `data`. Backtracking cannot undo file writes or mutations through shared references such as `Rc<Cell<_>>`. For large values, `rusty_lr::parser::semantic_value::Shared<T>` provides copy-on-write storage.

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
| Decide using information available at runtime | [`return Err(...)` in an action](#using-rust-to-choose-a-parse) |
| Keep alternatives inside one subtree and parse the rest once | [`%merge` actions](SYNTAX.md#merge) |
| Fail the build on any unresolved conflict or only on confirmed ambiguity | [`%deny conflicts;` or `%deny ambiguity;`](SYNTAX.md#diagnostic-suppression) |

## When parsing fails

The filename `notes.` needs an extension. Use `can_accept()` to check whether the grammar allows EOF without running any actions. A Rust action can still reject a syntactically valid path.

```rust
let mut context = parser::NameContext::with_default_userdata();
context.feed_many("notes.".chars())?;
assert!(!context.can_accept());
let ((_, extension), _) = context.parse("txt".chars())?;
assert_eq!(extension, "txt");
```

`feed` first tries [grammar recovery](SYNTAX.md#panic-mode-error-recovery) when every branch reaching the token fails with `NoAction`. Recovery can succeed and parsing can continue. A `ReduceAction` error rejects just that branch. Other branches may still succeed.

**A returned error ends the parse.** Inspect `error.input_index` (zero-based, with EOF at the token count), `error.location` and `error.branch_errors`. Start another input with `context.reset(userdata)`. Use `can_feed(&token)` to probe a candidate before committing to it.

Batch methods may read past an error. Use `feed_many_with_locations` with `(token, location)` pairs to report source spans and `accept_location(end..end)` to specify the EOF position. Actions may run before failure or be skipped on impossible branches. Keep branch-dependent work in user data.

## Using RustyLR in a project

Run `rustylr src/grammar.rustylr src/parser.rs` whenever you change the grammar. The [same executable](rusty_lr_executable/README.md) also supports these workflows.

| Task | Command |
| --- | --- |
| Check the grammar without writing code | `rustylr --analyze src/grammar.rustylr` |
| Inspect the initial parser state | `rustylr --analyze src/grammar.rustylr --state 0` |
| Start the language server | `rustylr lsp` |

For VS Code, install [RustyLR LSP](https://marketplace.visualstudio.com/items?itemName=ehwan.rustylr-lsp) and put `rustylr` on your `PATH`. See [editor setup](editors/vscode-rustylr/README.md).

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
