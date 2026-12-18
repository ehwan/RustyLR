# RustyLR

[![crates.io](https://img.shields.io/crates/v/rusty_lr.svg)](https://crates.io/crates/rusty_lr)
[![docs.rs](https://docs.rs/rusty_lr/badge.svg)](https://docs.rs/rusty_lr)

**RustyLR is a parser generator for Rust with lazy, depth-first backtracking.** Write a grammar with typed Rust actions. Feed each token once and take the first successful parse or iterate over as many as you need.

[Get started](#your-first-parser) · [Parsing benchmarks](#parsing-benchmarks) · [Grammar reference](SYNTAX.md) · [Conflict diagnostics](example/diagnostics/README.md) · [CLI](rusty_lr_executable/README.md) · [Examples](#examples)

**See why a grammar branches.** The [example grammar](example/diagnostics/multiple.rustylr) allows two ways to group the expression `n+n+n`. RustyLR points to the rule, shows both parses and tells you which one runs first.

![Terminal output showing the conflict on plus and the two groupings of three operands](images/ambiguity.svg)

**Watch the parser backtrack.** In this animation, the parser tries the same rule for `1+2*3` and `4+5+6`. After `4+5`, it expects `*`. When it sees `+`, the parser returns to checkpoint **CP2** and replays `+5` on the other branch. The first expression stays on the stack.

![Animation of the parser restoring CP2, replaying two buffered tokens and accepting the input](images/glr_dfs.svg)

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

If you only want the first answer, replace the result loop with these lines.

```rust
let ((stem, extension), _) = context.accept()?;
println!("{stem} -> {extension}");
```

Both calls signal end of input and look for the first success immediately. They can discover new choices even at that point. Either call ends the current parse, including on failure. Each result is a pair of the value returned by the start rule and that branch's [user data](SYNTAX.md#userdata-type-optional). The example ignores the user data with `_`.

`accept_all()` hands the rest of the search to an iterator. Asking for the next result resumes depth-first search (DFS). Equal values from distinct paths are preserved. Use `.take(2)` to check for a second parse, or stop as soon as you have what you need. Dropping the iterator skips the unexplored alternatives.

## How backtracking works

Consider `notes.txt`. The greedy stem can consume the whole string, leaving no dot for the separator. When that path fails, RustyLR returns to the choice it saved at the dot, finishes the stem as `notes` and replays the remaining input to match `txt`. Your code feeds each character just once.

The parser saves a **checkpoint** at a choice and returns to the most recent untried choice first. With no live checkpoints, it moves tokens directly through the parser without buffering input for replay or cloning the stack. A late failure can require replaying a long suffix. Asking for one more success can mean trying many failing paths.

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

With the greedy stem, the first action rejects `gz`. RustyLR then tries the earlier dot and succeeds with `tar.gz`. The ambiguity warning still makes sense. The generator checks the grammar without executing your Rust code.

### Keeping state across branches

Use `NameContext::new(state)` with [`%userdata`](SYNTAX.md#userdata-type-optional) to give actions access to a symbol table or a list of diagnostics. Tokens, stored semantic values and user data must implement `Clone`.

A checkpoint saves a clone of the user data. Each branch can update its own `Vec<String>` through `data`. Shared objects such as `Rc<Cell<_>>` stay shared, and backtracking cannot undo a file write. Collect messages in user data and print them after choosing a parse.

For large branch-local values, `rusty_lr::parser::semantic_value::Shared<T>` shares storage until a branch takes a mutable reference. The first write to a shared value clones it. Interior mutation through a shared reference remains visible to other branches.

### Keeping two readings in one subtree

Suppose `x` in `f(x);` can name a variable or a type. You need a symbol table to decide which reading fits. With [`%merge Name`](SYNTAX.md#merge), you can keep both readings in the argument and build the call once.

![DFS saves the type reading at CP1, reduces x as a variable, then combines both Name values before shifting the closing parenthesis](images/glr_merge.svg)

Watch the closing parenthesis. It stays under the input cursor while RustyLR checks CP1. Both reductions produce `Name` for the same `x` above the same stack prefix. In this example, the [merge action](SYNTAX.md#merge) returns `["variable", "type"]`, and the parser shifts `)` and `;` just once. RustyLR does not guarantee the order of the alternatives.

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

### Moving to RustyLR 5

Regenerate parsers with `rustylr` 2 and update the runtime to `rusty_lr` 5. Replace `%nooptim;` with [`%optimize none;`](SYNTAX.md#optimization-levels). The default level is `balanced`.

| Task | Default locations | Explicit locations |
| --- | --- | --- |
| Feed one token | `feed(token)` | `feed_location(token, span)` |
| Feed a chunk, leaving EOF open | `feed_many(tokens)` | `feed_many_with_locations(pairs)` |
| Feed and finish with implicit EOF | `parse(tokens)` | `parse_with_locations(pairs)` |
| Finish with the first result | `accept()` | `accept_location(end..end)` |
| Iterate over all results | `accept_all()` | `accept_all_location(end..end)` |

Each pair is `(token, location)`. To supply both token spans and an explicit EOF span, call `feed_many_with_locations` followed by `accept_location`. Batch methods may read past an error. Use the reported input index to locate it.

Replace `context.is_empty()` with `context.is_invalid()`. Using a finished context again without resetting it triggers a debug assertion. With debug assertions disabled, `error.is_invalid_context()` distinguishes this misuse from the original parse error. Forced reductions can run before failure, and the parser can skip actions on impossible branches. External effects persist. Keep branch-dependent work in user data.

## Parsing benchmarks

We timed parsers generated by RustyLR 5 and GNU Bison 3.8.2 on **54 inputs across 11 grammars**. Each parser starts fresh and runs on one logical CPU at a time. The timer includes semantic actions and result construction. Parser generation, compilation and input preparation happen before timing.

![Elapsed time in microseconds for seven inputs, with balanced and speed batches compared to Bison on a logarithmic scale](benchmark/bison/comparison.svg)

**Bison = 100% of elapsed time. Lower is faster.** The summary gives each input equal weight. Best and worst refer to different inputs. The graph shows seven examples.

| RustyLR mode | Best | Median | Geometric mean | Worst |
| --- | ---: | ---: | ---: | ---: |
| Single-token input, balanced | 37.87% | 116.04% | 141.85% | 3,153.79% |
| Batch input, balanced | 21.59% | 103.40% | 127.24% | 3,125.86% |
| Batch input, speed | 23.21% | 79.24% | 94.01% | 3,162.36% |

With [`%optimize speed;`](SYNTAX.md#optimization-levels), batch parsing took **64.17%** of Bison time across 35 deterministic cases, **174.27%** across eight boundary and EOF cases, and **202.27%** across 11 GLR cases (geometric means). The fastest relative case was a JSON string with many escapes. The largest gap was a declaration grammar with 256 results. RustyLR replayed branches and Bison GLR combined sets of values, taking 105.113 µs and 3.324 µs respectively.

These measurements come from one machine. The AST implementations also differ in string ownership. See [all timings](benchmark/bison/results.md), [paired grammars and methodology](benchmark/bison/README.md) and [reproduction commands](benchmark/bison/README.md#reproduce).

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
