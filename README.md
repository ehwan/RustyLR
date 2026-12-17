# rusty_lr

[![crates.io](https://img.shields.io/crates/v/rusty_lr.svg)](https://crates.io/crates/rusty_lr)
[![docs.rs](https://docs.rs/rusty_lr/badge.svg)](https://docs.rs/rusty_lr)

***A Bison-like parser generator and compiler frontend for Rust. It generates optimized IELR(1) and LALR(1) parsing tables, supporting both deterministic LR and Lazy-Backtracking GLR parsing.***

RustyLR is a robust parser generator that converts context-free grammars into optimized IELR(1) or LALR(1) tables. It seamlessly integrates with the Rust ecosystem, allowing you to write custom reduce actions directly in Rust with rich, diagnostic-driven error reporting. 

Highly inspired by classic tools like *Bison* and *Yacc*, RustyLR uses a familiar syntax while offering modern features such as state optimization, location tracking, Lazy-Backtracking GLR parsing, and compile-time/runtime conflict resolution.

![RustyLR Conflict Diagnostics and Precedence Resolution](images/title.svg)

*Lazy-Backtracking GLR (`<Start>Context`) — single active branch, lazy checkpoints, automatic backtracking, and buffered replay:*

![Lazy-Backtracking GLR Parsing](images/glr_dfs.svg)

<details>
<summary>Optional: Breadth-First GLR (<code>&lt;Start&gt;BfsContext</code>)</summary>

*Breadth-first GLR (`<Start>BfsContext`) on the same grammar & input — shared-prefix branching, parallel shift, and dynamic pruning:*

![GLR Parsing with Shared-Prefix Branching](images/glr_branching.svg)

</details>

## Features

- **Custom Reduce Actions:** Define actions directly in Rust to build abstract syntax trees (ASTs) or custom data structures easily.
- **Automatic Parser Optimization:** Shrinks parsing tables and boosts runtime performance by grouping terminal symbols that exhibit identical behavior across parser states.
- **Multiple Parsing Strategies:** Supports minimal-LR(1) (IELR-style) and LALR(1) tables with deterministic LR and Lazy-Backtracking GLR execution.
- **Lazy-Backtracking GLR:** Resolves shift/reduce and reduce/reduce conflicts at runtime using lazy checkpoints and buffered token replay, incurring zero token buffering and zero stack/`UserData` cloning on deterministic spans.
- **Bounded repetition stacks** — DFS and BFS can parse runs of discarded terminals with an optional single-terminal separator with constant parser stack depth when the repetition passes local LR state checks, including grammars with unrelated conflicts, recovery rules, or standard integer range locations. See [GLR parsing](GLR.md) for eligibility.
- **Detailed Diagnostics:** Reports ambiguous parses and examples where branches expect different later tokens, generates concrete counterexample parse trees (including `parsed as` vs `instead of` for resolved conflicts and DFS `chosen` vs `shadowed` parses in GLR mode), and logs optimization passes.
- **Static & Dynamic Conflict Resolution:** Resolve grammar conflicts at compile time (precedence/associativity) or dynamically at runtime via semantic pruning (`Err`, `*shift = false`, `discard_branch()`).
- **Location Tracking:** Automatically tracks positions of tokens and non-terminals, simplifying error reporting in compiler diagnostics.
- **State Machine Debugging:** The `rustylr` CLI provides a `--state` flag to inspect and visualize the generated state machine, making conflict debugging straightforward.

---

## Quick Start: Using the `rustylr` CLI

The recommended way to use RustyLR is via the standalone `rustylr` CLI executable. It offers faster compilation, comprehensive grammar diagnostics, and interactive tools for debugging state machines.

### 1. Add `rusty_lr` to your dependencies
Add the runtime library to your `Cargo.toml`. The generated parser will depend on it.

```toml
[dependencies]
rusty_lr = "..." # Ensure this matches the version of the CLI executable
```

### 2. Install the `rustylr` CLI
Install the command-line generator from crates.io using Cargo:

```bash
cargo install rustylr
```

### 3. Create a Grammar File
Create a grammar file, e.g., `src/grammar.rustylr`. Any Rust code placed *above* the `%%` delimiter is copied directly to the generated parser file. The section *below* `%%` defines directives and production rules.

```rust
// src/grammar.rustylr

#[derive(Debug, Clone, Copy)]
pub enum Token {
    Num(i32),
    Plus,
    Minus,
    Mul,
    Div,
    LParen,
    RParen,
}

%%

// Define the terminal symbol type (token type) and the start symbol
%tokentype Token;
%start Expr;

// Declare operator precedence and associativity (lowest to highest)
%left plus minus;
%left mul div;

// Map grammar terminals to Token enum variants
%token num Token::Num(_);
%token plus Token::Plus;
%token minus Token::Minus;
%token mul Token::Mul;
%token div Token::Div;
%token lparen Token::LParen;
%token rparen Token::RParen;

// Production rules
// Expr(i32) means the non-terminal Expr returns an i32.
// In the action block `{ ... }`, reference RHS symbols by their names.
Expr(i32)
    : e1=Expr plus e2=Expr   { e1 + e2 }
    | e1=Expr minus e2=Expr  { e1 - e2 }
    | e1=Expr mul e2=Expr    { e1 * e2 }
    | e1=Expr div e2=Expr    { e1 / e2 }
    | lparen e=Expr rparen   { e }
    | num {
        if let Token::Num(val) = num {
            val
        } else {
            unreachable!()
        }
    }
    ;
```

### 4. Generate the Parser Code
Run the CLI to compile your grammar into a Rust module:

```bash
rustylr src/grammar.rustylr src/parser.rs
```

### 5. Parse a Token Stream
Initialize the state context with initial user data (or `with_default_userdata()` when the user data type implements `Default`), and feed your terminal symbols (tokens) to it:

```rust
// src/main.rs
mod parser;
use parser::Token;

fn main() {
    // Represents the expression: 3 + 4 * 2
    let tokens = vec![
        Token::Num(3),
        Token::Plus,
        Token::Num(4),
        Token::Mul,
        Token::Num(2),
    ];

    let mut context = parser::ExprContext::with_default_userdata();

    for token in tokens {
        if let Err(err) = context.feed(token) {
            eprintln!("Parse error: {}", err);
            return;
        }
    }

    match context.accept() {
        Ok((result, _userdata)) => {
            println!("Parsed result: {}", result); // Output: 11
        }
        Err(err) => {
            eprintln!("Failed to finalize parsing: {}", err);
        }
    }
}
```

> [!IMPORTANT]
> The `rustylr` CLI executable and the `rusty_lr` library in your `Cargo.toml` must be from compatible releases. Generated parsers record an internal generator version, and `rusty_lr` checks that it is compatible when a parser context is created. If they do not match, the runtime panics with a message that tells you which `rusty_lr` version to use or which `rustylr` version to re-emit with.

---

## Generated Code Structure

The generated parser module contains several generated components tailored to your start symbol:
- **`Parser`**: A lightweight struct containing the static parsing tables. [(docs)](https://docs.rs/rusty_lr/latest/rusty_lr/parser/trait.Parser.html)
- **`<Start>Context`**: The default parsing context for that start symbol. It initializes the correct start state, accepts input tokens (`feed()` / `feed_location()` returning `Result<(), ParseError>`), and returns the typed `(start_value, userdata)` pair when `accept()` finalizes parsing. For `%glr;` grammars, `<Start>Context` is an alias of `<Start>DfsContext` (Lazy-Backtracking GLR). [(LR docs)](https://docs.rs/rusty_lr/latest/rusty_lr/parser/deterministic/struct.Context.html) [(GLR docs)](https://docs.rs/rusty_lr/latest/rusty_lr/parser/nondeterministic/dfs/struct.Context.html)
- **`<Start>DfsContext`** (`%glr;` only): Explicit alias for the default Lazy-Backtracking GLR context.
- **`<Start>BfsContext`** (`%glr;` only): Optional breadth-first GLR context sharing the same generated parsing tables, advancing all active branches simultaneously and supporting `accept_all()` and per-feed pruned-branch diagnostics via `FeedSuccess::errors`. [(GLR BFS docs)](https://docs.rs/rusty_lr/latest/rusty_lr/parser/nondeterministic/struct.BfsContext.html)

The generated module also includes `Rule`, `Tables`, `ParseError`, `TerminalClasses`, `NonTerminals`, and `Data` types used by the runtime and debugging APIs. Contexts store parsed symbol values as a `Vec` of the generated `Data` semantic-value storage type.

Generated contexts implement `Clone` when their runtime storage and user data satisfy the required `Clone` bounds. The generated `Data` storage implements `Clone` conditionally, so terminal and non-terminal value types stored by the parser must implement `Clone` only when cloning contexts or using parser modes that clone runtime branches.

### Feeding Tokens
You can feed terminal symbols either with or without location information:
```rust
// Basic feeding
context.feed(token);

// Location-aware feeding (requires %location in grammar)
context.feed_location(token, token_location);
```

Feed failures are classified by cause. `NoAction` means the CFG cannot consume the lookahead terminal; it leaves the parser stack and user data unchanged, and the same context can be fed again. `NoAction` is the only failure kind that can enter panic-mode recovery. `ReduceAction` means the terminal was grammatically feedable, but a runtime semantic action failed. In deterministic mode, `ReduceAction` moves user data into the error and consumes the context; later `feed()` or `accept()` attempts return `ParseError::ConsumedContext`. `accept()` borrows the context mutably: `NoAction` leaves it reusable, while successful acceptance moves the result and user data out and consumes the context. In GLR mode, `ReduceAction` consumes only the branch that failed. If every branch fails, branches that only saw `NoAction` are restored and the context remains reusable; the whole context is consumed only when no reusable branch remains.

---

## Lazy-Backtracking GLR Parsing

RustyLR provides native support for **Lazy-Backtracking GLR** parsing. When you add the `%glr;` directive to a grammar, RustyLR handles shift/reduce and reduce/reduce conflicts at runtime instead of rejecting them at compile time.

By default, `%glr;` generates `<Start>Context` (an alias of `<Start>DfsContext`) powered by **Lazy-Backtracking GLR**:
- It maintains **one active branch** at a time, recording lazy checkpoints at conflict points and automatically backtracking with buffered token replay if the active branch fails on a later token.
- On deterministic spans with no live checkpoints, it performs **zero token buffering and zero `UserData`/stack cloning**, approaching deterministic parser performance (trade-off: failing after a long ambiguous span replays buffered tokens from the checkpoint).
- `feed()` and `feed_location()` return `Result<(), ParseError>` (matching deterministic LR), `accept()` returns the first valid `(start_value, userdata)` pair and consumes the context, and `discard_branch()` lets you explicitly reject the current branch and advance to the next valid alternative.
- `UserData` is branch-local and cloned at checkpoints so each branch owns independent state. When every branch reaching a token fails, `ParseError::branch_errors` reports each branch's failure; `NoAction` branches are restored for reuse, while `ReduceAction` branches are consumed.

If you specifically need all ambiguous parse trees at once (`accept_all()`) or per-feed pruned sibling diagnostics (`FeedSuccess::errors`), `%glr;` also provides an optional breadth-first context (`<Start>BfsContext`) sharing the same parsing tables.

![GLR Conflict Diagnostics](images/glr_diagnostics.svg)

For more details, see [GLR.md](GLR.md).

---

## Error Handling and Conflict Resolution

RustyLR provides multiple tools to resolve grammar ambiguities and handle parsing failures:
- **Panic-Mode Error Recovery:** Use the special `error` terminal to catch and recover from syntax errors. Unlike Bison's blocking loop-based recovery, RustyLR incrementally discards and merges subsequent unexpected terminal symbols into the `error` terminal's location span on each `feed()`, enabling reactive stream parsing and accurate diagnostic spans.
- **Operator Precedence:** Disambiguate expressions with `%left`, `%right`, and `%precedence` directives.
- **Recovery Precedence:** The reserved `error` terminal can also appear in precedence declarations when recovery productions need explicit shift/reduce conflict resolution.
- **Advanced Reduce Production Priority:** Resolve reduce/reduce conflicts with `%dprec` when precedence declarations are not enough.
- **Runtime Error Propagation:** Return custom `Err` payloads from reduce actions to signal semantic or parsing errors.

See [SYNTAX.md - Resolving Conflicts](SYNTAX.md#resolving-conflicts) for in-depth information.

---

## Location Tracking

Track input spans automatically across terminal symbols and non-terminals to print helpful compiler errors:

```rust
Expr(i32)
    : e1=Expr '+' e2=Expr {
        println!("Span of e1: {:?}", @e1);
        println!("Span of e2: {:?}", @e2);
        println!("Span of this Expr: {:?}", @$); // @$ (or @0) represents the current non-terminal's span
        e1 + e2
    }
    | Expr error Expr {
        println!("Syntax error recovery span: {:?}", @error);
        0 // Fallback value
    }
    ;
```

See [SYNTAX.md - Location Tracking](SYNTAX.md#location-tracking) for configuration details.

---

## Inspecting conflicts

Run `rustylr --analyze src/grammar.rustylr` to check a grammar without writing parser code. Unresolved deterministic conflicts still fail the check. GLR diagnostics show DFS exploration order, example continuations and, when proven, a local lookahead upper bound such as `k <= 3`. The count includes the current token. For some recursive conflicts the generator can also show [why no fixed lookahead suffices](GLR.md#reading-conflict-diagnostics). If neither proof succeeds, the diagnostic reports `unknown` and explains why the prefix search stopped.

By default, `lr1!` and Cargo build scripts summarize visible GLR conflicts once per grammar. The highest priority group comes with its DFS order and a suggested `%allow` directive. Confirmed ambiguities trigger warnings. Unknown or unbounded lookahead gets a note, and bounded lookahead gets a hint. Only ambiguity uses Rust's `deprecated` lint for GLR conflicts, so denying warnings can make it a build error.

Use `rusty_lr::lr1_with_diagnostics!` or enable `.cargo_conflict_warnings(true)` on the build script's `Builder` for one summary per GLR conflict group. The CLI and language server show full examples. [Reproduce the same conflicts through all four interfaces](example/diagnostics/README.md). See [Reading conflict diagnostics](GLR.md#reading-conflict-diagnostics) for an example and the scope of the analysis.

## State Machine Debugging

You can inspect the generated parser states using the `--state` option. This outputs a color-coded state listing showing core items, lookahead sets, transitions, and conflict reports.

```bash
rustylr src/grammar.rustylr --state 5
```

![State Machine Debug](images/state_option.png)

The `<Start>Context` also offers inspection utilities that are useful while debugging a parser:

```rust
let mut context = ExprContext::with_default_userdata();

// ... feed tokens ...

context.expected_token();  // Returns the expected symbols for the current state
context.can_feed(&token);  // Checks if a terminal can be fed next
println!("{:?}", context); // Prints debugging state information
```

`Debug` for a context reports parser-state data such as state stacks, semantic-value stacks, and user data. The root parser state is implicit; reported state stacks begin at the selected start branch. In GLR mode, this is grouped by active branch. With the `tree` feature enabled, syntax trees are available through the explicit `to_tree_list()` and `to_tree_lists()` inspection APIs.

---

## Editor Support

RustyLR provides LSP-based editor support through the `rustylr lsp` language server, which is included in the `rustylr` executable.

For VSCode, install [RustyLR LSP from the Visual Studio Marketplace](https://marketplace.visualstudio.com/items?itemName=ehwan.rustylr-lsp), or run:

```text
ext install ehwan.rustylr-lsp
```

The extension targets `*.rustylr` files and files named `rustylr.rs`. It provides diagnostics, quick fixes, formatting, go to definition, find references, hover documentation, inlay hints, semantic tokens, and completion. Conflict diagnostics include concrete counterexample parse trees, local lookahead bounds and reasons for inconclusive analysis, and GLR DFS shadowing hints with `%allow` quick fixes.

The VSCode extension launches the language server from the `rustylr` executable. Install it with:

```bash
cargo install rustylr
```

When installed this way, Cargo places the `rustylr` executable in Cargo's binary directory (commonly `~/.cargo/bin` on Unix-like systems). Make sure that directory is in your `PATH`; the extension looks for `rustylr` on `PATH` when no custom server command is configured.

The extension checks the installed `rustylr` major version before starting the server, ignores minor and patch differences, and suggests the exact versioned install command if the versions are incompatible.

The extension source is available in [`editors/vscode-rustylr`](editors/vscode-rustylr).

---

## Examples

- [Calculator (enum tokens)](https://github.com/ehwan/RustyLR/blob/main/example/calculator/src/parser.rustylr): A numeric expression parser using custom token enums.
- [Calculator (u8 tokens)](https://github.com/ehwan/RustyLR/blob/main/example/calculator_u8/src/parser.rustylr): A byte-stream numeric calculator.
- [JSON Validator](https://github.com/ehwan/RustyLR/blob/main/example/json/src/parser.rustylr): A validator checking JSON syntax.
- [Lua 5.4 Parser](https://github.com/ehwan/lua_rust/blob/main/parser/src/parser.rs): A complete parser for the Lua 5.4 programming language.
- [C Parser](https://github.com/ehwan/C-language-Parser-In-Rust/blob/3ba286acd37e8e540f74f3aca2857fe7e3bfcfe9/src/ast/parser.rustylr): An LR-based parser for the C programming language.
- [Bootstrap Parser](https://github.com/ehwan/RustyLR/blob/main/rusty_lr_parser/src/parser/parser.rustylr): RustyLR's own grammar parser, written using RustyLR.

---

## Cargo Features

- **`derive`** (default) exports the `lr1!` and `lr1_with_diagnostics!` macros.
- **`build`** enables the `rusty_lr::build` API for `build.rs`. Build dependencies can set `default-features = false` and `features = ["build"]` to omit the macros.
- **`tree`**: Enables explicit syntax tree inspection APIs such as `to_tree_list()` and `to_tree_lists()` for debugging.

---

## Grammar Syntax

RustyLR's syntax builds upon standard Yacc/Bison design but is optimized for Rust.

See [SYNTAX.md](SYNTAX.md) for the complete reference.

### Type Inference with `_`
You can omit explicit production return types using the `_` placeholder. RustyLR will infer the type based on identity productions and reduce actions:

```rust
Expr(_): Term;
```

If a circular dependency prevents inference, RustyLR will report a compilation error.

---

## Contributing

We welcome issues and pull requests!

### Project Structure

This repository is organized as a Cargo workspace:

- **`rusty_lr/`**: The main user-facing library. Add this to your `Cargo.toml`.
- **`rusty_lr_core/`**: The runtime engine, defining stack logic, deterministic parsing (`src/parser/deterministic`), and GLR parsing (`src/parser/nondeterministic`).
- **`rusty_lr_parser/`**: The grammar compilation engine. Parses RustyLR files, constructs parsing tables, and generates Rust output.
- **`rusty_lr_derive/`**: Procedural macro wrapper around `rusty_lr_parser`, providing the `lr1!` macro.
- **`rusty_lr_buildscript/`**: Helper API for running RustyLR in cargo build scripts.
- **`rusty_lr_executable/`**: The standalone `rustylr` CLI executable.
- **`scripts/`**: Automation, regression test suites, and helper scripts.

```mermaid
graph TD;
    subgraph User Facing
        rusty_lr;
        rusty_lr_executable;
    end

    subgraph Internal
        rusty_lr_derive;
        rusty_lr_buildscript;
        rusty_lr_parser;
        rusty_lr_core;
    end

    rusty_lr --> rusty_lr_core;
    rusty_lr --> rusty_lr_derive;
    rusty_lr --> rusty_lr_buildscript;

    rusty_lr_derive --> rusty_lr_parser;
    rusty_lr_buildscript --> rusty_lr_parser;
    
    rusty_lr_executable --> rusty_lr_buildscript;

    rusty_lr_parser --> rusty_lr_core;
```

### Versioning Policy
RustyLR separates its components into two parts:
1. The compiler CLI (`rustylr`)
2. The runtime library (`rusty_lr`)

To maintain Cargo compatibility, patch versions are incremented when changes are backwards-compatible (meaning previously generated parser files compile without errors with the new library version). If a change to the code generator requires updates to the runtime library API that break older generated code, a minor version bump is performed.

Generated parser files embed an internal generator version used during emission. At runtime, `rusty_lr` accepts generated code with the same compatible major and minor generator version and ignores patch differences. When the major or minor version differs, context creation panics and instructs the user to either use a compatible `rusty_lr` version or re-emit the parser with a compatible `rustylr` version.

---

## License

Dual-licensed under either:
- Apache License, Version 2.0 ([LICENSE-APACHE](LICENSE-APACHE) or http://www.apache.org/licenses/LICENSE-2.0)
- MIT license ([LICENSE-MIT](LICENSE-MIT) or http://opensource.org/licenses/MIT)
