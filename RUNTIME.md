# Using the RustyLR runtime

[Input](#choosing-an-input-method) · [Incremental parsing](#incremental-input) · [Reuse](#reusing-a-context) · [Errors](#handling-failures) · [Allocators](#allocators-and-allocation-failures) · [Value sizes](#measure-semantic-values) · [`no_std`](#no_std-support)

Each [`%start`](SYNTAX.md#start-symbol-must-defined) generates a context. The examples below use `NameContext` from the [filename tutorial](README.md#your-first-parser) and `CallContext` from the [call grammar](README.md#expressive-grammar-syntax). Use the [matching CLI and runtime](rusty_lr_executable/README.md#upgrading-an-existing-parser) when switching versions.

## Choosing an input method

| Input | First result | All results |
| --- | --- | --- |
| Complete input | `parse(input)` | `parse_all(input)` |
| Tokens paired with locations | `parse_with_locations(pairs)` | `parse_all_with_locations(pairs)` |
| After feeding the last chunk | `accept()` | `accept_all()` |

The first two rows consume the remaining input and finish at EOF. Use a string for Unicode scalar values with `%tokentype char;` or UTF-8 bytes with `%tokentype u8;`. A byte parser also accepts `&[u8]`. For custom tokens, pass an iterator of token values.

Each successful result pairs a value with the branch's [user data](SYNTAX.md#userdata-type-optional). The [all-results methods](README.md#one-result-or-many) find the first success before returning an iterator. Check both the method result and each item. Backtracking can run out of storage after earlier successes.

## Incremental input

Use `feed(token)` for one token or `feed_many(chunk)` for a batch. Only signal EOF after the last chunk. The first chunk below ends at a dot. It could separate the stem from the extension or be part of the stem.

```rust
let mut context = parser::NameContext::new(());
context.feed_many("archive.")?;
context.feed_many("tar.gz")?;
let ((stem, extension), _) = context.accept()?;
assert_eq!((stem.as_str(), extension.as_str()), ("archive.tar", "gz"));
```

If you already have the rest of the input, `context.parse("tar.gz")?` can replace the second `feed_many` and `accept` calls. The prefix stays in the context.

For [source locations](SYNTAX.md#location-tracking), feed `(token, location)` pairs with `feed_many_with_locations()`. The parser infers the EOF location unless you supply it with `accept_location()` or `accept_all_location()`.

### Stepping through a live parser

The [debugger example](rusty_lr/examples/debugger.rs) runs a generated parser with a fixed grammar and Rust actions. It reads a date in either day/month or month/day order and returns `(month, day)`. Run it from the repository root.

```sh
cargo run -q -p rusty_lr --features derive --example debugger -- '04/23;'
```

At each prompt, the token shown is the next one to process. Enter `step` or press Enter to feed one character, or to call `accept()` at EOF. Enter `run` to advance until the checkpoint count changes, the grammar blocks the next token or the input ends. Enter `quit` to stop.

1. Enter `run`. After the slash, the active branch reads `04` as the day. One checkpoint holds the other choice.
2. Enter `run` again. Processing `;` rules out month 23. At EOF the active data now says `"month first"` and the checkpoint count is zero.
3. Press Enter to accept `(4, 23)`.

Both readings of `04/05;` are valid. At EOF one checkpoint remains. This grammar tries the day first, so `accept()` returns `(5, 4)` and discards the other choice.

Try `04/31;` and enter `run`, then press Enter twice to stop before `;`. The grammar allows the semicolon. Press Enter again to see both rejections paired with their branch data. One branch has month 31 and the other has April 31.

To inspect your own parser, read `state_stack()` and `userdata()` on the active branch between calls to `feed()`. The state numbers refer to the final parser table and can change with the grammar or optimization level. For a grammar file, inspect a state with [`rustylr --analyze --state N`](rusty_lr_executable/README.md#check-a-grammar) using the same generation settings.

The `expected_token_str()` query also includes alternatives reachable through checkpoints without running Rust actions. After an error, read `branch_errors` on the [diagnostic](SYNTAX.md#reporting-failures) instead.

A single call can create and consume checkpoints without changing `checkpoint_count()`. These stops show only token boundaries. The example uses [`%optimize none;`](SYNTAX.md#optimization-levels) to keep the choice visible at the slash. Optimizations can move it to the semicolon.

### Suggesting a single-token edit

With the `repair` feature, a line editor can ask a live context about a missing delimiter or an extra token. Use `can_feed` to stop **before** the first blocked token. At the end of the line, check `can_accept` instead. Even when `can_feed` returns `true`, a Rust action can reject the token during `feed`. The query offers no edits for a grammatically viable lookahead. A returned parse error consumes the context.

Pass the entire remaining input to `cfg_repairs`, starting at that token. Pass an empty slice at EOF. The second slice supplies concrete tokens the editor can insert. For example, with the [call grammar](README.md#expressive-grammar-syntax), the semicolon in `add(x,y;` needs a closing parenthesis before it.

```rust
use rusty_lr::parser::nondeterministic::TokenEdit;

let mut context = parser::CallContext::new(());
context.feed_many("add(x,y")?;
let edits = context.cfg_repairs(&[';'], &[',', ')', ';']);
assert_eq!(edits, [TokenEdit::Insert(&')')]);

// After the user accepts the suggestion, continue from the same prefix.
let ((_, args), _) = context.parse(");")?;
assert_eq!(args, ["x", "y"]);
```

The query checks each edit through EOF using only grammar transitions. It leaves the input and recovery decisions to the caller. A Rust action can still reject a candidate. For long or ambiguous input, simulating the entire suffix for each candidate can be expensive.

The [line editor example](rusty_lr/examples/repair.rs) uses `char_indices()` to report UTF-8 byte offsets. With lexer tokens, use the lexer's spans and check that a proposed source edit tokenizes as intended.

```sh
cargo run -p rusty_lr --features derive,repair --example repair -- 'add(π,y;'
# Insert ')' at byte 8
cargo run -p rusty_lr --features derive,repair --example repair -- 'add(π,,y);'
# Delete ',' at bytes 7..8
```

### Suggesting the next word

The [travel search example](rusty_lr/examples/completion.rs) treats the end of the argument as the cursor. Whitespace commits a word. Try both commands from the repository root, keeping the trailing space in the first one.

```sh
cargo run -q -p rusty_lr --features derive --example completion -- 'paris to vienna '
# nonstop sleeper <end>
cargo run -q -p rusty_lr --features derive --example completion -- 'paris to vienna s'
# sleeper
```

A flight can end at the destination or continue with `nonstop`. A night train requires `sleeper`. At a word boundary, `expected_token()` reports terminal classes from the active branch and viable checkpoints. The example maps those classes to words and displays EOF as `<end>`. For a partial word, it uses `can_feed()` to check each matching candidate. Use `can_accept()` to check just EOF.

These queries simulate the context-free grammar without running Rust actions. For example, `paris to paris ` still offers all three suggestions. Feeding either keyword or calling `accept()` runs the route check, which rejects the trip because the cities match.

## Reusing a context

After a successful parse or a parse error, call `context.reset(data)` before starting another input. This installs fresh user data and reuses stack storage. Use `context.try_reset(data)?` to handle allocation failure. If it fails, retry with fresh user data or drop the context.

After a large input followed by several short ones, a default context can return unusually large buffers to its allocator. To retain the buffers, supply a nonzero stack capacity or an explicit allocator when constructing the context.

## Handling failures

`Failure::Syntax` carries the parser diagnostic, including any action rejections. `Failure::Allocation` stops the entire search, including pending alternatives. The filename parser can print a diagnostic and pass allocation failures to its caller.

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

Use [`Report` and the error accessors](SYNTAX.md#reporting-failures) to inspect rejections and expected tokens. To highlight a [source excerpt](SYNTAX.md#showing-the-source-of-an-error), supply byte ranges explicitly. The token index alone does not identify a byte offset.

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

Queries follow the same naming convention. For example, `context.can_accept()` returns a boolean and `context.try_can_accept()?` propagates allocation failures. Queries, debugging methods and `discard_branch()` panic on allocation failure unless you use their `try_` variants.

In the [call grammar](README.md#expressive-grammar-syntax), RustyLR infers `(String, Vec<String, $allocator>)` for `Call(_)`. Passing `System` to `try_new_in` makes the argument vector a `Vec<String, System>`. Here `?` converts a construction error into `Failure::Allocation`.

```rust
use std::alloc::System;

fn arguments(input: &str) -> Result<Vec<String, System>, parser::ParseError<System>> {
    let mut context = parser::CallContext::try_new_in((), System)?;
    let ((_, args), _) = context.parse(input)?;
    Ok(args)
}
```

The context allocator backs parser stacks, checkpoints, replay buffers, generated lists and automatic boxes. The `String` values built by the grammar's Rust actions still use `Global`. See [choosing an allocator](SYNTAX.md#allocator-type-optional) for custom types, the `allocator` binding in actions and fallible copies during backtracking.

## Measure semantic values

**Unreleased.** The CLI, build scripts and inline macros all generate semantic value layouts. The report uses `rusty_lr::parser::value_sizes::Report`. Rust computes the layouts at compile time. Parsing never reads the report or stores it in the context. Formatting scans the variants without allocating a temporary buffer.

Print the report from a test or from `main`. Choose the allocator type you pass to `new_in` if you use a [custom allocator](SYNTAX.md#allocator-type-optional).

```rust
println!("{}", parser::Parser::value_sizes()); // Global
println!("{}", parser::Parser::value_sizes_in::<&std::alloc::System>());
```

For generic code, use the `rusty_lr::parser::Parser` methods with the `value_sizes::Metadata` bound. This bound distinguishes parsers with layout data from older generated parsers and hand-written tables.

```rust
use rusty_lr::parser::value_sizes::{Metadata, Report};

fn sizes<P: Metadata>() -> Report {
    P::value_sizes()
}
```

The first line gives the target size and alignment of one ordinary semantic stack slot, including any discriminant and padding. The rows show the stored payload size and alignment in bytes, largest first. The `inline` and `box` columns compare the payload type with `Box<T, A>` for the selected allocator. Neither includes heap contents.

For example, these rows come from a parser with two rules returning the same large array on a 64-bit target.

```text
Semantic value slot: 264 bytes (alignment 8)
  stored  align  inline     box  symbols (type)
     256      1     256       8  Big, Other ([u8; 256])
      24      8      24       8  'c'+ (Vec<char, $allocator>)
       8      8       8       8  S (usize)
       4      4       4       8  %tokentype (char)
```

Each row groups the symbols sharing a variant after optimization. Changing only `Big` to `Big(box [u8; 256])` leaves `Other` inline. Changing both to [`box`](SYNTAX.md#memory-optimization-with-box) reduced this parser's slot to 24 bytes. Regenerate and compare the first line to see the actual change. State and location stacks, user data and heap allocations are separate. The report flags parsers that can also store payloads in separate typed columns.

You can enforce your own byte budget even when cross-compiling. For example, `const _: () = assert!(parser::Parser::value_sizes().slot.size() <= 64);` checks the default allocator at compile time. The report works with `no_std` and requires no input.

## `no_std` support

RustyLR enables `std` by default. To run a generated parser on a target with `alloc` but no standard library, disable the default features in your application's `Cargo.toml`.

```toml
[dependencies]
rusty_lr = { version = "5", default-features = false }
```

The final application must provide a global allocator for `alloc`. Parser stacks, automatic `Box` values and lists such as `Item+` use it by default. See [choosing an allocator](SYNTAX.md#allocator-type-optional) for per-context allocation. Call `context.reset(userdata)` to reuse stack storage between inputs. The thread-local stack cache requires `std`.

Regenerate any checked-in parsers with a [compatible generator](rusty_lr_executable/README.md#upgrading-an-existing-parser). In a `#![no_std]` crate, add `extern crate alloc;` at the crate root if your grammar or actions import types such as `alloc::vec::Vec`.

The CLI, procedural macros and build scripts run on the host. For `lr1!`, add `features = ["derive"]` to the dependency above. For `build.rs`, enable `build` only under `[build-dependencies]`. Both `build` and `tree` enable `std`, even with `default-features = false`. Check that other dependencies do not enable `std` for the target runtime.

The [`no_std` example](example/no_std) uses both generation methods and tests error recovery and multiple results.
