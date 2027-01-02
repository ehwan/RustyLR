# Using the RustyLR runtime

[Input](#choosing-an-input-method) · [Incremental parsing](#incremental-input) · [Reuse](#reusing-a-context) · [Profiling](#profile-a-generated-parser) · [Errors](#handling-failures) · [Allocators](#allocators-and-allocation-failures) · [Value sizes](#measure-semantic-values) · [`no_std`](#no_std-support)

Each [`%start`](SYNTAX.md#start-symbol-must-defined) generates a context. The examples below use `NameContext` from the [filename tutorial](README.md#your-first-parser) and `CallContext` from the [call grammar](README.md#expressive-grammar-syntax). Use the [matching CLI and runtime](rusty_lr_executable/README.md#upgrading-an-existing-parser) when switching versions.

## Choosing an input method

| Input | First result | All results |
| --- | --- | --- |
| Complete input | `parse(input)` | `parse_all(input)` |
| Tokens paired with locations | `parse_with_locations(pairs)` | `parse_all_with_locations(pairs)` |
| After feeding the last chunk | `accept()` | `accept_all()` |

The first two rows consume the remaining input and finish at EOF. Use a string for Unicode scalar values with `%tokentype char;` or UTF-8 bytes with `%tokentype u8;`. A byte parser also accepts `&[u8]`. For custom tokens, pass an iterator of token values.

Each success returns the value of the chosen start symbol. The [all-results methods](README.md#one-result-or-many) find the first success before returning an iterator. Check both the method result and each item. Backtracking can run out of storage after earlier successes.

### Result order

For a fixed generated parser with deterministic actions and independent branches, splitting the same tokens into chunks preserves the successful results in order, including duplicates. Use the same start symbol, token locations and EOF location. The first result of `parse_all()` matches `parse()`. Feeding a prefix before parsing the remainder or finishing with `accept_all()` gives the same sequence. This assumes sufficient storage, deterministic semantic results independent of allocator history or incidental bookkeeping, and no caller intervention such as discarding a branch. Neither acceptance nor a surviving result may depend on writes by a different branch that the parser can skip. Sharing immutable data is fine. Cloning tokens or semantic values containing `Rc<Cell<_>>` can share the same mutable cell across branches. For example, a failed alternative might set a flag that the successful alternative reads. Batch lookahead can skip that write.

RustyLR honors [explicit priorities](SYNTAX.md#rule-priority) and [greedy or lazy choices](SYNTAX.md#greedy-and-lazy-quantifiers). Changing the optimization level may reorder equally ranked alternatives. It preserves the successful values with their multiplicities when the actions and merges are independent of tie order. See [how ties are explored](SYNTAX.md#how-ties-are-explored). If a particular result matters, express the preference in the grammar or select from all the results. [Merge order](SYNTAX.md#merge) also matters when the operation depends on order.

A batch may skip failed paths visible to an incremental parser. Read-ahead, action counts, checkpoint counts and failure histories may differ. See the [diagnostic contract](SYNTAX.md#reporting-failures) for the guarantees on reported branches.

### Recording syntax witnesses

With the optional `witness` feature, `parse_with_witness()` returns a Rust value and a record of the choices that led to it. Recording works with `no_std` and the context's allocator. You can verify the witness later on another machine.

For the [filename tutorial](README.md#your-first-parser), use the [CLI and verifier](verification/README.md#verify-a-grammar) from the same revision as the runtime. Until the next release, replace the `rusty_lr` entry under `[dependencies]` in `Cargo.toml` with this line.

```toml
rusty_lr = { git = "https://github.com/ehwan/RustyLR", features = ["witness"] }
```

Save the parser certificate during generation.

```sh
rustylr --emit-certificate parser.json src/grammar.rustylr src/parser.rs
```

Use this `src/main.rs` to record how the parser splits `a.b.c`.

```rust
mod parser;

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let result = parser::NameContext::new().parse_with_witness("a.b.c")?;
    assert_eq!(result.value, ("a.b".into(), "c".into()));
    std::fs::write("witness.json", result.witness.to_string())?;
    Ok(())
}
```

Run the parser and supply the [original input](verification/Paths.md#verify-one-path) independently. Here `0` selects the first start symbol, `Name`, and the tokens are the Unicode code points of `a.b.c`.

```sh
cargo run
echo '{"start":0,"kind":"char","tokens":[97,46,98,46,99]}' > input.json
rustylr verify path parser.json input.json witness.json
```

`Certified syntax path` confirms three things.

- The certificate is valid and the start symbol matches the witness.
- Each recorded choice was available at that step.
- The path consumes the entire input and uses every choice before accepting at EOF.

Both splits of `a.b.c` pass `rustylr verify path`. Use [`rustylr verify first`](verification/Paths.md#order-ambiguity-and-exhaustion) with the same files to require the first syntactic success. Only the split after `a.b` passes. Neither command runs Rust actions or verifies `result.value`.

Use `parse_all_with_witness(input)` for a lazy iterator. For chunks or explicit token locations call `begin_witness()` before feeding anything and finish with `accept_with_witness()` or `accept_all_with_witness()`. The `accept_location_with_witness` and `accept_all_location_with_witness` variants take an EOF location. Reset clears recording. Each answer owns its choices, including after the context is reset or the iterator dropped.

Recording follows the existing [result contract](#result-order). It can change which fast paths run. No callback runs again to reconstruct evidence. A witness is an unchecked record of choices. The JSON carries no input or build identity. Even an empty list of choices can be valid for several words. A checked path identifies a syntax success, even when an action rejected earlier alternatives.

The single-path API refuses `%merge`. For a grammar with `error` productions, explicitly call `begin_strict_witness()` before the first token. This disables panic recovery until reset. An input that requires a repair fails without producing a witness.

## Profile a generated parser

Enable the optional `profile` feature on `rusty_lr` in a diagnostic build. It enables `std`. With the feature disabled the runtime has no profiling calls or counters.

```rust
let (result, work) = rusty_lr::profile::measure(|| {
    parser::NameContext::new().parse("archive.tar.gz")
});
eprintln!("{work}");
let (stem, extension) = result?;
```

Wrap one input per measurement. To profile all results, consume the iterator **inside** the closure. In the following example, `collect` stops at the first allocation failure. Taking just a prefix skips work on later paths.

```rust
let (results, work) = rusty_lr::profile::measure(|| {
    parser::NameContext::new()
        .parse_all("archive.tar.gz")
        .map(|paths| paths.collect::<Result<Vec<_>, _>>())
});
eprintln!("{work}");
let names = results??;
```

`work.hotspots()` ranks checkpoint locations by attempts to process buffered real tokens, including failed attempts. An EOF alternative can resume without replaying a token. Local trials can reject without saving a checkpoint. A merge can move a checkpoint to another state or position. The profile also shows missing syntax actions and rejected Rust reductions separately. A compiled batch can report a rejection without the rule ID. These counters describe diagnostic work and can include successful branches. They do not measure time.

The recorder covers the calling thread, including parsers invoked from actions. A nested `measure` temporarily suspends the outer recorder. Keep profiles separate when comparing inputs. The recorder uses the global allocator even for contexts with a custom allocator. Use the same parser build, input method and stopping point for each comparison.

Match the input position, lookahead and competing production with the [syntax profile](playground/README.md#profile-backtracking). State numbers depend on the generated table. Retest your intended first value, ordered results including duplicates, error handling and action effects before adopting a grammar edit.

## Incremental input

Use `feed(token)` for one token or `feed_many(chunk)` for a batch. Only signal EOF after the last chunk. The first chunk below ends at a dot. It could separate the stem from the extension or be part of the stem.

```rust
let mut context = parser::NameContext::new();
context.feed_many("archive.")?;
context.feed_many("tar.gz")?;
let (stem, extension) = context.accept()?;
assert_eq!((stem.as_str(), extension.as_str()), ("archive.tar", "gz"));
```

If you already have the rest of the input, `context.parse("tar.gz")?` can replace the second `feed_many` and `accept` calls. The prefix stays in the context.

For [source locations](SYNTAX.md#location-tracking), feed `(token, location)` pairs with `feed_many_with_locations()`. The parser infers the EOF location unless you supply it with `accept_location()` or `accept_all_location()`.

### Stepping through a live parser

To step through your own `.rustylr` file without executing Rust actions, use [`rustylr playground`](rusty_lr_executable/README.md#debug-a-grammar-interactively).

The [debugger example](rusty_lr/examples/debugger.rs) runs a generated parser with a fixed grammar and Rust actions. It reads a date in either day/month or month/day order and returns the date paired with its interpretation. Run it from the repository root.

```sh
cargo run -q -p rusty_lr --features derive --example debugger -- '04/23;'
```

At each prompt, the token shown is the next one to process. Enter `step` or press Enter to feed one character, or to call `accept()` at EOF. Enter `run` to advance until the checkpoint count changes, the grammar blocks the next token or the input ends. Enter `quit` to stop.

1. Enter `run`. After the slash, the active branch reads `04` as the day. One checkpoint holds the other choice.
2. Enter `run` again. Processing `;` rules out month 23. At EOF the checkpoint count is zero.
3. Press Enter to accept `(4, 23)` with the label `month first`.

Both readings of `04/05;` are valid. At EOF one checkpoint remains. This grammar tries the day first, so the first result is `(5, 4)` with the label `day first`. Calling `accept()` discards the other choice.

Try `04/31;` and enter `run`, then press Enter twice to stop before `;`. The grammar allows the semicolon. Press Enter again to see both action errors. The day-first interpretation has month 31 and the month-first interpretation has April 31. Each rejection carries its own label. A syntax error before date validation has no label.

To inspect your own parser, read `state_stack()` and `checkpoint_count()` between calls to `feed()`. The state numbers refer to the final parser table and can change with the grammar or optimization level. For a grammar file, inspect a state with [`rustylr --analyze --state N`](rusty_lr_executable/README.md#check-a-grammar) using the same generation settings.

The `expected_token_str()` query includes alternatives reachable through checkpoints without running Rust actions. After an error, use [the diagnostic](SYNTAX.md#reporting-failures). Its `expected_tokens()` reflects the reported syntax failures and `branch_errors` gives individual reasons.

A single call can create and consume checkpoints without changing `checkpoint_count()`. These stops show only token boundaries. The example uses [`%optimize none;`](SYNTAX.md#optimization-levels) to keep the choice visible at the slash. Optimizations can move it to the semicolon.

### Suggesting the next word

The [travel search example](rusty_lr/examples/completion.rs) treats the end of the argument as the cursor. Whitespace commits a word. Try both commands from the repository root, keeping the trailing space in the first one.

```sh
cargo run -q -p rusty_lr --features derive --example completion -- 'paris to vienna '
# nonstop sleeper <end>
cargo run -q -p rusty_lr --features derive --example completion -- 'paris to vienna s'
# sleeper
```

A flight can end at the destination or continue with `nonstop`. A night train requires `sleeper`. At a word boundary, `expected_token()` reports terminal classes from the active branch and viable checkpoints. The example maps those classes to words and displays EOF as `<end>`. For a partial word, it uses `can_feed()` to check each matching candidate. Use `can_accept()` to check just EOF.

These queries test a single shift. Even when the grammar can shift a word, there may be no way to complete the sentence. Omit the synthetic `error` class from suggestions for grammars with recovery. See [Checkpoint queries](verification/README.md#checkpoint-queries) for the generation-time guarantees.

The queries also skip Rust actions. For example, `paris to paris ` still offers all three suggestions. Feeding either keyword or calling `accept()` runs the route check, which rejects the trip because the cities match.

## Reusing a context

After success or failure, call `context.reset()` before starting another input. This reuses stack storage. Use `context.try_reset()?` to handle allocation failure. On failure, retry or drop the context.

After a large input followed by several short ones, a default context can return unusually large buffers to its allocator. To retain the buffers, supply a nonzero stack capacity or an explicit allocator when constructing the context.

## Handling failures

`Failure::Syntax` carries the parser diagnostic, including any action rejections. `Failure::Allocation` stops the entire search, including pending alternatives. The filename parser can print a diagnostic and pass allocation failures to its caller.

```rust
use rusty_lr::parser::{AllocationError, Failure};

fn print_name(input: &str) -> Result<(), AllocationError> {
    let mut context = parser::NameContext::try_new()?;
    match context.parse(input) {
        Ok((stem, extension)) => println!("{stem} -> {extension}"),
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
| `Global` | `new()` or `default()` | `try_new()` |
| Explicit allocator | `new_in(alloc)` | `try_new_in(alloc)` |
| Stack capacity and `Global` | `with_stack_capacity(n)` | `try_with_stack_capacity(n)` |
| Stack capacity and an explicit allocator | `with_stack_capacity_in(n, alloc)` | `try_with_stack_capacity_in(n, alloc)` |

Constructors that return a context directly and `reset` use Rust's standard allocation error handler, which normally aborts the process with `std`. Capacity overflow causes a panic. The `try_` variants report both failures, even with `Global`.

Queries follow the same naming convention. For example, `context.can_accept()` returns a boolean and `context.try_can_accept()?` propagates allocation failures. Queries, debugging methods and `discard_branch()` panic on allocation failure unless you use their `try_` variants.

In the [call grammar](README.md#expressive-grammar-syntax), RustyLR infers `(String, Vec<String, $allocator>)` for `Call(_)`. Passing `System` to `try_new_in` makes the argument vector a `Vec<String, System>`. Here `?` converts a construction error into `Failure::Allocation`.

```rust
use std::alloc::System;

fn arguments(input: &str) -> Result<Vec<String, System>, parser::ParseError<System>> {
    let mut context = parser::CallContext::try_new_in(System)?;
    let (_, args) = context.parse(input)?;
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
       8      8       8       8  S (usize)
       8      8       8       8  'c'+ (Count)
       4      4       4       8  %tokentype (char)
```

Each row groups the symbols sharing a variant after optimization. Here the action only queries the length of `'c'+`, so the [repetition](SYNTAX.md#memory-use-for-repetitions) uses a `Count`. The result of `S` has the same size but occupies a separate variant. When a query consumes the vector, the report shows the selected vector type and its layout.

Changing only `Big` to `Big(box [u8; 256])` leaves `Other` inline. Changing both to [`box`](SYNTAX.md#memory-optimization-with-box) reduced this parser's slot to 16 bytes. Regenerate and compare the first line to see the actual change. State and location stacks and heap allocations are separate. The report flags parsers that can also store payloads in separate typed columns.

You can enforce your own byte budget even when cross-compiling. For example, `const _: () = assert!(parser::Parser::value_sizes().slot.size() <= 64);` checks the default allocator at compile time. The report works with `no_std` and requires no input.

## `no_std` support

RustyLR enables `std` by default. To run a generated parser on a target with `alloc` but no standard library, disable the default features in your application's `Cargo.toml`.

```toml
[dependencies]
rusty_lr = { version = "5", default-features = false }
```

The final application must provide a global allocator for `alloc`. Parser stacks, automatic `Box` values and lists such as `Item+` use it by default. See [choosing an allocator](SYNTAX.md#allocator-type-optional) for per-context allocation. Call `context.reset()` to reuse stack storage between inputs. The thread-local stack cache requires `std`.

Regenerate any checked-in parsers with a [compatible generator](rusty_lr_executable/README.md#upgrading-an-existing-parser). In a `#![no_std]` crate, add `extern crate alloc;` at the crate root if your grammar or actions import types such as `alloc::vec::Vec`.

The CLI, procedural macros and build scripts run on the host. For `lr1!`, add `features = ["derive"]` to the dependency above. For `build.rs`, enable `build` only under `[build-dependencies]`. Both `build` and `tree` enable `std`, even with `default-features = false`. Check that other dependencies do not enable `std` for the target runtime.

The [`no_std` example](example/no_std) uses both generation methods and tests error recovery and multiple results.
