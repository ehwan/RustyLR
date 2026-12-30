# rustylr

`rustylr` generates Rust parsers, checks grammars and runs the RustyLR language server. Install it with `cargo install rustylr`. The generated module uses the `rusty_lr` crate. See [version compatibility](#upgrading-an-existing-parser) when upgrading.

## Generate a parser

From the [first parser project](../README.md#your-first-parser), run the generator whenever you change the grammar.

```sh
rustylr src/grammar.rustylr src/parser.rs
```

The first argument is a [grammar file](../SYNTAX.md#grammar-files). The second is the output path and defaults to `out.tab.rs`. RustyLR copies the Rust items above `%%` into the generated module.

For regular files, `rustylr` writes the parser to a temporary file in the destination directory and atomically replaces the output once the write succeeds. If writing or replacement fails, the previous parser stays intact. The directory must allow file creation and replacement. A read-only file or a file locked against replacement causes an error. A power loss can still undo the rename.

`rustylr` follows symbolic links and keeps the links in place, even when it needs to create the target. Other hard links keep the previous contents. On Unix, new files respect the process umask and replacements preserve the existing read, write and execute bits. Special mode bits, ownership, ACLs and extended attributes may change. The CLI writes directly to Unix pipes and devices and to `NUL` on Windows.

## Measure semantic values

**Unreleased.** Generate a report that your application can print on the target. Use `Builder::value_sizes(true)` in a build script or pass `--value-sizes` to the CLI.

```sh
rustylr --value-sizes src/grammar.rustylr src/parser.rs
```

Print the report from a test or from `main`. Choose the allocator type you pass to `new_in` if you use a [custom allocator](../SYNTAX.md#allocator-type-optional).

```rust
println!("{}", parser::Parser::value_sizes()); // Global
println!("{}", parser::Parser::value_sizes_in::<&std::alloc::System>());
```

Rust measures the generated enum and payloads when compiling your application. The first line gives the size and alignment of one ordinary semantic stack slot, including any discriminant and padding. The rows show the stored payload size and alignment in bytes, largest first. The `inline` and `box` columns compare the payload type with `Box<T, A>` for the selected allocator. Neither includes heap contents.

For example, these rows come from a parser with two rules returning the same large array on a 64-bit target.

```text
Semantic value slot: 264 bytes (alignment 8)
  stored  align  inline     box  symbols (type)
     256      1     256       8  Big, Other ([u8; 256])
      24      8      24       8  'c'+ (Vec<char, $allocator>)
       8      8       8       8  S (usize)
       4      4       4       8  %tokentype (char)
```

Each row groups the symbols sharing a variant after optimization. Changing only `Big` to `Big(box [u8; 256])` leaves `Other` inline. Changing both to [`box`](../SYNTAX.md#memory-optimization-with-box) reduced this parser's slot to 24 bytes. Regenerate and compare the first line to see the actual change. State and location stacks, user data and heap allocations are separate. The report flags parsers that can also store payloads in separate typed columns.

You can enforce your own byte budget even when cross-compiling. For example, `const _: () = assert!(parser::Parser::value_sizes().slot.size() <= 64);` checks the default allocator at compile time. The report works with `no_std` and requires no input.

Use the same flag with [`--check`](#check-a-generated-parser-in-ci). Analysis and conflict baseline commands skip code generation and reject `--value-sizes`.

## Check a generated parser in CI

With `rustylr` 2.2 or later, run the same generation command with `--check` before any step that regenerates the parser. For a project that uses sparse tables, run

```sh
rustylr --check --layout sparse src/grammar.rustylr src/parser.rs
```

Use the same CLI build and options locally and in CI. RustyLR generates the complete module in memory and compares bytes, including comments, formatting and line endings. The output defaults to `out.tab.rs`. It must be a readable regular file or a link to one. The check never creates, replaces or writes the output. If the file is missing or stale, rerun the command without `--check` and commit the result.

A match exits with code `0`. A difference, a missing or unreadable file, or a generation error exits with code `1`. Omitting the grammar or combining `--check` with `--analyze` exits with code `2`. You can still inspect a state or suppress conflict reports with `-c`. Compile and test the parser against your runtime separately.

## Locate a Rust error in the grammar

**Unreleased.** When the compiler reports an error in a CLI-generated parser, pass the line and column of the first character of the Rust token to `--locate`. For example, if `cargo check --message-format=short` reports an unknown name at `src/parser.rs:346:17`, run

```sh
rustylr --locate 346:17 src/grammar.rustylr src/parser.rs
```

The last line of stdout gives the token's origin, for example `src/grammar.rustylr:6:29`. Lines and columns start at one. Columns count Unicode scalar values, including one per tab. Use the same generation options, including `--no-format` if applicable. Like [`--check`](#check-a-generated-parser-in-ci), this command compares the entire module with the current grammar's output without writing files. If you regenerated the parser since the error, run the compiler again. An old position can refer to a different token in the new module.

The lookup traces individual identifiers and literals, including those in [reduce actions](../SYNTAX.md#reduce-actions) and types. It checks the original grammar span and verifies that changing just that token in memory changes only the requested occurrence in the rendered Rust. A type copied through `$tokentype` can point to its declaration. If the substitution used for verification also changes the formatting, the lookup fails.

The lookup skips generated names for `$1` or `@1`, lifetimes, macro invocations and arguments, attributes and Rust above `%%`. Keep the compiler diagnostic for context, especially for macro expansions or errors on generated code such as `__res`.

Success exits with code `0`. A stale or missing module, a generation failure or a position with no verified origin gives `1`. Invalid coordinates, a missing grammar or combining `--locate` with analysis or conflict baseline commands gives `2`.

## Check for new conflicts in CI

With `rustylr` 2.2 or later, you can check for new conflicts. If your grammar has intentional conflicts, save them once and commit the JSON file alongside the grammar. In CI, run only the second command.

```sh
rustylr --save-conflicts conflicts.json src/grammar.rustylr
rustylr --check-conflicts conflicts.json src/grammar.rustylr
```

Both commands imply `--analyze` and skip parser generation. Use the same CLI version and optimization level for both. The check prints each new and resolved conflict and counts the conflicts that remain. For example, replacing one of two conflicts can give `Conflicts: 1 new, 1 resolved, 1 existing`. This fails even though the total stayed the same.

| Exit code | Meaning |
| --- | --- |
| `0` | Saved successfully, or no new conflicts or newly confirmed ambiguities being tracked. Resolved conflicts pass. |
| `1` | A new conflict, a newly confirmed ambiguity with tracking enabled, a grammar or state error, a failed write, or a missing, unreadable, invalid or unsupported baseline. |
| `2` | Invalid arguments, including a missing grammar, both baseline options together, or a baseline option with `--check` or a parser output path. |

The baseline records each distinct **conflict kind, lookahead and pair of productions** after optimization and [diagnostic suppression](../SYNTAX.md#diagnostic-suppression). Three competing reductions give three pairs. Repeated occurrences of the same pair on the same lookahead count once, even across states. Reduction order, file locations, state numbers, example traces and ambiguity evidence do not affect identity. By default a change in ambiguity alone passes the comparison. [`%deny ambiguity;`](../SYNTAX.md#diagnostic-suppression) rejects even a previously known ambiguity.

`-c` hides ordinary reports and leaves the comparison active. A denied conflict stops analysis before saving or comparing. A conflict resolved by precedence or hidden by `%allow` drops out of the baseline. The check never updates the file. After reviewing a change, rerun `--save-conflicts` and commit the diff, including removals so that CI catches a recurrence.

### Track newly confirmed ambiguities

**Unreleased.** Add `--track-ambiguity` to **both** commands to catch a new confirmation for an existing pair. For example, save the following grammar as `g.rustylr`.

```rustylr
%%
%tokentype char;
%start S;
S: A 'b' 'x' | B 'b' 'y';
A: 'p' 'q';
B: 'p' 'q';
```

```sh
rustylr --track-ambiguity --save-conflicts conflicts.json g.rustylr
# Change the final 'y' to 'x' in S, then run the check.
rustylr -c --track-ambiguity --check-conflicts conflicts.json g.rustylr
```

Originally, two tokens of lookahead suffice to distinguish the reductions on `'b'`. After the edit, both branches accept `pqbx`. The check exits with code `1` and prints

```text
Newly confirmed ambiguity: reduce/reduce on 'b': A -> 'p' 'q' and B -> 'p' 'q'
Newly confirmed ambiguities in existing conflicts: 1
Conflicts: 0 new, 0 resolved, 1 existing
```

The default save writes version 1. Tracking writes version 2 with the same conflict list and a separate `confirmed_ambiguities` list. To upgrade, save the **original** grammar again with tracking enabled. A tracked check rejects version 1 because it has no evidence. Without the flag, either version checks only for new conflicts.

RustyLR records each pair and lookahead confirmed by replay, even when [the report shows only a sample](../example/diagnostics/README.md#conflict-severity-and-suppression). If several productions share a shift, RustyLR continues the bounded search with a separate replay budget. Each replay must identify the production that consumed the token. In a shift/reduce group, two reductions can also be ambiguous with each other. That evidence names the two reductions and leaves the shift/reduce count unchanged. The `%allow shift_reduce_conflict` directive governs all examples in that group.

The search is bounded. Missing evidence can mean the search was inconclusive or skipped a pair. Reordering rules can change which pairs fit within the search limits. A later confirmation can therefore fail CI even for an ambiguity that was already possible. Losing a confirmation passes the check. A different example for the same confirmed pair and lookahead also passes.

## Upgrading an existing parser

Generated code records the internal generator version. When you create a context, `rusty_lr` checks its major and minor components and ignores patch differences. On a mismatch, context creation panics with the compatible runtime and CLI versions. Update the runtime or regenerate the parser with the indicated CLI.

The `v5.2.0` release pairs `rustylr` 2.2.0 with `rusty_lr` 5.2.0. A development checkout can report those same versions after further changes. When testing unreleased changes, build the CLI and runtime from the same revision.

**Upgrading to `rusty_lr` 5.2.** Regenerate parsers with `rustylr` 2.2. A parser generated with 2.1 can fail to compile when using its `ParseError` alias or panic at context construction. See the [compatibility tests](../scripts/compatibility/README.md).

Context constructors, `reset`, queries, `debug_check`, `to_tree_list` and `discard_branch` now return their results directly. Remove `?` or `.unwrap()` from these calls. To keep propagating [allocation failures](../RUNTIME.md#allocators-and-allocation-failures) as in 5.1, prefix the method name with `try_` and keep `?`. For example, use `try_new(data)?`, `try_reset(data)?` and `try_can_accept()?`. The same change applies to `Node::with_capacity_in` and `Node::reserve`.

**Upgrading to `rusty_lr` 5.1.** Use Rust 1.101 or later and regenerate your parser with `rustylr` 2.1. Use `?` on each item in [`parse_all()`](../README.md#one-result-or-many). Match `rusty_lr::parser::Failure::Syntax` before accessing branch diagnostics. Handle `Failure::Allocation` even with `Global`.

When a grammar returns a generated repetition list, change its type from `Vec<T>` to [`Vec<T, $allocator>`](../SYNTAX.md#allocator-type-optional). A context constructed with `new` still returns `Vec<T>` to its caller.

The `rusty_lr` crate now provides only the runtime by default. Projects with generated parsers can remove `default-features = false`. If you use `lr1!` or `lr1_with_diagnostics!`, enable the `derive` feature explicitly with `cargo add rusty_lr --features derive`.

If you're upgrading from a release with separate parser modes, remove `%glr;`, `--glr` and `Builder::glr` and regenerate checked-in parsers. Replace `<Start>BfsContext` with `<Start>Context` and use [`parse_all()`](../README.md#one-result-or-many) to enumerate successful paths.

## Check a grammar

Use `--analyze` to report diagnostics without writing parser code. Use `--analysis-state N` to inspect a state from a conflict report or `--state N` to inspect the final parser table. Both listings show productions, transitions and lookahead tokens.

```sh
rustylr --analyze src/grammar.rustylr
rustylr --analyze src/grammar.rustylr --state 0
```

Choose one state option per invocation. The state options follow the selected generation, check or analysis mode. All state numbers in a listing refer to the selected table. Keep the same grammar and `--optimize` setting when following a diagnostic. See [how to inspect a conflict state](../example/diagnostics/README.md#inspecting-a-conflict-state) for a worked example.

An unresolved conflict normally produces a [diagnostic](../example/diagnostics/README.md#reading-conflict-diagnostics). To make the command fail on conflicts in CI, add [`%deny conflicts;` or `%deny ambiguity;`](../SYNTAX.md#diagnostic-suppression) to the grammar. Both checks also run during generation.

<details>
<summary>Example state listing</summary>

In [three.rustylr](../example/diagnostics/three.rustylr), the parser has read `pq` in state 3. The dot marks the end of three productions. On `b`, the parser can reduce `pq` to `A`, `B` or `C`.

![State 3 showing three possible reductions on b](../images/state_option.svg)

</details>

## Explain optimization decisions

**Unreleased.** Add `--explain-optimization` to see how RustyLR stores parser tables and repeated values. Compare settings without writing a module by running

```sh
rustylr --analyze --explain-optimization src/grammar.rustylr
rustylr --analyze --explain-optimization --optimize size src/grammar.rustylr
```

For example, this grammar uses the length of a list of characters.

```rustylr
%%
%tokentype char;
%start S;
S(usize): xs='a'+ { xs.len() };
```

With default settings, the report includes

```text
Estimated lookup bytes    DirectDense 168, DenseFlat 134, SparseFlat 144 (before row sharing)
Selected layout           DirectDense (168 <= 8192 bytes)
Generated actions         shared packed direct tables (lossless, no conflicts or recovery)
Packed lookup bytes       168 (actions and gotos)
Final automaton           6 states, 0 shift chains, 2 folded shifts
Repetitions
  'a'+ (production 1)    left recursion, count only
    Folded terminal shifts    2
```

**Selected layout** explains the lookup cost comparison. `DirectDense` indexes a full rectangle, `DenseFlat` stores each row from its first occupied symbol to its last, and `SparseFlat` stores only occupied entries and their keys. The estimates count each state separately. The generator favors direct indexing for small tables, even when another layout would use fewer bytes. `--dense-limit` sets a threshold for automatic selection. A dense layout can still win above it when the sparse alternative saves too little space. Automatic layout in `size` mode always selects `SparseFlat` and ignores the limit.

**Generated actions** describes what the parser actually uses. For grammars with unresolved conflicts or error recovery, `DenseFlat` reuses identical terminal action rows and identical goto rows independently. States keep their original numbers. With automatic layout selection, a single lossless set of packed tables can replace the selected arrays. If a packed entry cannot express a conflict, for example, the parser may need both sets. The packed byte count covers the action and goto arrays. All figures exclude shared metadata, optional indexes and other generated code. The final binary size also depends on the Rust compiler and target.

**Repetitions** lists each shared recursive production group once, identified by its first production number in the generated module. Here the parser keeps a count and folds two reductions into terminal shifts. For nonterminal items the report counts reductions eligible for folding. A checkpoint can still require separate reductions at runtime. See [memory use for repetitions](../SYNTAX.md#memory-use-for-repetitions) for the conditions on regrouping and replacing a vector.

The report goes to stdout and also works during generation or `--check`. It leaves the generated module and check result unchanged. Combining it with `--no-optimization` or omitting the grammar gives exit code `2`.

## Exit status

`rustylr` exits with code `0` on success and `1` if it cannot read the grammar, build the parser or write the output file. Invalid command-line values such as `--state abc` give exit code `2`.

If the selected table has no state `N`, either state option reports the error on stderr and exits with code `1` in analysis, generation and check modes. It leaves existing files unchanged and creates no output file. Generation may print parser statistics to stdout before the error. Grammar errors, including denied conflicts, stop the command before state inspection. Passing both state options gives exit code `2`.

## Options

| Option | Effect |
| --- | --- |
| `--check` | [Compare the generated module](#check-a-generated-parser-in-ci) with the existing file without writing it. |
| `--locate LINE:COLUMN` | [Find the grammar location](#locate-a-rust-error-in-the-grammar) of a generated Rust token without writing files. |
| `--save-conflicts FILE` | Save a [conflict baseline](#check-for-new-conflicts-in-ci) without generating code. |
| `--check-conflicts FILE` | Check for new conflicts without updating the baseline or generating code. |
| `--track-ambiguity` | With either baseline option, [track newly confirmed ambiguities](#track-newly-confirmed-ambiguities) in existing conflicts. |
| `--analyze` | Check the grammar and skip code generation. |
| `--analysis-state N` | Print state `N` before table compression, as numbered in lookahead reports. |
| `--state N` | Print state `N` in the final table after compression. |
| `-b`, `--no-backtrace` | Omit production backtraces from conflict reports. |
| `-c`, `--no-conflict` | Hide conflict reports and [recursive merge cost notes](../SYNTAX.md#recursive-merge-costs). Deny policies still apply. |
| `-r`, `--no-conflict-resolve` | Hide reports about resolved conflicts. |
| `--explain-optimization` | [Show table estimates, layout decisions and repetition optimizations](#explain-optimization-decisions). |
| `--optimize LEVEL` | Override the [grammar setting](../SYNTAX.md#optimization-levels) with `none`, `balanced`, `speed` or `size`. |
| `-o`, `--no-optimization` | Hide optimization reports. Use [`%optimize none;`](../SYNTAX.md#optimization-levels) to disable optimizations. |
| `--layout MODE` | Choose `auto` (default), `dense` for array lookup or `sparse` for binary search. |
| `--dense-limit BYTES` | Set the size threshold for automatic layout selection. Defaults to 32768 bytes. |
| `--value-sizes` | Generate a [semantic value size report](#measure-semantic-values) for the target. |
| `--no-format` | Skip formatting the generated Rust. |

Run `rustylr --help` for command syntax or `rustylr --version` to check the installed version.

## Language server

Configure your editor to launch `rustylr lsp` over standard input and output. Clients that append `--stdio` can use `rustylr lsp --stdio`. The server supports diagnostics, quick fixes, completion, formatting and navigation.

Formatting preserves the spelling of literals, including spaces and line endings inside strings. The server leaves a reduce action unchanged when it contains a multiline literal or block comment. It skips directives and rules when formatting would discard a comment or overwrite a neighboring declaration.

The server uses full document synchronization. Navigation and completion use the latest text while a background worker checks grammars one at a time. Opening a file queues a check immediately. After an edit, the server waits for 120 ms of inactivity in that file, with a one-second limit on postponing the check. Saving brings a pending check forward without repeating a running or completed check.

If you edit, close or reopen a file during a check, the worker can skip the remaining compiler stages and move on to the next ready file. A stage already in progress, such as building the LR table, runs to completion.

Go to Definition, Find References, Rename Symbol, [Document Symbols](#document-symbols), [Call Hierarchy](#call-hierarchy) and semantic highlighting share symbol names and byte ranges for the current document revision. A request can build this index before the background check runs. Each edit or reopen starts with a fresh index, even if the client reuses a version number.

Hover, inlay hints and completion share grammar and type information for the same revision. The first of these requests can also populate the symbol index. The server computes results for the requested cursor position or range, including when only part of a grammar can be parsed.

Editing clears outdated diagnostics and their quick fixes. Closing a document clears its diagnostics and releases the server's copy of the text. Results from an older edit or a previous open of the same file are discarded. Clients should preserve diagnostic `data` when requesting quick fixes. Clients that support versioned workspace edits can also check the document version before applying a fix.

Editor positions use zero-based lines and UTF-16 code units. For example, in `한😀x` the `x` starts at column 3. Positions count LF, CRLF and CR as line breaks. Rust line comments still extend to the next LF or the end of the file. A column beyond the end of a line refers to that line's end. Inlay hints are returned for insertion positions inside the requested range, excluding its end.

Both commands reserve stdout for protocol messages and write logs and errors to stderr. For a clean exit (code `0`), send a `shutdown` request, wait for the response and send an `exit` notification. The server reports an error and exits with code `1` if stdin closes before initialization finishes, the client disconnects before shutdown completes, or the client sends `exit` without first requesting `shutdown`.

For VS Code, install [RustyLR LSP](https://marketplace.visualstudio.com/items?itemName=ehwan.rustylr-lsp). It starts the server for `*.rustylr` and `rustylr.rs` files. See [extension settings](../editors/vscode-rustylr/README.md#extension-settings) for custom executable paths and file patterns.

### Document Symbols

**Unreleased.** Use your editor's outline to jump to a `%start`, `%token`, rule or `%merge` declaration in the open file. For example, expand `Expr: Expr '+' Term | Term;` to jump directly to `1. Expr '+' Term` or `2. Term`. Rules with one alternative appear once. The outline uses `ε` for an empty alternative.

The server returns declarations in source order, including repeated names. During edits it shows the declarations the parser recovers. If the file cannot be tokenized or parsed, the outline is empty until parsing succeeds again.

Clients that advertise `textDocument.documentSymbol.hierarchicalDocumentSymbolSupport` receive nested symbols from `textDocument/documentSymbol`. Other clients receive a flat list with the rule name in each alternative's `containerName`.

### Make an inferred result type explicit

Place the cursor on the `_` in a declaration or select a range containing one result placeholder. Choose **Refactor** → **Make the result type of `Call` explicit**. In the [call example](../README.md#expressive-grammar-syntax), this changes `Call(_)` to `Call((String, Vec<String, $allocator>,))`. The inner parentheses and trailing comma preserve the inferred tuple spelling. Only the underscore changes, so comments and the [`box` modifier](../SYNTAX.md#memory-optimization-with-box) stay in place.

The action requires a client supporting versioned workspace edits (`documentChanges`). The server checks the edited grammar once per requested placeholder and document revision. It skips recovered syntax, unresolved or unsupported types such as macros, and declarations used as [`$name` substitutions](../SYNTAX.md#variable-substitution) in other Rust fragments. It also skips changes that would affect another result type or require adding an action. For example, `Pair(_): 'a' 'b';` relies on [implicit tuple construction](../SYNTAX.md#result-types). Rust still checks imports and action bodies when you build the parser.

### Call Hierarchy

**Unreleased.** Select a nonterminal in a rule name or pattern and open **Call Hierarchy**. Incoming calls show the rules that use it. Outgoing calls show the nonterminals its alternatives use. Each entry lists every matching position in the calling rule, including uses inside groups, repetitions and the item and separator of [`$sep`](../SYNTAX.md#repetition-and-lists).

For example, given `Expr: Expr '+' Term | Term;` and `Term: 'x';`, incoming calls to `Term` show `Expr` with two locations. Outgoing calls from `Expr` show the recursive call to `Expr` and both uses of `Term`. Use **Find References** to include directives and `$name` substitutions, or if your editor lacks a call hierarchy view.

The hierarchy uses the open file's symbol index. It skips undefined or multiply declared names and can show rules recovered after a syntax error. Reopen the hierarchy after editing the file. Clients must return the item's `data` with each expansion so the server can reject results from an earlier revision.

### Rename Symbol

Select a token, nonterminal or precedence name in an open grammar and run **Rename Symbol**. The server updates its declarations, uses in patterns, directive targets such as `%start`, `%merge`, `%allow` and `%prec`, and [`$name` substitutions](../SYNTAX.md#variable-substitution). A `%prec` that names an explicit local binding keeps that name.

Rust actions keep their [local bindings](../SYNTAX.md#named-variables). For example, renaming the token `num` to `number` changes `num { num }` to `num=number { num }`. This also preserves `@num` and Rust expressions that use the original name. Select the grammar symbol or the name after `$` to start a rename. Plain Rust identifiers, binding names, comments and strings are outside its scope.

Use a distinct Rust identifier. The server rejects reserved names, raw identifiers, ambiguous declarations, syntax recovered after an error and changes that would capture a substitution or change precedence lookup. Each request uses the current text. Clients that support `documentChanges` receive a versioned edit. Other clients receive `changes` for the same file.

Review uses of generated Rust names separately. For example, renaming a start symbol from `Expr` to `Sum` changes the generated context from `ExprContext` to `SumContext`. The server leaves Rust callers and other files untouched.

### Nonterminal hover

**Unreleased.** Start the server with `rustylr lsp --grammar-sets` to see FIRST, FOLLOW and nullability. In VS Code, set `"rustylr.server.command": "rustylr"` and `"rustylr.server.args": ["lsp", "--grammar-sets"]`, then run **RustyLR: Restart Language Server**.

Hover over a rule name, a start symbol or a standalone nonterminal in a production. For example, in `List: Item* ']';` and `Item: 'a';`, hovering over the definition of `Item` shows that it cannot match empty input (**Nullable**), can begin with `'a'` (**FIRST**) and can be followed by another `'a'` or the closing `']'` (**FOLLOW**). Compound patterns such as `Item*` keep their own type and syntax help.

The sets describe the expanded grammar across all [start symbols](../SYNTAX.md#start-symbol-must-defined). They include reachable productions before precedence and semantic actions can rule out a parse. For the lookahead of a particular LR state, [inspect the state](../example/diagnostics/README.md#inspecting-a-conflict-state). An empty set appears as `∅`. The symbol `$` marks end of input, `error` marks recovery and `<Others>` covers input outside the declared tokens or literal ranges.

With the flag enabled, type analysis retains a bounded copy of the expanded symbols. The first nonterminal hover computes the sets once per revision. The default configuration skips both steps. Each set shows up to eight entries and counts omitted entries, including long names. The server omits the section for unreachable rules, recovered or unresolved grammars, more than 125 declared tokens or literal partitions, or when expansion or propagation exceeds its work limit.
