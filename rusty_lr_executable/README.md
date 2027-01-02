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

## Open a result in the Playground

In an interactive terminal, follow **Open in Playground** under a conflict or use the link after a report. If your terminal does not recognize file URLs, copy the entire URL, including everything after the hash sign, into a local browser. The viewer runs offline. It never needs a running CLI, web server or upload.

```sh
rustylr example/diagnostics/multiple.rustylr out.tab.rs
rustylr --analyze --state 6 example/diagnostics/multiple.rustylr
rustylr playground example/diagnostics/multiple.rustylr --diagram --rule Expr
rustylr playground example/diagnostics/multiple.rustylr 2pbcy --replay balanced --mode batch
```

Open each link before the next command. The first stops at the second plus in `1n+n+n`. Select either branch to compare the accepted trees. A diagnostic receives a case link only when both paths can be reproduced on the same complete input. Incomplete examples, unsupported rewrites and the [Playground limits](../playground/README.md#scope) can prevent replay. The compiler still reports the conflict.

For a warning about an unreachable rule, **Rule dependencies** opens the [direct dependency graph](../playground/README.md#follow-rule-dependencies) for the written rule, including rules removed by optimization. The graph initially selects the first declared start. Use **From** to check another start. Other warnings and failed builds retain their text diagnostics.

**Lookahead N** opens [the two actions](../playground/README.md#compare-lookahead) for example N, even when there is no complete input to replay. The viewer rebuilds the grammar at the selected optimization level and matches the state before compression, terminal class and ordered action IDs. If the match fails, review the current report. Example numbers restart in each diagnostic.

```sh
rustylr --analyze --compact-lookahead example/diagnostics/grouped.rustylr
```

The default report retains the complete explanation. With `--compact-lookahead`, a linked group with finite bounds and complete search coverage keeps the source labels, action order, optimization level, analysis states, per-pair bounds and suppression hint. Mixed, uncertain and unlinked reports keep the usual text. Use [the cache settings](#cache-and-privacy) to control link creation.

The [state options](#check-a-grammar) preserve the optimization level and distinguish the table before compression from the final table. `--explain-optimization` can open a comparison with `none` for an optimized build. This compares the Playground's grammar tables with the selected optimization level. CLI layout overrides and code generation decisions remain in the text report. In a [debug session](#debug-a-grammar-interactively), enter `link` to print the current position. Use [Share](../playground/README.md#save-or-link-a-view) in the browser to save it.

### Cache and privacy

The CLI caches one viewer per version of its assets. Each canonical grammar path has one HTML file containing a **complete local copy of the grammar, including Rust code, and any input**. Built-in samples have separate keys. A new linked invocation for the same file atomically replaces the previous document, including all its destinations. A clean rebuild refreshes an existing document with no conflict targets. When the revision changes, opening an old URL shows the latest cached grammar with a notice. An already open tab keeps its in-memory contents. Concurrent writers publish complete files and the last replacement wins.

Use `--playground-links never` to disable caching and links. The default `auto` requires a terminal on stdout. Use `always` to include links when redirecting human-readable output. JSON, checks, location lookups, conflict baseline operations and Cargo build scripts do not create links. Cache failures leave the underlying report and exit status intact.

On Linux the directory is `$XDG_CACHE_HOME/rustylr/playground` or `~/.cache/rustylr/playground`. On Windows it is under `%LOCALAPPDATA%\rustylr\playground`. Set `RUSTYLR_REPORT_DIR` to an existing private directory to override it. To open links in a Windows browser from WSL, choose a Windows directory mounted under `/mnt/c`. A remote browser needs access to the same files. The cache has no timer. Delete it to clear saved sources and old viewers. The CLI recreates missing assets on the next linked run.

## Measure semantic values

**Unreleased.** Every generated parser provides `Parser::value_sizes()`. See [measuring semantic values](../RUNTIME.md#measure-semantic-values) to find large payloads and check the effect of boxing them.

## Verify a parser or a parse

**Unreleased.** Use `rustylr verify` to [install the Lean verifier](../verification/README.md#install-the-verifier), inspect its location and run it. Only `install` downloads files. `rustylr verify uninstall` removes the managed copy.

```sh
rustylr verify install
rustylr verify status
rustylr --emit-certificate parser.json src/grammar.rustylr src/parser.rs
rustylr verify parser.json
rustylr verify stack-depth parser.json
```

With no arguments, `rustylr verify` reads a certificate from standard input. Use `rustylr verify -- FILE` for a filename that matches a command or starts with a dash. Run `rustylr verify help` for all verification modes, including [syntax paths](../RUNTIME.md#recording-syntax-witnesses), [action contracts](../verification/Actions.md) and [uniqueness](../verification/Uniqueness.md).

The CLI runs the same `rustylr-verify` executable it selects during generation. The mode and arguments, standard streams and exit code pass through unchanged. Verification requires a working verifier. A missing executable or a failed proof exits with code 1, invalid arguments with 2 and an unmet [stack budget](../verification/README.md#optional-logical-stack-bound) with 3.

## Check a generated parser in CI

With `rustylr` 2.2 or later, run the same generation command with `--check` before any step that regenerates the parser. For a project that uses sparse tables, run

```sh
rustylr --check --layout sparse src/grammar.rustylr src/parser.rs
```

Use the same CLI build and options locally and in CI. RustyLR generates the complete module in memory and compares bytes, including comments, formatting and line endings. The output defaults to `out.tab.rs`. It must be a readable regular file or a link to one. The check never creates, replaces or writes the output. If the file is missing or stale, rerun the command without `--check` and commit the result.

Generation and `--check` run [Lean verification](#verify-a-parser-or-a-parse) when available.

A missing verifier produces a warning. Use `--require-verification` in CI to fail if it is missing. Use `--emit-certificate FILE` to record the checked translation or `--verify-certificate FILE` to check both the evidence and the generated module. Both certificate commands require the verifier.

Use [`--require-path-equivalence`](../verification/Paths.md#compare-syntax-paths-for-every-input) to compare syntax path counts and ordered builder choices with the unoptimized grammar for every start and input, including ambiguous inputs.

Pass [`--require-action-contract FILE`](../verification/Actions.md#verify-all-productions-without-an-input) to check the sorts and rejection policy of a complete pure-action specification during generation. The option combines with both path checks and leaves the generated module and certificate format unchanged.

Pass [`--require-unique`](../verification/Uniqueness.md) to require a proof that every start and complete input has at most one accepting LR path. For optimized builds this includes a comparison with `none`. An unknown result leaves both output files untouched.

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

**Unreleased.** New generated modules use a runtime macro for semantic value layouts. Update the runtime and regenerate checked-in modules together before running [`--check`](#check-a-generated-parser-in-ci). The published 5.2.0 runtime lacks this macro. If you tried the earlier development version, remove `--value-sizes` and `Builder::value_sizes(true)`. Direct generator users can call `Grammar::emit_compiletime()` again. The shared report type is now `rusty_lr::parser::value_sizes::Report`.

**Unreleased runtime change.** Remove the `tree` feature from your dependencies and regenerate checked-in parsers. The runtime no longer keeps a syntax tree stack or exposes tree snapshots. Build application trees in [reduce actions](../SYNTAX.md#reduceaction-optional). To inspect grammar decisions without running Rust actions, use the [interactive debugger](#debug-a-grammar-interactively) or the [Playground](../playground/README.md).

**Unreleased action API.** Regenerate existing parsers with the matching checkout. The `reduce_action`, `merge` and payload `reduce` signatures have changed. Move code that reads an implicit `lookahead` into a production that [binds the following token](../SYNTAX.md#advanced-glr-reduce-controls). Replace assignments to `*@$` or `*@0` with a [span carried in the semantic value](../SYNTAX.md#location-tracking).

**Upgrading to `rusty_lr` 5.2.** Regenerate parsers with `rustylr` 2.2. A parser generated with 2.1 can fail to compile when using its `ParseError` alias or panic at context construction. See the [compatibility tests](../scripts/compatibility/README.md).

Context constructors, `reset`, queries, `debug_check` and `discard_branch` now return their results directly. Remove `?` or `.unwrap()` from these calls. To keep propagating [allocation failures](../RUNTIME.md#allocators-and-allocation-failures) as in 5.1, prefix the method name with `try_` and keep `?`. For example, use `try_new()?`, `try_reset()?` and `try_can_accept()?`. The same change applies to `Node::with_capacity_in` and `Node::reserve`.

**Upgrading to `rusty_lr` 5.1.** Use Rust 1.101 or later and regenerate your parser with `rustylr` 2.1. Use `?` on each item in [`parse_all()`](../README.md#one-result-or-many). Match `rusty_lr::parser::Failure::Syntax` before accessing branch diagnostics. Handle `Failure::Allocation` even with `Global`.

When a grammar returns a generated repetition list, change its type from `Vec<T>` to [`Vec<T, $allocator>`](../SYNTAX.md#allocator-type-optional). A context constructed with `new` still returns `Vec<T>` to its caller.

The `rusty_lr` crate now provides only the runtime by default. Projects with generated parsers can remove `default-features = false`. If you use `lr1!` or `lr1_with_diagnostics!`, enable the `derive` feature explicitly with `cargo add rusty_lr --features derive`.

If you're upgrading from a release with separate parser modes, remove `%glr;`, `--glr` and `Builder::glr` and regenerate checked-in parsers. Replace `<Start>BfsContext` with `<Start>Context` and use [`parse_all()`](../README.md#one-result-or-many) to enumerate successful paths.

## Debug a grammar interactively

**Unreleased.** The [Playground](../playground/README.md) runs in a terminal or [in your browser](https://ehwan.github.io/RustyLR/). Both use the same Rust code to interpret RustyLR's LR tables. Start with the [lookahead example](../example/diagnostics/multiple.rustylr) from the repository root.

```sh
cargo run -q -p rustylr -- playground example/diagnostics/multiple.rustylr '2pbcy'
```

1. Enter `run` to stop at the choice between reducing `p` to `A` or `B`.
2. Press Enter twice to reduce to `A` and shift `b`. Enter `state` to see `Short -> A 'b' • 'c' 'x'`.
3. Enter `run` to see this branch reject `y`. Enter `context` to see why this stack expects `'x'` and the other path allows `'y'`.
4. Enter `run` again. The saved stack and input position return to the choice before `b`. Enter `run` once more, then `tree`, to see the successful branch through `B`.

| Command | Effect |
| --- | --- |
| `step` or Enter, `back` | Move by one action, including an individual shift or reduction. |
| `feed` | Print each action up to the next shift, restored checkpoint, branch result or breakpoint. At the final step, replay from the start. |
| `goto N`, `end` | Jump to step N or the final recorded step. |
| `run` | Stop at a fork, restore, branch result or state breakpoint. |
| `branches`, `branch N` | List all paths or jump to a branch result. |
| `choose N` | Follow a numbered action at the current fork. |
| `context` | Compare the current stack with [all paths for the prefix](../playground/README.md#compare-paths-in-context). Use the printed `goto` commands to visit paths and pending restores. |
| `events` | List forks, restores, rejected branches and matches. Each entry includes a `goto` command and a local link when enabled. |
| `link`, `link context` | Open the current step or its Context in the local viewer by following the printed URL. |
| `replay [LEVEL] [MODE]` | [Replay the same input](../playground/README.md#replay-the-same-input) on two tables. Enter `quit` to return to the original step. |
| `optimization [LEVEL]` | [Compare LR tables](../playground/README.md#compare-optimizations) at `none` and `balanced` (default), `speed` or `size`. |
| `state [N]`, `state N LEVEL` | Inspect the current state, an unoptimized LR state or state N in the selected table. |
| `break N`, `next N` | Toggle a breakpoint on state N or jump to its next visit. |
| `tree`, `tree raw` | Print the current forest with repetition items in source order. Use `tree raw` to inspect the generated recursive nodes. |
| `diagram [RULE]` | Print the written alternatives for one or all rules. |
| `help`, `quit` | List commands or leave the session. |

Steps, branches and choices start at 1. State numbers and token positions start at 0. Use `--start NAME` for grammars with several start symbols. See [input formats and limits](../playground/README.md#open-a-project-grammar). The alias `rustylr debug` accepts the same options.

For example, run `rustylr playground example/diagnostics/multiple.rustylr 2pbcy`. Enter `goto 7` and `link context` to open the current stack and the alternatives after four tokens. Enter `replay balanced batch`, then `events`. Follow the Prune link or enter `goto 4` and `link`. All positions in this session use one [cached document](#cache-and-privacy), including nested replays. Their URL suffixes identify steps or frames without embedding the grammar or input. Opening a CLI step keeps recovery off on reruns and table changes. Choose **Try recovery with none** to enable [browser recovery](../playground/README.md#follow-error-recovery).

In the browser, use **Share → CLI command** to [reproduce a position in Bash](../playground/README.md#reproduce-a-view-in-the-cli).

Use `--json` for the recorded session. Its indices are zero-based. For each step, `contexts[step.pos]` lists the steps and expected tokens for the prefix. The step's `restores` list points to later restore steps.

List bundled grammars with `--samples`. Use `--sample ID` instead of a file to start with the sample's input. An explicit input or `--start` overrides that default.

```sh
rustylr playground --samples
rustylr playground --sample guided/backtracking --replay balanced
rustylr playground --sample guided/backtracking --replay balanced --mode batch
rustylr playground --sample guided/list-fold --replay size --mode first
rustylr playground --sample diagnostics/multiple 2pbcx --replay speed
rustylr playground example/diagnostics/multiple.rustylr 2pbcy --replay size
```

Choose an [input mode](../playground/README.md#replay-the-same-input) with `--mode paths` (default), `--mode incremental`, `--mode batch` or `--mode first`. In a session, try `replay balanced batch`. In any planning mode the JSON report adds `planning`, a `pruned` count per column, rule indices on reductions and a zero-based `blocked_at` token index on each `Prune` step. An index equal to the input length denotes EOF. A [list fold](../playground/README.md#list-folding) after an item reduction has `kind` set to `Fold` and the production ID in `fold`. A fold attached to a terminal shift keeps `kind` set to `Shift`.

In replay, use Enter, `back`, `feed`, `goto FRAME`, `end` or `play`. The last command prints all remaining frames. Use `events` to find decisions, folds and branch outcomes in either column. A held operation appears only when first reached. Use `link` to print a link to either an event or an ordinary frame. Frame numbers start at 1. With `--json`, each `frames` pair indexes `before.steps` and `after.steps` from zero. Repeated indices hold a column. Each column's stack points into its own `symbols` array. The `stops` array contains the zero-based frames where Feed pauses.

Use `--optimization LEVEL` without input to compare tables. Add `--state N` to print just state N from the selected table. Both accept `--json`.

```sh
cargo run -q -p rustylr -- playground example/calculator/src/parser.rustylr --optimization balanced
cargo run -q -p rustylr -- playground example/calculator/src/parser.rustylr --optimization size --state 1
```

Use [`--inspect-certificate FILE`](../playground/README.md#inspect-a-certificate) to compare a generator v4 document with the active grammar. Select `--optimization speed` or `--optimization size` for those builds. The comparison never invokes Lean. See [checking a build](../verification/README.md#build-and-replay) for `--verify-certificate`.

```sh
rustylr playground example/calculator/src/parser.rustylr --inspect-certificate target/certificates/calculator.json
```

Use `--analyze`, `--diagram` or `--state N` without input for the [analysis report](../playground/README.md#analyze-a-grammar), written alternatives or an LR state. All three support `--json`.

`--diagram --json` also returns the [dependency graph](../playground/README.md#follow-rule-dependencies) data. Under `dependencies`, `references` follows the order of rules and alternatives in `sources`. Each site gives a zero-based target rule index and a half-open UTF-16 range within that alternative. The `left` flag marks calls possible before consuming a token. A null flag marks zero repetitions. `nullable` follows rule order. Each rule's `roots` and each helper's `children` index the separate `helpers` array.

**Acceptance covers syntax only.** Rejected paths are inspectable results, so even a session with no accepting branch exits successfully. Grammar, input configuration and analysis errors return a nonzero status. To see a live parser with Rust actions and user data, try the [runtime example](../RUNTIME.md#stepping-through-a-live-parser).

### Compare DFS preferences

```sh
rustylr playground grammar.rustylr --profile
rustylr playground --sample guided/profile --profile --ask
```

Omit the input to find complete examples from a file or a bundled grammar. `--find-examples` makes that intent explicit. Pass `""` to test one empty input and `--start NAME` to pick an entry point. A bounded search can leave some cases open. Generated examples carry no frequency estimate.

For the guided list example, the default report includes these three visits.

```text
  Shift only · "ixp" · #2 at token 1 · step 3
    Reduce · First failure at token 2 ("p"), state 10
  Reduce only · "ixa" · #3 at token 1 · step 3
    Shift · First failure at token 2 ("a"), state 3
  Both · "ix" · #1 at token 1 · step 3
```

On `ix`, Shift shows `Spec+ ["i", "x"]`. Reduce shows `Spec+ ["i"]` and `End "x"`. `--ask` accepts a successful action number, or `s` and `r` for a single shift and reduction. Press Enter to skip a decision or `q` to stop asking. The printed JSON expectation applies to that visit. The grammar stays unchanged. Use `--details` to inspect every visit and tree preview, including other visits to the same state.

```sh
rustylr playground --sample guided/profile --profile --case ixp --case ixa --weights 0,40,60
rustylr playground grammar.rustylr "first input" --profile --case "second input" --json
```

For manual comparisons, the first input is positional or the bundled default when using `--sample` with `--case` or `--weights`. Add up to 15 more with `--case`. Each weight is a whole count from 0 to 1,000,000, in input order. At least one must be positive. In this example the counts apply to `ix`, `ixp` and `ixa`. A zero keeps `ix` visible while excluding it from the totals.

The [offline Playground link](#cache-and-privacy) reopens the search or the explicit inputs and weights. It omits your answers. Use `--playground-links never` to avoid caching the grammar and inputs.

For scripts, `--json` excludes prompts, links and text output. In each site, `examples.shift_only`, `examples.reduce_only` and `examples.both` index `visits` or are `null` when missing. A visit’s `sample` indexes `samples`. Each successful outcome can include a `group` around the lookahead with a half-open `from..to` range. Its `highlight` pair gives the UTF-16 offsets of the lookahead in the displayed `text`. When a repetition can be identified, `lists` contains its label, range, matched `items` and one half-open `[from, to]` pair in `spans` per top-level item. Visit, sample, position and step indices start at zero. Branch numbers start at one. Read the [profile guide](../playground/README.md#profile-backtracking) for the work model and limits.

#### Preview a list edit

```sh
rustylr playground --sample guided/profile --profile --preview
rustylr playground --sample guided/profile --profile --case ixp --case ixa --weights 0,40,60 --preview='Spec+'
rustylr playground grammar.rustylr --profile --preview='Spec+' --occurrence 1 --json
```

`--preview` uses the first available list hint in the profile. Specify a pattern with `=` to select a particular hint. The edit toggles the greedy or lazy spelling at all listed occurrences, or just the one selected by `--occurrence N` in source order starting at 1. The file stays unchanged. The command rebuilds the grammar in memory and compares [results and work](../playground/README.md#preview-a-grammar-edit) on exactly the same inputs. Add `--details` for all result excerpts and the original profile.

In JSON, `preview.edits` gives the original UTF-8 byte offset, one-based line and zero-based UTF-16 column of each replacement. Each entry in `preview.comparisons` indexes a sample and includes `before`, `after`, `change`, `first_changed` and `order`. For example, `[2, 1]` means the results swapped, and `null` in this array marks an unmatched edited result. `preview.weighted` is `null` unless you supply counts. With counts, `first` and `all` are pairs of original and edited totals.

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
Estimated lookup bytes    DirectDense 168, DenseFlat 134, SparseFlat 144
Selected layout           DirectDense (168 <= 8192 bytes)
Generated actions         shared packed direct tables (lossless, no conflicts or recovery)
Packed lookup bytes       168 (actions and gotos)
Final automaton           6 states, 0 shift chains, 2 folded shifts
Repetitions
  'a'+ (production 1)    left recursion, count only when queries borrow, Vec otherwise
    Folded terminal shifts    2
```

**Selected layout** explains the lookup cost comparison. `DirectDense` indexes a full rectangle, `DenseFlat` stores each row from its first occupied symbol to its last, and `SparseFlat` stores only occupied entries and their keys. The generator favors direct indexing for small tables, even when another layout would use fewer bytes. `--dense-limit` sets a threshold for automatic selection. A dense layout can still win above it when the sparse alternative saves too little space. Automatic layout in `size` mode always selects `SparseFlat` and ignores the limit.

**Generated actions** describes what the parser actually uses. With automatic layout selection, a single lossless set of packed tables can replace the selected arrays. If a packed entry cannot express a conflict, for example, the parser may need both sets. The packed byte count covers the action and goto arrays. All figures exclude shared metadata, optional indexes and other generated code. The final binary size also depends on the Rust compiler and target.

**Checked lookahead merge** appears when [automatic state sharing](../SYNTAX.md#optimization-levels) saves rows. Both counts include shift chain compression. The first count uses the ordinary minimized table. The second includes every accepted partial merge. Both preserve the same conflict decisions. The last number counts distinct cells covered by the parser's existing conflict or recovery planning. An EOF-only merge reports zero.

**Repeated scanner shifts** reports the states and terminal classes that share a computed shift destination. **Class continuations** gives the number of packed goto and next-action pairs including unused slots, and the number of stored goto rows. See [table encoding](../verification/Encoding.md) for the generation checks.

**Counted repetition** appears when a [checked counter loop](../verification/Encoding.md#counted-repetitions) can replace part of the packed table. The line gives the ordinary and compact row counts. **Packed lookup bytes** reports the action and goto arrays of the compact table.

**Repetitions** lists each shared recursive production group once, identified by its first production number in the generated module. Here the parser can keep a count and fold two reductions into terminal shifts. The Rust compiler resolves the item and method checks that select a count or a vector. For nonterminal items the report counts reductions eligible for folding. A checkpoint can still require separate reductions at runtime. See [memory use for repetitions](../SYNTAX.md#memory-use-for-repetitions) for the conditions on regrouping and replacing a vector.

The report goes to stdout and also works during generation or `--check`. It leaves the generated module and check result unchanged. Combining it with `--no-optimization` or omitting the grammar gives exit code `2`.

## Exit status

`rustylr` exits with code `0` on success and `1` if it cannot read the grammar, build the parser or write the output file. Invalid command-line values such as `--state abc` give exit code `2`.

If the selected table has no state `N`, either state option reports the error on stderr and exits with code `1` in analysis, generation and check modes. It leaves existing files unchanged and creates no output file. Generation may print parser statistics to stdout before the error. Grammar errors, including denied conflicts, stop the command before state inspection. Passing both state options gives exit code `2`.

## Options

Use [`--playground-links auto|always|never`](#cache-and-privacy) to control browser links.

| Option | Effect |
| --- | --- |
| `--check` | [Compare the generated module](#check-a-generated-parser-in-ci) with the existing file without writing it. |
| `--locate LINE:COLUMN` | [Find the grammar location](#locate-a-rust-error-in-the-grammar) of a generated Rust token without writing files. |
| `--save-conflicts FILE` | Save a [conflict baseline](#check-for-new-conflicts-in-ci) without generating code. |
| `--check-conflicts FILE` | Check for new conflicts without updating the baseline or generating code. |
| `--track-ambiguity` | With either baseline option, [track newly confirmed ambiguities](#track-newly-confirmed-ambiguities) in existing conflicts. |
| `--analyze` | Check the grammar and skip code generation. |
| `--analysis-state N` | Print state `N` before table compression, as numbered in lookahead reports. |
| `--compact-lookahead` | [Shorten linked finite lookahead reports](#open-a-result-in-the-playground) during generation or analysis. |
| `--state N` | Print state `N` in the final table after compression. |
| `-b`, `--no-backtrace` | Omit production backtraces from conflict reports. |
| `-c`, `--no-conflict` | Hide conflict reports and [recursive merge cost notes](../SYNTAX.md#recursive-merge-costs). Deny policies still apply. |
| `-r`, `--no-conflict-resolve` | Hide reports about resolved conflicts. |
| `--explain-optimization` | [Show table estimates, layout decisions and repetition optimizations](#explain-optimization-decisions). |
| `--optimize LEVEL` | Override the [grammar setting](../SYNTAX.md#optimization-levels) with `none`, `balanced`, `speed` or `size`. |
| `-o`, `--no-optimization` | Hide optimization reports. Use [`%optimize none;`](../SYNTAX.md#optimization-levels) to disable optimizations. |
| `--layout MODE` | Choose `auto` (default), `dense` for array lookup or `sparse` for binary search. |
| `--dense-limit BYTES` | Set the size threshold for automatic layout selection. Defaults to 32768 bytes. |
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

### Rust inside a grammar

**Unreleased.** In a trusted workspace, the [VS Code extension](../editors/vscode-rustylr/README.md#extension-settings) can start a private rust-analyzer for `.rustylr` files. Install rust-analyzer and the Rust standard library sources (`rustup component add rust-src`). The RustyLR server handles the grammar and routes requests in Rust above `%%` and in [reduce actions](../SYNTAX.md#reduce-actions). Try completing `item.` and navigating from `item` back to the pattern.

```rust
fn upper(ch: char) -> char { ch.to_ascii_uppercase() }
%%
%tokentype char;
%start S;
S(char): item='a' { upper(item) };
```

Other clients should opt in only for trusted projects by sending a local workspace `rootUri` and the following `initializationOptions`. Use an absolute executable path or a name on PATH. RustyLR skips relative PATH entries. Omit `command` to use `rust-analyzer` on PATH. The optional maps use paths relative to the workspace root with forward slashes.

```json
{
  "rustAnalyzer": {
    "enabled": true,
    "command": "rust-analyzer",
    "owners": {
      "src/grammar.rustylr": "src/parser.rs"
    },
    "parents": {
      "src/expr.rustylr": "src/lib.rs"
    }
  }
}
```

**Editing before the first build.** With just `src/lib.rs` and `src/expr.rustylr` in a Cargo package, RustyLR appends a child module to a private copy of `lib.rs` in memory. A grammar can use `super::State` to refer to a type defined in that file. The same works for a binary with `src/main.rs`. This editor-only module leaves the source files untouched. Building the application still requires the normal parser generation and module declarations.

RustyLR selects one module per grammar. Restart the server after changing settings.

1. An explicit `owners` entry replaces the entire module in memory. Use it for a dedicated generated file or [include wrapper](../example/json/src/parser_expanded.rs) already linked into the crate.
2. An explicit `parents` entry preserves the saved parent and adds the private child. Use it when both `lib.rs` and `main.rs` exist or the project uses a custom layout.
3. Otherwise, RustyLR looks for a single sibling named `parser.rs` or `parser_expanded.rs` for `parser.rustylr`. Without one it looks for a conventional parent, such as `src/foo.rs` or `src/foo/mod.rs` for `src/foo/parser.rustylr`, then a unique crate root. The parent must itself belong to the crate.

If rust-analyzer reports an automatically selected sibling as `unlinked-file`, RustyLR retries with a private child module. An explicit selection stays in effect and produces a hint if it is unlinked. Reopen the grammar after changing the module layout. For layouts that rust-analyzer cannot discover, such as some macro-generated modules, choose a linked parent explicitly.

RustyLR checks that the grammar, selected Rust file and Cargo manifest resolve inside the workspace root. It skips embedded Rust outside the root. If the choice is ambiguous, a diagnostic suggests the relevant setting. Without a project context, rust-analyzer analyzes a detached in-memory file with standard library support. Project imports may then be unresolved.

Completion, hover, signature help, definitions and references use the unsaved grammar. RustyLR gives each action its resolved inputs and expected result before grammar optimization. It preserves copied Rust text and maps named bindings back to patterns. Edits requiring extra imports and diagnostics outside mapped ranges are omitted. Rust rename and macro expansion are outside this integration. An incomplete grammar can prevent action type resolution.

**If rust-analyzer is unavailable**, grammar completion, navigation and diagnostics continue to work. RustyLR logs the failure to stderr. A missing executable disables embedded Rust until restart. After a process failure, RustyLR waits 30 seconds before retrying on a subsequent request. It does not install components. If you use rustup, check that its active toolchain includes `rust-analyzer` and `rust-src`. Restart the server after fixing the installation.

The private process sees the unsaved grammar and reads the parent and other modules from disk. RustyLR creates no temporary crate, generated file or target directory for these buffers. RustyLR disables build scripts, procedural macros and check-on-save and requests offline, locked Cargo metadata. It clears both Cargo compiler wrappers and disables automatic rustup toolchain installation for this process. External tools can still maintain their own caches.

**Trust boundary.** These settings do not sandbox rust-analyzer. It runs with your permissions. Cargo and the toolchain can still execute local programs, read configuration from parent directories and follow dependencies outside the workspace. Only enable this integration for projects and tools you trust.

Use a rust-analyzer supporting `cargo.metadataExtraArgs` and document diagnostic requests (tested with 0.3.3162). RustyLR pulls diagnostics for the current edit and combines them with grammar diagnostics. It ignores unsolicited Rust diagnostics. Run your usual build for compiler errors, generated types or build-time configuration. [`--locate`](#locate-a-rust-error-in-the-grammar) links verified tokens in saved generated code separately.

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
