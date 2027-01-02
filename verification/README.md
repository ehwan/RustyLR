# Lean verification and certificates

**Unreleased.** RustyLR can check each parser it generates against the actual grammar rewrites, table transformations and encoding. The native Lean verifier sees every recorded row, even for a grammar with only one parse. Generated Rust contains neither the verifier nor a certificate. Running a parser never requires Lean.

## Build and replay

The CLI and `build.rs` look for a separate, trusted `rustylr-verify` executable on the build host. If it is missing, they warn and generate the parser without verification. If a verifier is found but fails to run or rejects the evidence, generation fails before replacing the output. A successful ordinary build alone does not establish that verification ran.

| Entry point | When the verifier runs |
| --- | --- |
| CLI generation, `--check` and `--locate` | Automatically when available. Pass `--require-verification` to fail on absence. |
| [`rustylr verify`](../rusty_lr_executable/README.md#verify-a-parser-or-a-parse) | Required for certificate and witness verification. |
| `--emit-certificate FILE` and `--verify-certificate FILE` | Always required. |
| [`--require-path-equivalence` or `Builder::require_path_equivalence(true)`](Paths.md#compare-syntax-paths-for-every-input) | Compare every start and word with optimization level `none`. Ambiguity is permitted. |
| [`--require-action-contract FILE` or `Builder::require_action_contract(path)`](Actions.md#verify-all-productions-without-an-input) | Check pure expressions for every original production and declared merge. |
| [`--require-unique` or `Builder::require_unique(true)`](Uniqueness.md) | Requires a proof of at most one accepting path per start and complete input. Optimized builds also require transfer from `none`. |
| `build.rs` | Automatically during generation. Use `Builder::new().require_verification(true)` for a required check. |
| `lr1!` and `lr1_with_diagnostics!` | Off by default even with all features. The [test suite](#development-checks) opts in explicitly. |
| `lr1_with_verification!` | Explicit opt-in for one macro. A missing verifier produces a warning. |
| LSP and analysis without code generation | Never. No parser is emitted. |

### Install the verifier

`rustylr-verify` is a separate native program built from the Lean proofs and checks in this directory. Use a trusted verifier built for the computer running code generation, from the same revision as the generator. It receives grammar and Rust action text on standard input.

On Linux x86-64 (glibc) and Windows x64, install the CLI and the matching verifier with these commands.

```sh
cargo install rustylr
rustylr verify install
rustylr verify status
```

Only `verify install` downloads a verifier. It uses `curl` and `tar` to fetch the [GitHub Releases](https://github.com/ehwan/RustyLR/releases) bundle for the generator's target `rusty_lr` version. The CLI has its own version number. The installer checks the archive against `SHA256SUMS`, checks the platform, release and executable digest against `BUILD.json`, then verifies a small grammar before replacing the user copy. The checksums come from the same release. See the [binary release guide](../scripts/dist/README.md) for platform requirements.

There is one installation per user in `~/.rustylr/verify` (`%USERPROFILE%\.rustylr\verify` on Windows). Run `rustylr verify install` again after updating the CLI. The generator skips a user installation whose release tag or certificate version in `install.json` differs from its own. For projects on different releases, select a specific trusted verifier with `RUSTYLR_VERIFY`.

`rustylr verify status` checks the installed file's digest and shows which executable the CLI selects. `rustylr verify uninstall` removes only the managed executable and its installation record. Neither command downloads or runs a verifier. A bundled or separately configured verifier can still be selected after removal.

If the installation record is damaged, rerun `rustylr verify install`. It preserves the old files under `~/.rustylr/.previous-*/verify` and prints their location. An interrupted installation can leave a partial download in `.install-*` or a previous copy in `.previous-*`. Once all installers have stopped, check `rustylr verify status` and reinstall if necessary before removing leftover directories.

You can also download the matching bundle manually, check its SHA-256 digest and extract the directory intact. A bundled verifier runs without Lean. When no bundle matches, use the source build below.

The CLI finds the verifier in this order.

1. If set, `RUSTYLR_VERIFY` must be an absolute path to the executable. A missing file there disables all fallbacks. Correct the setting or unset it.
2. Look for `rustylr-verify` (`rustylr-verify.exe` on Windows) beside the running `rustylr` executable.
3. For a generator running inside the checkout that built it, look in that checkout's `verification/.lake/build/bin`.
4. Use the compatible copy installed by `rustylr verify install`.
5. Try absolute directories in `PATH` in order. Empty and relative entries are ignored.

Keep both files in a trusted directory. The generator never implicitly searches the working directory or the grammar's directory. A selected executable that cannot run or rejects a certificate stops generation. RustyLR never downloads a verifier automatically.

Cargo build scripts and verified macros skip step 2. They find the user installation without a change to `PATH` the next time they generate a parser. Use `rustylr verify` to run the selected verifier without adding it to `PATH`. Use `--require-verification` to require verification from the CLI, or `Builder::require_verification(true)` in a build script.

To build it from source, install [elan](https://github.com/leanprover/elan). It selects the [pinned Lean toolchain](lean-toolchain). From the root of a matching [RustyLR checkout](https://github.com/ehwan/RustyLR), run the following commands on Linux, macOS or WSL.

```sh
(cd verification && lake build)
export PATH="$PWD/verification/.lake/build/bin:$PATH"
```

On Windows, run `lake build` in `verification` and add the absolute path to `verification\.lake\build\bin` to `PATH`. Rebuild after changing Lean sources. The standard Lake build uses the toolchain's normal runtime. The [release build](../scripts/dist/README.md) uses Lean's internal integer implementation and checks the resulting binaries for GMP dependencies.

### Verify a grammar

Use `rustylr --require-verification my.rustylr out.rs` to confirm that an installed CLI can find and run the verifier. For an unreleased revision, build both tools from the same checkout. After `lake build`, try the included calculator from the repository root.

```sh
cargo build -p rustylr
mkdir -p target/certificates
grammar=example/calculator/src/parser.rustylr
out=target/certificates/calculator
target/debug/rustylr --require-verification "$grammar" "$out.rs"
target/debug/rustylr --emit-certificate "$out.json" "$grammar" "$out.rs"
target/debug/rustylr verify "$out.json"
target/debug/rustylr --verify-certificate "$out.json" "$grammar" "$out.rs"
```

* **Standalone replay** consumes one JSON document from a file or standard input. Success exits with code 0. A rejected witness exits with code 1. The file contains grammar facts, action text, type names, tables, row maps and encoding data. Treat it like source code. It is local build evidence and may change across revisions.
* **Replay against a grammar** uses the same generator revision, flags and input. The CLI regenerates and validates the evidence, compares the exact certificate bytes and checks the existing Rust file as with [`--check`](../rusty_lr_executable/README.md#check-a-generated-parser-in-ci). Neither file is rewritten. Use separate regular files for the grammar, certificate and Rust output. Export prepares both files before replacing either. The two renames are separate operations. Replay detects stale output after an interrupted update.
* **Generation** sends the complete certificate to the verifier, including when no file was requested. The CLI exports or compares the same bytes. Optimized builds using `--require-unique`, `--require-path-equivalence` or both send a single `none` reference in the same invocation. An action contract travels beside the translation in that invocation. Keep it with the grammar if replay must require the same specification. The generator's own tests also use internal fragments to cover earlier stages and deliberate mutations. The ordinary file reader rejects fragments.

To check an individual parse on a chosen input, use
[`rustylr verify path`](Paths.md). This reuses the exported certificate.

During verified generation the verifier also
[checks the grammar parser's execution](Frontend.md) on the concrete
grammar input. Saved certificates still describe the translation alone.

### Optional logical stack bound

Run the standalone verifier on a complete certificate to bound logical
stack depth in the final ordinary LR table. The following commands use
the calculator certificate from above.

```sh
target/debug/rustylr verify stack-depth "$out.json"
target/debug/rustylr verify stack-depth --limit 1000 1003 < "$out.json"
```

Both print `{"fixed":3,"perToken":1}`. For **n ordinary tokens**, every
stack on a syntax path has at most `fixed + perToken × n` logical positions.
The count includes state zero, the virtual start and room for the final
EOF shift. Each step of a compressed shift chain counts separately. A
folded append retains an existing frame and may pop separators.

`--limit TOKENS FRAMES` requires the formula to fit the frame budget for
every input up to that many tokens. Both arguments are nonnegative integers.
Use `--help` for usage or `--` before a file name starting with a dash.

| Exit | Meaning |
| ---: | --- |
| 0 | The certificate and any requested budget passed. Only depth requests print JSON. |
| 1 | The verifier could not read or verify the certificate. This takes precedence over the budget. |
| 2 | Invalid arguments. |
| 3 | The certificate passed but the verifier could not certify the budget. It prints the upper bound on stderr. |

For example, a limit of 1,002 frames for 1,000 calculator tokens exits
with code 3. This leaves open whether a real input reaches 1,003 frames.

[StackDepth.lean](RustyLR/StackDepth.lean) reuses the checked [DFS ranking](#ordered-syntax-paths).
Between shifts, only an empty reduction can increase the height. Each
surviving new level has a distinct, decreasing top rank at the same
lookahead. A reduction replacing several new frames inherits the exposed
level's rank. The verifier scans the table once for distinct ranks at
active empty reductions. It budgets one shift plus the maximum count over
ordinary classes per token, with separate allowances for virtual starts
and EOF. `Ranking.stackDepth_no_empty` gives `3 + n` when every active
reduction has a nonempty right-hand side.

The predecessor graph rules out some states, including destinations of
unproductive gotos. It can still include paths through an error shift or
incompatible contexts. The bound can therefore be conservative. See the
[measurements and counterexamples](../research/stack-depth/README.md#cost-and-reachability).

In [Generator.lean](RustyLR/Generator.lean), `validateDepth_erase` proves that requesting the
report preserves the ordinary verification result and rejection message.
All checks, including [ambiguity replay](#ambiguity-replay), counted layout
and [checkpoint queries](#checkpoint-queries), must succeed before the
verifier prints a bound.
`validateDepth_sound` covers all finite prefixes of the decoded machine,
including failures and branches skipped by preview. `DFS.Bounded.jobs`
applies the budget to each active or saved stack separately.
`DFS.Bounded.suspended` extends this to an incremental pause. After the
virtual start, the bound can use the number of ordinary tokens received
so far, since EOF alone completes the framing even for a failing input.

[Queries.Depth](RustyLR/QueryDepth.lean) covers the live stacks obtained
after replay and every reduction or shift visited by an EOF probe on an
ordinary prefix of length **n**. Use **n + 1** for a candidate ordinary
token, even if that probe never shifts. Every current stack must be
reachable on the prefix, as proved at an exhaustive syntax pause.
The synthetic `error` probe can exceed both budgets. For example, in
`S: 'x' | 'y' A B C D error 'z';` with four empty productions, probing
`error` after `y` pushes all four frames before shifting. They contribute
nothing to the cost of an ordinary token. The budget therefore does not
cover the entire `expected_token()` search.

`Queries.LocalDepth` gives a separate bound from any valid stack. Add
`Ranking.cost` for the actual replay columns and the proposed lookahead,
including `error`, to the starting height. In the example the initial
frame, virtual start, `y`, four reductions and error shift reach the
bound of eight frames. This theorem needs no accepting continuation.

The number of checkpoints, replay storage, total search work and allocated
bytes remain outside the bound. The [counted driver](Encoding.md#counted-repetitions),
Rust callbacks and error recovery have separate behavior. The option
changes neither the certificate format nor the generated parser.

### Compile-time generation

Enable `build` on the `rusty_lr` build dependency for a [build script](../example/calculator/build.rs). A strict build can use the following call.

```rust
rusty_lr::build::Builder::new()
    .file("src/parser.rustylr")
    .require_verification(true)
    .build(&output);
```

To check one macro, enable `derive` and `verification` on the `rusty_lr` dependency and use the following form. The feature makes the macro available. Other invocations can share the same generator without recording snapshots or starting the verifier.

```rust
rusty_lr::lr1_with_verification! {
    %tokentype char;
    %start S;
    S: 'x';
}
```

Cargo can reuse build-script output or a macro expansion after a change to the external verifier alone. A cached macro expansion may not repeat a warning. For a fresh check, rerun the CLI or rebuild the consuming package. A build script can track the verifier setting with `println!("cargo::rerun-if-env-changed=RUSTYLR_VERIFY");` alongside its grammar inputs.

## Shared semantics

[Semantics.lean](RustyLR/Semantics.lean) defines one attributed derivation with
ordered children. Each production selects a deterministic action on child
values, their locations and the reduction location. A failed child propagates
its error even when the parent discards its value. A token contributes a span
regardless of width. Only an empty yield gets its position from the preceding
token. Location joins must be associative up to the user's notion of equality.
The value verifier specializes its action theorem to this reduction operation.

The derivation relation describes complete candidates before conflict policy.
Existence alone loses multiplicity. For already ranked lists of successes,
`Equivalent` requires exact order within a fixed parser and permits permutations
within ties across translations. `fixed_order` and `same_results` lift those
conditions to the whole sequence and multiset, respectively. The
[ordered syntax paths](#ordered-syntax-paths) result covers one generated
table. It does not assign ranks to semantic results across translations.

## What the verifier proves

[Generator.lean](RustyLR/Generator.lean) accepts version 4 certificates. The generator records
the emitted grammar, the production usage mask and the declarations needed
to reconstruct LR tables. The verifier compares precedence, associativity,
error precedence and the fallback terminal across the original grammar,
normalization and emission. Version 4 adds the input classifier, literal
ranges, pattern order and empty fallback to the generator header. Older
certificates lack this evidence. Rebuild the generator and verifier together
and regenerate older files.

All builds include normalization, early LR states, pruning, encoding and
[production occurrence checks](Grammar.md#production-occurrence-maps).
An [empty terminal set](Grammar.md#empty-terminal-sets) also requires a
source snapshot before lowering in every optimization mode.
Optimized builds also include the grammar trace between two value passes, minimization and chain compression.
When [lookahead merging](#lookahead-merging) saves states, an extra table
and a record of changed reductions describe the transformation.
Each stage checks its input against the preceding output. The final encoding
must use the checked rows and production metadata.

| Stage | Evidence and scope |
| --- | --- |
| [Value demand](RustyLR/Values.lean) | Start results, merge bodies, required actions, types, bindings and every retained computation's inputs. A backwards walk at each occurrence allows dropping unused pure helpers. The helper and reduction proofs preserve rejection and demanded results when input and effect summaries are sound and locations agree. |
| [Grammar rewrites](Grammar.md) | Replay terminal partitions, reachability, productivity, unit substitution and compaction. The unit proofs cover nested helper execution order for any interpreter. |
| [Normalization](Grammar.md#normalization) | Replay optional expansions, marker trials, reduction cycle checks and repetition rotations. Match the ordered productions and priorities supplied to the LR builder. |
| [Early LR states](Grammar.md#early-lr-states) | Reconstruct LR closure, conflict resolution and compatible cores for all trials. Recompute preferences and payload requirements. Check forced unit reductions, terminal folds, production usage and helper renumbering. |
| [Ambiguity replay](#ambiguity-replay) | Replay both reported actions on one input through EOF. |
| [LR tables](RustyLR/Tables.lean) | Expand chains into single shifts, check the root, reachable domain, coverage and successor maps. Minimization can identify equivalent rows. Pruning may omit unreachable input. Virtual starts cannot enter a compressed cursor. |
| [Lookahead merging](#lookahead-merging) | Check an optional extension of reduction masks, its exact quotient and the affected cells of the compressed table. See [panic recovery](#panic-recovery) for the effect on recovery candidates. |
| [Table encoding](Encoding.md) | Compare decoded actions, packing, ranks, folds, default masks and continuations. Field extraction and conflict preference have separate theorems. |
| [Counted repetitions](Encoding.md#counted-repetitions) | Replay bounded fields against the ordinary LR rows and check the compact actions, gotos, counter transitions and ordered values. |
| [Syntax recognition](Grammar.md#syntax-recognition) | Check equality of the unfiltered grammar languages and preservation of success and failure under the declared conflict policy for every start and finite input. |
| [Optional path comparison](Paths.md#compare-syntax-paths-for-every-input) | Prove equal syntax path counts across builds for every input, including ambiguous words, and compare ordered builder choices. |
| [Optional uniqueness](Uniqueness.md) | Exclude simultaneous successes at each first split and transfer this bound through a checked stack relation across grammar rewrites. |
| [Ordered syntax paths](#ordered-syntax-paths) | Check virtual starts, EOF, decoded choices, stack safety and termination on all finite inputs. |
| [Checkpoint queries](#checkpoint-queries) | Check classification, one-token shifts, goto reports, buffered alternatives, EOF and diagnostic scope. |

`Tables.check_sound` states that successful replay gives logical tables that agree from the root along **every finite path**, including paths looping through a cycle. A path selects successor positions. At the endpoint both walks fail or both expose the same ordered row after renaming destinations. Observations include reductions, preferences, shift and goto labels, push flags, folds and multiplicities. The physical interpretation of a chain is part of the model.

## Ambiguity replay

During verified generation the [builder](../rusty_lr_core/src/builder/counterexample.rs) records each ambiguity it reports after precedence resolution and suppression, before display sampling. An optional `ambiguities` record after `early` pairs those sites with [completed runs](../rusty_lr_core/src/builder/lookahead/replay.rs). The verifier validates them in the same invocation as the rest of the certificate.

[Conflict.check_sound](RustyLR/Conflict.lean) and [validate_sound](RustyLR/Generator.lean) establish that each recorded site has two distinct accepting [DFS executions](RustyLR/Postorder.lean) on `early.raw` before compression. They share the virtual start, input and history, including reductions on the held lookahead. Both take the specified actions from the same stack and consume the entire word through EOF. A missing completion, including an exhausted search budget, fails verification and leaves the diagnosis unchanged.

Standalone replay checks the claims in the file. Use `--verify-certificate` against the original grammar to detect removal of the whole record. An absent record gives no guarantee of unambiguity. The proof covers syntax paths and leaves search completeness, individual source items behind a shift, Rust actions and recovery outside its scope.

Try [multiple.rustylr](../example/diagnostics/multiple.rustylr). Only the `+` conflict among its four examples reports an ambiguity. The [CLI tests](verify.py) replay its certificate and reject corrupted evidence. The [generator tests](../rusty_lr_parser/src/grammar/verification/tests.rs) use the same verifier on `--fragment` inputs, including grammars that stop before emission.

## Lookahead merging

The optional `Merge` pass follows ordinary minimization and precedes chain compression. It starts from the LR table after conflict resolution. It preserves the existing alternatives, preferences, shifts, gotos and folds. A candidate may add a previously absent reduction only in a row with a single forced production. The generator splits incompatible groups and retries the remaining proposal as a whole. It compares final state counts and estimated action and goto storage with chain compression applied to both candidates.

[Lookahead.lean](RustyLR/Lookahead.lean) projects the proposed reduction masks onto the original predecessor graph. For every new cell it follows the forced reductions on the same terminal or EOF. It remembers the exposed caller after a pop, includes all possible earlier frames and checks closure under further reductions in the entire proposal. A reachable shift, missing goto, possible underflow, subsequent empty production or non-consuming unit cycle invalidates the proposal. The initial reduction may be empty. A long chain can depend on arbitrarily many **past** stack frames while requiring only the current lookahead.

`Lookahead.same_language` proves that a checked extension accepts exactly the same finite words for every start symbol in this syntax model. Each run starts in state zero and shifts a virtual start, the input and EOF. `same_runs` keeps the sequence of rule IDs before each shift and the final stack, including the effect of folded appends. `same_choices` preserves the ordered reduction list, including duplicates, at every cell that can reach a shift. The model uses original state IDs throughout.

`Lookahead.check_sound` also covers expected symbols. `same_plans` preserves whether a terminal can shift from the current stack. A failed reduction prefix can still expose a nonterminal goto. For each such report in the extended table, `same_reports` gives a prefix with the same reductions from the original stack on some original lookahead, and conversely. A different lookahead may witness a report only from the initial row of the query.

[MergeOrder.lean](RustyLR/MergeOrder.lean) connects these plans to DFS.
Every successful branch must eventually shift the current token. Its
preceding reductions give a plan on the actual stack. The reverse edge
index contains every frame a shift or goto can push. If either traversal
succeeds, both therefore have the same ordered alternatives at this cell.
Otherwise both return an empty list. `Lookahead.same_order` proves equality
of the full lists of successful syntax paths at every depth, including
duplicates, before renaming states.

`Lookahead.Sharing.sound` links that model to the production shapes and
final rows used by the encoder. `Tables.compose` carries every labelled
walk through the exact quotient and chain compression. The row theorem
preserves destinations up to the two state maps. It does not model the
storage of Rust stack frames.

Separate executable checks protect conflict previews and exclude semantic merges. The `guards` record lists changed cells in the original rows and their physical coordinates after both merge and chain compression. The generator runs its own checks even when the optional Lean verifier is absent.

The generator partitions eager rows by their real terminal sets before refinement. This retains independent EOF-only gains, since EOF always uses planning. It permits wider real terminal sets only when conflict search or recovery already plans the entire token. For recovery this requires locations that exclude the compiled prefix. For real-token widening the verifier requires a conflict or an error shift on both sides. It reconstructs the changed cells even if the record claims both lists are empty. An EOF-only merge must set `planned` to false and leave both lists empty, even if a separate conflict requires planning. Rust checks driver eligibility and excludes a compiled prefix when widening on real tokens. No validation masks are emitted.

[Generated parser tests](../rusty_lr/tests/lookahead_merge.rs) cover rejection, result order, repeated answers, EOF, expected tokens and recovery. These tests exercise Rust execution outside the theorem. As elsewhere, actions on impossible paths may be skipped.

## Ordered syntax paths

For each complete certificate, [DFS.verify](RustyLR/DFSTables.lean) checks
the layout and decodes the DFS choices from flat cells or shared packed
words. Each virtual start must have one plain shift at the root. EOF shifts
must be plain and lead to a state with no further transitions. The decoded
shift destinations, list append widths, reduction IDs and shift preferences
must match the final logical table. The two interpretations share the checked
production arities, gotos and compressed chain steps. Generation requires
no sample input or search bound.

[DFS.lean](RustyLR/DFS.lean) compares two traversals of the LR stack on a
complete sequence of terminal classes framed by a virtual start and EOF.
The reference visits every alternative in table order. The iterator saves
the stack and input at each choice and resumes the newest checkpoint first.
A preview may stop at any depth. It can discard a branch only when forced
steps reach a dead end. A path records shifts and explicit reduction IDs.
A folded reduction has no separate step.

[Ranking.lean](RustyLR/Ranking.lean) proposes a graph of stack predecessors
and natural number weights for each lookahead. [Progress.lean](RustyLR/Progress.lean)
checks the graph from the root, including the possible bases exposed by
each reduction and separated list append. A shift shortens the input.
Each reduction must decrease the sum of the weights on the stack and
a weight for the top state. This proves that all transitions are defined
and the entire finitely branching search tree is finite, including branches
a preview skips. The analysis is conservative. Failure to find a ranking
blocks verification and does not establish a loop.

[Forks.lean](RustyLR/Forks.lean) and [Shortcut.lean](RustyLR/Shortcut.lean)
connect the ordered LR builder rows to the rows just before pruning.
Each successful path keeps every shift. A bypass or fold can omit a
reduction only when it is the sole move on that path, as checked by
replaying the exact history on the current input. Each fork retains its
ordered alternatives and chosen action. The proof pairs the lists of
successful paths pointwise once the reference search has sufficient
depth. Separate ranking checks cover every branch of the unmarked
reference, the ordered builder rows and the decoded ordinary program.
[Alignment.covers](RustyLR/Alignment.lean) transfers a bound on a sparse
table back to its original stack machine, including failing branches.

[TablePath.lean](RustyLR/TablePath.lean) maps the stack through pruning,
minimization, optional [lookahead merging](#lookahead-merging) and chain
compression. The two sides may have different state numbers and cursor
positions. They yield the same lists of successful traces at every
search depth. The sharing step reuses `Lookahead.same_order`.

For a complete certificate, `validate_sound` includes `DFS.Route.Compiled`
and `DFS.verified_prefix`. For every declared start and finite sequence
of ordinary terminal classes, the decoded iterator returns the first
*k* paths of the post-fold table in order, with duplicates, for every
preview budget. This includes early answers and requests longer than the
result list. Requesting zero results still distinguishes a failed parse
from an empty prefix.

[Chunks.lean](RustyLR/Chunks.lean) models incremental input. A refill extends
the active branch and every saved checkpoint. A preview that proves a dead
end using the available input stays negative under any future suffix.
While the stream is open, an empty buffer suspends the search. `Chunks.resume`
proves that the same suspended jobs work for every continuation. For any
partition of the framed input, including empty chunks, `Chunks.online`
proves that the search can pause at any cut and resume with the same
ordered answers. The final input must include the explicit EOF.

The DFS theorem uses the ordinary table. The same certificate connects
[counted regions](Encoding.md#counted-repetitions) to that table through
a separate proof of their private transitions and values.

These results concern a fixed table. Ties across builds, Rust callbacks,
`%merge` and error recovery are outside the syntax model. A reduce action
can reject a syntax path. [Panic recovery](#panic-recovery) reuses this
traversal for one lookahead and checks observations from Rust.

## Panic recovery

Use [recovery witnesses](Paths.md#recovery-witnesses) to check the ordered
results and recovery spans on a specific input under syntax-only execution.

[Recovery.lean](RustyLR/Recovery.lean) uses the same logical stacks and
`Lookahead.Plan` as the merge check. A plan must reach a shift on the
current symbol after zero or more reductions. An empty list from a
completed search means `NoAction`. A cutoff or a broken pop or goto gives
no answer. The verifier never needs to choose a search bound to accept a
certificate.

[RecoveryReplay.lean](RustyLR/RecoveryReplay.lean) keeps the first result
and a suspended tail. On resumption, a branch must pass every buffered
symbol before it can contribute to the current decision. The first viable
plan closes the gate for the entire position, even if every action on
that plan rejects. If all current stacks miss, the gate keeps every
occurrence of the original stacks in encounter order.

| Result | What it establishes |
| --- | --- |
| `plans_iff`, `prefix_panic_iff` | After a completed prefix and probe, recovery starts exactly when it is enabled, the lookahead is a real terminal, and a nonempty list of current stacks all have `NoAction`. The theorem starts at state zero and includes the virtual start. |
| `unwind_iff`, `recover_iff` | For the LR interpreter with a pure route predicate, every recovered result shifts `error` at the nearest prefix with a plan. Then it shifts the same terminal or discards it on a second syntax miss. Rejection drops that path. All successful alternatives at that prefix contribute. |
| `replay_eq`, `eof_only` | Draining the suspended alternatives gives the eager list for any finite input, including duplicates. Each step consumes one position. EOF may resume earlier alternatives but never starts recovery. |
| `checked_policy` | Whenever `Lookahead.check` succeeds, absence of finite plans and the closest error routes agree before and after extension, without a search bound. |
| `checked_replay` | Under the same certificate premise, completed probes with a shared pure route interpreter agree on the ordered list of moves and stacks after any prefix and on the next decision, including candidates that may all fail. The two search bounds can differ. |

The lookahead results above use the original state IDs before quotienting.
The following checks operate on the emitted table. They run in tests and
leave the production certificate format and acceptance criteria unchanged.

### Checkpoint and stack observations

[RecoveryDFS.lean](RustyLR/RecoveryDFS.lean) obtains the decoded table and
checked ranking from `DFS.verifyWith`, sharing the [ordered syntax
proof](#ordered-syntax-paths) and the witness used for the [logical stack
bound](#optional-logical-stack-bound). The bound covers ordinary paths.
`project_sound` decomposes a successful
one-symbol trace into its ordered reductions and one final shift.
`retry_syntax` characterizes discard by the absence of any successful DFS
execution on the retried symbol. Rejecting all actions drops the branch.

[RecoveryStack.lean](RustyLR/RecoveryStack.lean) restricts the proposed
predecessor graph to edges on which the preceding position and stored
state ID determine a unique chain position. It reruns the independent
progress check on that graph. `represented` and `after_step` recover every
position of a valid stack, including the implicit bottom and the offsets
of buried chains. This covers pushes, gotos and folded appends. For a
shared cut, `split_shared` proves that inserting the retained prefix below
the old suffix preserves the frames, live cursor and checkpoint node ID.
`coherent_sound` checks the effective cursor of each segment and requires
all observations of a node at the same instant to agree on its contents
and parent path. A released ID can be reused at a later instant.

[RecoveryCheckpoint.lean](RustyLR/RecoveryCheckpoint.lean) checks a
newest-first sequence of calls to `resume_checkpoint` against the saved
Rust fields. `pop_order` and `drain_order` use `DFS.resume_order` and preserve
the node, index, checkpoint kind, reduction ID or delayed shift, and error
span. Only the last alternative releases the pin. `siblings_sound` relates
the stored choices to a suffix of successful syntax routes. Replaying
one such choice can create more work. An earlier miss or rejection removes
that path before the current decision. For a single live call, `step_sound`
also checks the entire post-call list, including updates to every alias
of the released pin. `repin_order` shows that these updates preserve all
remaining controls and decoded stacks.

[RecoverySnapshot.lean](RustyLR/RecoverySnapshot.lean) relates an accepted
boundary observation to replay from the virtual start and to the complete
ordered list of alternatives obtained by discarding branches in Rust.

| Result | What it establishes for a checked observation |
| --- | --- |
| `checked_step` | A live resume takes exactly the next job and preserves the ordered remainder. An ordinary or error move starts a successful syntax execution on its own lookahead. A parked panic branch has no such execution on the original real token. |
| `checked_log` | When the result iterator runs to exhaustion, every job visible at any observed pop occurs in the rest of the checked log in order, including duplicates. New jobs may run first. This does not require a caller to consume a lazy iterator. |
| `checked_gate` | For a completed probe, the expected gate event contains the absolute input position and every physical candidate in order exactly when recovery is enabled, the token is real and no current stack admits a `DFS.Exec`. |
| `checked_search` | A sufficient depth exists for each observed stack and lookahead. The DFS iterator enumerates those traces in order and restores the older jobs. The test rejects an insufficient bound. |
| `checked_unwind`, `checked_miss` | The retained segment prefix is the nearest prefix with an error plan, its effective cursor is zero and every parked stack is preserved. A reported miss excludes all physical prefixes. |
| `checked_routes` | At the retained prefix, the ordered reduction sequences and shift targets in the error plan agree with the full `DFS.Runs` enumeration for any preview window. |

The [Rust observer](../rusty_lr_core/src/parser/nondeterministic/dfs/verification.rs)
is behind `rusty_lr_core/verification-tests`. The [fixture verifier](recovery/Verify.lean)
compares the actual gate log, including failed recovery attempts, with the
expected events. The live resume hook records control before and after
each call, including choices created during a single feed or at EOF.
It distinguishes an insertion from a covered span of any width.
Boundary observations on independent copies also include range endpoints.
Rust extraction, ownership, allocation, callback effects,
location construction and semantic merges remain outside these proofs.
They impose no additional requirements on [failure histories](../SYNTAX.md#reporting-failures).
The [experiment log](../research/panic-recovery/README.md) records the
counterexamples and fixture-specific assumptions.

## Checkpoint queries

For a complete certificate, [`validate_sound`](RustyLR/Generator.lean) supplies
[`Classifier.Valid`](RustyLR/Classifier.lean) and
[`Queries.Valid`](RustyLR/QueryTables.lean) for the same grammar, start
symbols, conflict policy and physical table. No example inputs or user
actions are needed to check these results.

| Query | Meaning in a valid snapshot |
| --- | --- |
| `can_feed(token)` | The class of the token can shift after zero or more reductions on that same lookahead from at least one current stack. |
| `can_accept()` | The same test on EOF, equivalent to success with exactly EOF remaining. |
| `expected_token().0` | All shiftable public classes, in discriminant order without duplicates. This includes a shiftable `error` or EOF and omits an empty literal fallback. |
| `expected_token().1` | All goto labels visible before or during a reduction prefix, including a prefix with no final shift. Each prefix uses one fixed lookahead. |
| Failure diagnostics | Only the `NoAction` stacks at the reported input index contribute. The result excludes `error` and the empty fallback. The result is `None` if there are no such stacks. A stack with no visible shift can give `Some([])`. |

[Classification](RustyLR/Classifier.lean) checks byte and ASCII lookup
tables and non-ASCII arms against the recorded intervals of the original
terminal identities. Checking the breakpoints of both partitions covers
all 256 bytes and every Unicode scalar value, excluding surrogates. Each
visible literal class has a concrete witness. Merging the fallback with
an explicit range can keep that class visible even when the ranges cover
the entire domain. For custom tokens, the theorem quantifies over all
outcomes of the Rust patterns in declaration order. It preserves the
first match, including an earlier pattern mapped to the fallback.
Each ordinary custom class has a symbolic witness. One pattern matches
or every pattern fails. Whether such a Rust value exists depends on the
token type and the patterns.

[Replay](RustyLR/QueryReplay.lean) starts with the active stack and the
untried moves in each checkpoint. A saved move must be enabled at the
recorded stack and lead to a shift of the saved lookahead. Its continuation
must consume the entire remaining buffer. A saved recovery can finish its
error shift, retry the offending token once and absorb it only if that
retry has no shift. A saved panic search takes the deepest eligible prefix. Later
misses cannot start fresh recovery. Missing input at a checkpoint gives
no contribution in the model. An inactive context has no current stacks.
Dropping exhausted cursors, trimming up to the oldest remaining checkpoint
and rebasing the buffer indices preserve all three answers.

[The single-lookahead search](RustyLR/Queries.lean) derives its bound
from the checked DFS rank, including nullable reductions. Theorems cover
all stacks built by machine moves and recovery pops, and all finite
buffers. [Memoization](RustyLR/QueryMemo.lean) can suppress repeated
visits to the same stack on one lookahead and coalesce equal stacks after
each replayed shift. This preserves membership. The ordered parser must
still retain the individual branches.

[The query decoder](RustyLR/QueryLayout.lean) reconstructs keys,
gotos, chain offsets and rule shapes from the occupied flat or shared
packed slots. [Enumerating only those keys](RustyLR/QueryEnumeration.lean)
and immediately reporting reduction-free cells gives exactly the same
answers as testing all columns. Only the initial row can have a virtual
start key. No shift, including a folded append, can expose the initial
row at the top. Consequently, the physical key iterators need no additional
filter for virtual starts after the start shift. Every goto key is in
range and chain rows have no gotos. [The answer proofs](RustyLR/QueryAnswers.lean)
cover normalization and the separate failure scope. When the failure
stacks at the reported position have exactly the same membership as the
live stacks of an active context, only the `error` class is removed.

[Incremental search](RustyLR/QueryOnline.lean) projects the active job
and saved DFS cursors into a single buffer. Each saved cursor represents
the exact suffix left after at least one choice. [Direct replay](RustyLR/QueryCursor.lean)
can read the saved reductions in reverse storage order and push only
the target state of a delayed shift. This gives the same stack list as
checking the choices again. For a supplied recovery checkpoint the saved
actions must belong to the error cell, and a delayed shift must have
competed with a reduction. Virtual start columns cannot reduce or retain a
pending choice. Removing the start restores zero-based ordinary token
indices and preserves the remaining cursors and their input positions.
At the first exhaustive syntax pause, the union of current stacks equals
the stacks reachable by reading the prefix from the root. This holds for
every partition, including empty chunks, and every preview window.
`Queries.RawShifts` equates the next shift with consuming that longer
prefix in the original conflict-resolved LR rows, before forced units
and folds. For every declared start and legal input prefix,
`Queries.Recognizes` equates `can_accept` with recognition under the
original conflict policy. A specified suffix after a proposed token,
followed by EOF, gives the corresponding theorem for the longer word.
`Completable` quantifies over all finite suffixes of inhabited ordinary
classes. It is equivalent to the existence of an accepting input suffix,
using symbolic outcomes for custom patterns. The synthetic `error` token,
EOF, virtual starts and empty fallback cannot serve as input witnesses.
The one-token shift alone need not have **any**
accepting continuation. [The counterexample](QueryTests.lean) checks an
EOF-free closed set of states of a [generated grammar](../rusty_lr/tests/checkpoint_queries.rs).

[A failed syntax-only attempt](RustyLR/QueryFailure.lean) can also be
checked by replaying the prefix from the root. If no current stack can
shift the proposed lookahead, no suffix can rescue that prefix and token.
Before recovery, the failing stacks at that token coincide with the
current stacks. Earlier failures and action rejections add no classes.
This result requires an exhaustive syntax pause. It applies even when
there are no current stacks, in which case there is no diagnostic there.

A further refill extends the remaining jobs. Discarding a branch removes
only the active job, even if an untried sibling reaches an equal stack.
A filtered search or a snapshot after recovery has the local replay
contract. It need not contain every derivation of the original prefix.

[Stack transport](RustyLR/QueryTransport.lean) starts at the table after
forced reductions and folds. It covers [ordinary state maps](RustyLR/QueryAlignment.lean),
[lookahead merging](RustyLR/QuerySharing.lean) and compression, including
replay at saved positions and diagnostics for the same failure log.
`Lookahead.same_plans` preserves productive choices and
`Lookahead.same_reports` allows a different witness for a whole goto
prefix. The verifier also compares goto columns that no successful
reduction uses. Goto labels refer to the emitted grammar. Earlier grammar
rewrites may remove nonterminals.

The model has no action dispatcher. The proof does not determine which
actions reject, which checkpoints a Rust driver stores, or which failure
position and stacks it selects. It assumes faithful storage of the recorded
logical stacks and input classes. Allocation, callbacks, token pattern
execution and implementation of the query loops remain outside this proof.

## Trust boundary

[Audit.lean](Audit.lean) checks named results for dependencies beyond Lean's standard propositional extensionality, choice and quotient axioms. Most other checks are executable Lean programs. File acceptance uses the compiled verifier and its JSON decoder. Rust supplies the snapshots, symbol identities, helper signatures and action analysis. Standalone replay can establish consistency of this evidence only. A coherently substituted source and translation require an external reference, which the CLI supplies by rebuilding.

The [grammar input check](Frontend.md) covers the recorded syntax run.
The [action read checks](Grammar.md#reads-in-reduce-actions) validate
value slots and recover names independently for a subset of Rust actions.
Tokenization, the construction of typed arguments by Rust actions,
declaration extraction, Rust emission, compilation and runtime behavior
remain trusted. The verifier
reconstructs the builder's LR rows from the recorded productions and policy.
The [recognition proof](Grammar.md#syntax-recognition) compares syntax
on the original token identities. The classifier proof uses the recorded
source ranges or pattern outcomes. Extracting those inputs and emitting
Rust that implements the checked operations remain trusted.
Arbitrary Rust callbacks and shared-state effects remain subject to the [action](../SYNTAX.md#reduce-actions) and [result-order](../RUNTIME.md#result-order) contracts.

## Development checks

The [Lean style guide](STYLE.md) gives examples of how to organize proofs and choose useful helper lemmas.

```sh
sh verification/recovery/verify.sh
(cd verification && lake env lean Audit.lean && lake env lean ChoiceTests.lean)
cargo test -p rusty_lr_parser --features verification-tests --lib
RUSTYLR_REQUIRE_MACRO_VERIFICATION=1 cargo check -p rusty_lr --features derive,verification --tests
python3 -B verification/verify.py target/debug/rustylr
```

The [recovery check](recovery/verify.sh) builds the Lean proof modules
and checks generated parsers in a separate Cargo workspace.
It uses the native verifier in CI. Without `RUSTYLR_VERIFY` it interprets
`Main.lean` for a focused local run. Ordinary parser builds do not import
the recovery model.

The explicit CI setting `RUSTYLR_REQUIRE_MACRO_VERIFICATION=1` compiles the `verification`-enabled proc macro with mandatory checking for all expansions, including existing `lr1!` fixtures. Set `RUSTYLR_VERIFY` first. Ordinary builds do not set this variable.

[Corruption tests](verify.py) exercise complete files, exchanged sections, missing fields and stale output. [Rust fixtures](../rusty_lr_parser/src/grammar/verification/tests.rs) test false witnesses and actual optimization progress. An identity transformation can preserve semantics while losing an optimization. [DFS tests](DFSTests.lean) compare real flat and packed tables, both kinds of sharing, priority winners and reconstructed optional trials. [Query tests](QueryTests.lean) use certificates from the same grammar sources as the API regressions and compare queries with fresh DFS searches. Hand-edited layout fixtures check encoding alone because they deliberately break the translation history.

CI retains generated-byte comparisons, feature isolation, [differential execution](../scripts/grammar-diff/README.md), input partition tests, error recovery, allocator and compilation tests. These observe behavior outside the proved relations.

### Tagged stack plans

With `verification-tests`, the generator unit tests also check a separate
`stack` fragment during emission. The [emitter](../rusty_lr_parser/src/grammar/emit/stack.rs)
uses one plan to generate Rust and report the reads, locations and result
store for each eligible reduction. The [verifier](RustyLR/Stack.lean) derives
the required production IDs from the final grammar, action summaries and LR
rows. Each ID must appear exactly once in production order, with every RHS
occurrence in pop order. Generated list patterns retain this requirement
even when a private accumulator changes their storage type.

The check covers eager, typed custom actions that move the payload out of
the first RHS slot and reuse that slot in the tagged stack. Actions with
aliases or inlined helpers are excluded.
The generator supplies the location type and private accumulator types.
Lean checks the repetition and wrapper relationships, the physical type
keys including boxing, the source of each binding and the goto guard.
It assumes the Rust list rewrite is valid. Column storage, other reduction
shapes and the driver's computation of the parent span remain outside this check.

`SemanticStack.verify_sound` relates accepted entries to the required
sequence. Given incoming frames that supply the expected slots and an
allowed goto, `matchesPlan_valid` establishes the premises of
`reduction_sound`. The latter preserves the named inputs, caller stacks,
result or rejection for a fixed action and parent span. The ordinary
generator certificate and CLI replay omit this development fragment. The
[executable study](../research/semantic-stack/README.md) compares actual
generated methods and checks unit paths, mutations and corpus coverage.
