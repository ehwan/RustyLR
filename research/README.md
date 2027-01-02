# RustyLR research log

Search by problem as well as technique before starting a new experiment. Each entry records what we tried, where it fell short and what would make another attempt worthwhile.

| Previous approach | Outcome |
|---|---|
| [Shipping the Lean verifier](#shipping-the-lean-verifier) | The stock executable links GMP. Rebuilding the native runtime separately keeps the CLI and verifier usable without a Lean installation. |
| [Bounding logical LR stack depth](#bounding-logical-lr-stack-depth) | Reusing the DFS ranking bounds individual stacks. Inactive rows and error-only paths affect the estimate differently. |
| [Opening CLI diagnostics in the Playground](#opening-cli-diagnostics-in-the-playground) | Select a pair by its cell and ordered actions. A replay needs both aligned operations. |
| [Inspecting bindings in the Playground](#inspecting-bindings-in-the-playground) | Tracking syntax roles and rewrites recovers item spans on optimized tables, including valueless lists. |
| [Playground error recovery](#playground-error-recovery) | Recovering too early adds results. Combining equal stacks drops duplicates. A stale stack can change a recovered answer into an ordinary one without changing the count. |
| [Runtime bounds on repetition](#runtime-bounds-on-repetition) | A checked loop reduces table rows for bounded fields. Some short failures and incremental inputs take longer. |
| [Parameterized grammar patterns](#parameterized-grammar-patterns) | Deferred. Grouping can change precedence, bindings and conflicts. |
| [rust-analyzer for embedded Rust actions](#rust-analyzer-for-embedded-rust-actions) | Deferred. Virtual files lost module context or leaked diagnostics. |
| [Predicting which conflicts an edit affects](#predicting-which-conflicts-an-edit-affects) | Deferred. Transitive references selected too much and direct references missed an ambiguity. |
| [Merging resolved LR states](#merging-resolved-lr-states) | Checked partial merging kept the priority split and reduced 334 states to 94. An unchecked union revived a discarded path. |
| [Expected tokens across checkpoints](#expected-tokens-across-checkpoints) | A shift may have no accepting suffix. Only fully replayed alternatives contribute to live queries. Reported failures can have a different set. |
| [Removing runtime tree snapshots](#removing-runtime-tree-snapshots) | Counted parsers need one table. Compact rows require no-op locations, and the first list item still needs a verified base case. |
| [Shared packed parse forests](#shared-packed-parse-forests) | Deferred. Sharing must preserve the observable behavior of lazy enumeration. |
| [Navigating large Playground trees](#navigating-large-playground-trees) | Center the current root. Compare branch choices on their shared path, since the last restore can belong to a later split. |
| [Editing large Playground grammars](#editing-large-playground-grammars) | Render visible lines and handle a single very long line separately. A keyboard jump must consume Enter before focusing the source. |
| [Comparing saved Playground inputs](#comparing-saved-playground-inputs) | Equal result counts can hide grouping changes. Preserve duplicates and compare order separately. |
| [Mixed dense and sparse tables](#mixed-dense-and-sparse-tables) | Deferred after modeling. Small additional savings came with a larger estimated cache footprint. |
| [Caller-indexed LR rows](#caller-indexed-lr-rows) | Exact recovery halved the DSL table budget. Even a native caller address slowed every measured lookup case. |
| [Sharing identical table rows](#sharing-identical-table-rows) | Withdrawn. Smaller generated parsers repeatedly took longer on one C input. |
| [Build dependencies and parser speed](#build-dependencies-and-parser-speed) | Moving the JSON parser alone reversed the Batch and Speed ranking. Branch misses depended on the function address. |
| [Checking ambiguity certificates](#checking-ambiguity-certificates) | A [static check](../verification/Uniqueness.md) now proves unique accepting paths after precedence resolution and optimization. Merged states can obscure the common caller. |
| [Certifying a parser result](#certifying-a-parser-result) | The grammar file is one concrete input at build time. Projected choices and expression sorts admit all-input proofs. A particular application result still needs its input and evidence for earlier rejections. |
| [Single-token edit suggestions](#single-token-edit-suggestions) | Withdrawn. The parser can consume the token that needs deleting before it detects an error. |
| [Verifying LR table transformations](#verifying-lr-table-transformations) | Comparing final sizes alone missed skipped minimization. Three table passes have replayable maps. A separate check covers value elimination. A [shared stack plan](semantic-stack/README.md) detects exchanged reads in generated reductions. |
| [Preserving semantics during optimization](#preserving-semantics-during-optimization) | Inlining changed the accepted language. A [contract review](optimization-contracts.md) found distinct locations for a merged token interval. Certificate replay caught an incorrect payload flag after a chain of unit reductions. A [reduce action study](reduce-actions/README.md) found a false move and a missed list optimization. |

## Shipping the Lean verifier

The default Lake link uses GMP on both release platforms. Removing a single linker flag leaves C++ objects compiled for the GMP integer layout. The SDK allocator object also expects its original C++ standard library. Rebuilding the runtime, kernel and allocator together resolves both issues. Windows can run the resulting verifier from an MSVC Cargo build as a separate process. The [binary release guide](../scripts/dist/README.md) records the source pins, link and license checks. Revisit a single executable if Lean offers a portable, supported runtime distribution for this use.

## Bounding logical LR stack depth

**2027-01-01 · `40b95f1a` · [Lean proofs and experiments](stack-depth/README.md).** In `S: E 'x' S | 'z'; E: ;`, every `x` leaves two states, ruling out one frame per token plus a constant. The [optional check](../verification/README.md#optional-logical-stack-bound) now reuses the validated DFS ranking. On a binary tree of empty productions, a top rank of 511 allowed only nine extra frames at one lookahead. An unproductive goto added no depth. An error-only path still raised the rate from one to five. [Recomputing predecessors](stack-depth/README.md#cost-and-reachability) helped only that fixture among 33 tables. Can we exclude infeasible contexts cheaply? The counted field and RustyLR's own grammar also admit tighter independent bounds. One saved cursor retained 128 buffered tokens with only four active states.

## Opening CLI diagnostics in the Playground

**2027-01-01 · [Linking the current input](../playground/README.md#analyze-a-grammar).** At `none`, unreachable states can still be removed before replay. A [table with one unreachable row](../rusty_lr_parser/src/grammar/optimize/pruning.rs) sends final state 1 to analysis state 2. Retain the inverse of that compaction for each observed fork. The arithmetic example also has two cells on `*`, but `2+3*4` only visits the second. Check the action pair in the exact cell. Two accepting descendants must share a fork and take different choices. A symbolic prefix alone cannot establish this for the current input. Linking merged states would need evidence for the individual incoming stack.

**2027-01-01.** The [offline viewer](../rusty_lr_executable/README.md#open-a-result-in-the-playground) can now reopen a diagnostic without embedding an input in the URL. In [grouped](../example/diagnostics/grouped.rustylr), state 2 on b has three pairs with different bounds. A state alone lost the selection. In [pruned](../example/diagnostics/pruned.rustylr), both branches reject pbct despite t appearing in a representative next set. Keep [pair evidence](../playground/README.md#compare-lookahead) separate from complete inputs. A source dependency graph can show a rule that optimization already deleted.

After the offline viewer landed in `55a9423e`, running `rustylr --analyze --playground-links always` at each tracked grammar's own optimization level yielded 38 lookahead links across 13 of 34 files. The [viewer](../playground/links.js) matched all 38 against fresh WASM results, including 16 finite bounds, one unbounded witness and 21 unknown results. The fixtures deliberately exercise search limits, so these counts say little about real-world frequency.

The [position tests](../playground/links.test.js) reject an in-range frame with a changed blocking token or held column. Browser recovery can insert steps before a CLI rejection, so [offline navigation](../playground/check-links.cjs) restores the terminal's recovery policy. Switching tables and back used to turn a CLI rejection into a recovered parse. Keep that policy with the open document. A state field can also contain an unsubmitted edit, so save the last displayed state and table together. A new invocation still replaces the previous document.

With local links forced on, the [grouped](../example/diagnostics/grouped.rustylr) analysis had 40 lines before terminal wrapping, 27 with `-b` and 22 with `--compact-lookahead`. On [multiple](../example/diagnostics/multiple.rustylr) the same settings gave 100, 67 and 90. Compact mode intentionally keeps uncertain evidence. For a reduction cycle and a denied conflict the source diagram could open while analysis failed. A diagram alone cannot establish the runtime cycle or explain a denial. An undefined symbol blocked both views. Can a source location stay precise when several optimized productions share a label?

## Inspecting bindings in the Playground

**2027-01-01 · [Playground bindings](../playground/README.md#inspect-bindings).** Matching by input span confused two parses of `xxx` with different splits. Vector actions also disappear for valueless items. For `S: xs=$sep(A, ','); A: 'a';` on `a,a`, optimization folds both items and bypasses the start reduction. Track the branch and production occurrence, carry item roles through optional expansion and list rotation, and record forced reductions on the transition that skipped them.

A representative production alone mislabeled `(A|B)+` on `abba` after terminal merging. Retain original terminal identities on generated groups and project source slots through subsequent rewrites. [Regression tests](../playground/bindings.test.js) compare all three optimized walks with All paths replay. The other replay modes can prune choices or stop early. Their event indices cannot be reused directly. Measure the cost of retaining snapshots before extending this to more requests.

## Playground error recovery

The [browser timeline](../playground/README.md#follow-error-recovery) keeps the failed stacks for the current token until all ordinary alternatives have been exhausted. Recovering immediately would add a result for `aby`. Deduplicating stacks would lose one of the two results for `ab?y`. An earlier replay failure on a buffered token is ineligible. Explore choices on the synthetic symbol before resuming the next saved stack.

The last `@error` alone hides earlier ranges. [Nested JSON recovery](optimization-contracts.md#recovery-and-diagnostic-lifetime) can discard a completed subtree and its diagnostic. Track the synthetic nodes on the selected path and retain the unwind that removed each one. The [tests](../playground/recovery.test.js) cover both surviving and discarded errors. Revisit semantic rejection and merges if the generated parser can supply trusted events.

**2027-01-01 · `40b95f1a` · [Panic recovery across buffered input](panic-recovery/README.md).** Replaying a stale branch on `abxy` can preserve the count while replacing a recovery with an ordinary answer. The ordered DFS proof now lets us check [Rust checkpoint and chain observations](../verification/README.md#checkpoint-and-stack-observations) against the decoded program. Boundary snapshots miss choices created and consumed in one feed. Comparing only flattened stacks misses an obsolete parent link after a shared split. Checking each pop alone misses a skipped sibling. The remaining question is how to establish the observation relation for every Rust mutation, including semantic merges, without assuming a faithful export.

## Runtime bounds on repetition

**2027-01-01 · [Study and per-grammar results](repetition/merge/README.md).** After the table optimizations in `90114ba0`, a digit field with bounds `{2,128}` and a delimiter still used 48 rows. A counter brought it down to eight. Replaying the original table for each lookahead detects cases where a field can finish before the caller rejects the token. A check in the final action would miss that distinction.

For the 267 selected grammars, successful `parse()` calls sped up by 3.69× on average (geometric mean). Some short failures got slower, especially when the enclosing action returns a large value. The benefit also depends on how input is delivered. Revisit the selection criteria if incremental parsing becomes the primary workload. Ambiguous choices and rollback still use the original driver.

## Parameterized grammar patterns

**2026-12-30 · `2c2731ef`.** We looked for uses of a proposed `%pattern` macro across 37 grammars and 1,007 alternatives. Seven parenthesized lists in one DSL shared a policy. Three ordinary nonterminals already reduced the number of places to edit from seven to four.

In the [C grammar](../benchmark/real/README.md#reproduce-a-run), grouping the condition only in the shorter `if` alternative raised the conflict baseline from 10 entries to 48. Grouping the `else` alternative as well restored 10. A [pattern group](../SYNTAX.md#pattern-groups) can also hide an implicit binding, change a source range or remove the terminal that gave the outer production its precedence.

**Revisit when** several independent grammars need the same abstraction. Show how expansion preserves bindings, positions and precedence, including when only one alternative changes.

## rust-analyzer for embedded Rust actions

**2026-12-30 · `daff79cc` · rust-analyzer 1.101.0 on Linux.** The same generated action called `State::touch` in two modules. One returned `u8`, the other `bool`. An unlinked virtual file lost method completion. Reusing a real module's path under a different URI scheme sent diagnostics for an unsaved edit to the real file.

**Revisit when** an integration can select the owning module and analyze an isolated buffer. Test both modules, incomplete edits and diagnostics on the original file. For now, ordinary Rust helpers and an [inline `lr1!` grammar](../example/glr/src/parser.rs) let rust-analyzer work in the crate's context.

## Predicting which conflicts an edit affects

**2026-12-30.** Following transitive callers marked every conflict as potentially affected in 77–97% of the cases studied. Following only direct references missed a newly ambiguous input. In the [`pqbx` example](../rusty_lr_executable/README.md#track-newly-confirmed-ambiguities), editing the caller changes which inputs both branches accept while the conflicting reductions stay the same.

**Revisit when** a more selective analysis catches changes in the continuation. Compare its predictions with full before-and-after reports. Keep the distinction between a newly confirmed ambiguity and one the bounded search has yet to find.

## Merging resolved LR states

**2027-01-01 · automatic merging.** [Generated parsers](../rusty_lr/tests/lookahead_merge.rs) now check the continuation before a widened reduction can run its action. With [16 recursive callers and the priority split](../rusty_lr_parser/src/grammar/verification/tests.rs), balanced, speed and size kept 94 states and agreed with the 334-state control on all 1,034 inputs, including failure indices and expected tokens. An unchecked core union used 93 states and lost `ace` and `bcd`. The JSON example went from 98 states to 80. Results, recovery spans and live expected symbols agreed on 2,149 inputs.

Looking farther ahead cannot recover the caller when two prefixes have the same remaining input. The [stack check](../verification/README.md#lookahead-merging) keeps the current token fixed. A witness for an expected nonterminal cannot restart at an intermediate goto. Checking every reduction in the driver slowed whitespace-heavy JSON considerably. Testing the exposed caller before collapsing the ignored suffix restored the fast path. Measure guard costs separately from state counts. Semantic merges, arbitrary action effects on impossible paths and globally minimal partitions remain outside the guarantee.

With the same checkout and only adoption of this pass toggled, [four release layouts](../benchmark/README.md#reading-a-layout-comparison) gave 0.993× across 84 cases and 0.981× across the 24 cases whose tables shrank. JSON went from 120 states to 102 at 1.046×. The large DSL went from 838 to 592 at 0.930× and the calculator with locations went from 30 to 26 at 0.884×. The latter two slowed down at every offset. A trial using a spare length bit on short productions cut calculator instruction counts by 2–3% but changed direction across offsets. Can an estimate of guard cost improve automatic selection without requiring representative inputs?

## Expected tokens across checkpoints

**2027-01-01 · `89e5f49a`, revisited on `f4acb4e9`.** The [integrated query verifier](../verification/README.md#checkpoint-queries) replaces the prototype after the ordered DFS and recognition proofs landed. The checked ranking and suspended jobs now connect the single-stack merge results to buffered alternatives in real generated tables. In a smaller version of [pruned](../example/diagnostics/pruned.rustylr), `S: 'a' Y 'y' | 'b'; Y: 't' | Y E 'y'; E: %prec 'y';` with `%left 'y';` can shift `t` after `a`. Every `y` extends `Y`, so the caller can never finish. Keep completion separate from a one-token query.

On [`sxp`](../rusty_lr/tests/checkpoint_queries.rs), the live set contains `a b d u` and EOF. One alternative cannot replay `p`. Another can replay it syntactically but rejects the earlier `x` in an action. Feeding `d` therefore reports only `a b u` and EOF. Exhaustive syntax-only failure before recovery gives the live classes except for `error`. After action rejection the checked diagnostic contract uses the supplied failure log. Extending it to Rust execution still requires showing how the driver constructs that log, records recovery and stores the logical stacks. Two unvisited branches can reach the same stack. Coalescing them in a query preserves membership, but doing so in the parser can lose a result after a discard.

## Removing runtime tree snapshots

**2027-01-02 · `6c691218` · Rust 1.101.0 · WSL x86-64.** The default build already omitted the tree column, its allocations and its token copies. For the [`query_forks` grammar](../rusty_lr/tests/allocator.rs) with `Global`, `Node` occupied 176 bytes with `tree` and 152 bytes without it. It still occupies 152 bytes. `SContext` occupied 288 bytes in all three builds. The default runtime could already reuse a root, elide no-op locations, fold lists, scan byte runs and dispatch directly or through compiled batches when eligible. Removing the feature let the [fold code](../rusty_lr_core/src/parser/fold.rs) drop its parser and table arguments. The [Playground](../playground/README.md) builds its own trees from trace events. [Source trees](../verification/Paths.md#verify-the-original-grammar-tree) can still be reconstructed from witnesses.

**Generated tables.** The generator used to emit two layouts for a counted field so the target could choose one. The [counter](../rusty_lr_parser/src/grammar/emit/counted.rs) now uses one compact table, keeping ordinary rows in the proof. In the [424-grammar study](repetition/merge/README.md), all 267 selected outputs shrank. Unformatted Rust source totaled 9,677,737 bytes, down from 10,785,315 (10.27%). Binary size was not measured. The other 148 outputs, 267 explicit dense references and all 682 certificates were byte-identical. The nine rejected grammars kept the same diagnostics after normalizing paths. The [driver](repetition/merge/driver.rs) compared 2,701 inputs and 219,664 prefixes. All 43 tracked grammars produced identical Rust and certificates at their own settings and at `speed`, `size` and `none`.

**Two failed simplifications.** A facade can export `Range<usize>` as `DefaultLocation`. With compact rows and no counter driver, even `12;` panicked with `missing goto after reduction`. Keep ordinary rows for explicit runtime paths and [check the resolved type](../verification/counted_paths.py) at compile time. Separately, allowing unit bypass on the base of `S: 'a'!+ ';';` failed [Lean replay](../verification/RustyLR/Early.lean) with `lost base or value`. Preserve the base until a verified `InitEmpty` fold can replace it. The original guard passed on the same grammar.

**Independent runtime savings.** The [merge replay test](../rusty_lr/tests/integration/glr_dfs.rs) on `ab;` observed one copy of a discarded token. Honoring the push bit reduced this to zero while both alternatives still reached the merge. [Planned reductions](../rusty_lr_core/src/parser/nondeterministic/plan.rs) can read the left-hand side and length from the rule index and retain the stack-dependent goto. For 8- or 16-bit symbol and state indices the record shrank from 48 to 40 bytes. With 32-bit indices it shrank from 56 to 40 bytes.

For `query_forks` in release mode, we fed 4,096 copies of `x` with `feed_many` and called `accept` on both default builds. A context allocator wrapping `System` tracked live bytes by requested layout size, including both buffers during growth. Peak live bytes fell from 3,088,384 to 2,957,312 with 16,452 requests in both runs. The stacks had the same depth before EOF (4,097) and both returned 4,096. Enumerating ten tokens still produced 512 results.

**Timing.** The [comparison script](../.agents/skills/rustylr-benchmark/scripts/compare_refs.sh) compared `6c691218` with `WORKTREE` in release mode, with `tree` off at the baseline. Each run matched 42 inputs in two modes. State counts and all 74 reported peak depths were unchanged. The table gives geometric mean speedups (baseline time divided by current time).

The initial run used four pairs per layout. Both four-layout runs followed the `--investigate` schedule of eight pairs per layout on one logical CPU. For the last run, we waited for builds to finish, reused the executables from the right-recursion check and changed `--warmup 5 --iters 30` to `--warmup 30 --iters 300`. All 192 parser function addresses and sizes matched the earlier four-layout run.

| Comparison | Layout | First result | All results | Overall |
| --- | --- | ---: | ---: | ---: |
| Two layouts, 30 iterations | Native | 1.0068× | 1.0194× | 1.0131× |
| Two layouts, 30 iterations | Combined | 1.0080× | 1.0099× | 1.0089× |
| Four layouts, 30 iterations | Native | 1.0039× | 1.0068× | 1.0053× |
| Four layouts, 30 iterations | Combined | 1.0056× | 0.9979× | 1.0018× |
| Four layouts, 300 iterations | Native | 1.0057× | 1.0188× | 1.0122× |
| Four layouts, 300 iterations | Combined | 1.0014× | 1.0001× | 1.0007× |

In the longer run, native instruction counts fell by 0.15% overall and by 2.86% for all results on `dangling_else/nested_128`. Overall speedups by offset ranged from 0.9872× to 1.0122×. The first result on `json/medium_nested_api` went from 0.853× initially to 1.004×. Enumerating `error_recovery/burst_errors` went from 0.931× in the shorter four-layout run to 1.078× in isolation and 1.005× in the longer run. The isolated baseline medians differed by 36.4% across layouts. These timings do not establish a general speedup.

**Remaining uncertainty.** All three full runs took longer to enumerate `json/small_compact` (0.947×, 0.942× and 0.930×). With 100 warmups, 5,000 iterations and 32 pairs per layout in isolation, it took 1.24% longer overall (0.94% to 1.99% longer per layout, 86 of 128 pairs slower). The normalized [JSON benchmark](../benchmark/src/harness.rs) function had the same 7,683 instructions after ignoring addresses and LLVM symbol suffixes. Its `next_accepted` callee grew by 144 bytes. The longer suite measured 0.07% more instructions executed on this case. The cause of the timing difference remains open. Under the same isolated schedule with 1,000 iterations, the first result on `deep_reduce_chain/right_rec_2000` took 0.22% longer, down from 4.60% in the longer suite. Recheck both on a quiet host before tuning the parser for either input.

## Shared packed parse forests

**2026-12-30 · design review.** A shared packed parse forest (SPPF) could reduce repeated work across branches. The difficulty is deciding when to run Rust actions. A caller can stop consuming `parse_all()` after the first success, and two equal values can represent distinct successful branches. Eager evaluation can run actions the caller would never reach. Deduplication can discard a success.

**Revisit with** a design that preserves DFS order, duplicate results, branch rejection, recovery and action side effects when iteration stops early. Compare results against the [enumeration tests](../rusty_lr/tests/integration/accept_all.rs) and [grouping example](../rusty_lr/examples/groupings.rs). A separate syntax-only API could make a narrower promise.

## Navigating large Playground trees

**2027-01-01 · [`f0ee503d`](https://github.com/ehwan/RustyLR/tree/f0ee503d/playground) · Chromium at 1366 × 768.** Open Examples → JSON with `{"a":[1,true,null]}` and table `none`. At 55% zoom the root started beyond the right edge. Fit reduced the scale to 18%. From the tree viewport, reaching Context took 80 Tab presses through 79 nodes.

**Follow-up.** At the same viewport, a 76% minimum for ordinary trees and scrolling to the active root kept the JSON root visible. [Tree navigation](../playground/README.md#explore-a-parse) now uses one Tab stop. Fitting the entire diagram remains an explicit choice. Collapsing a subtree must also skip its hidden edges when replaying a reduction. [Browser checks](../playground/check-bindings.cjs) exercise that case.

**2027-01-01 · Comparing nested splits.** With the arithmetic grammar in [`e6dde5c9`](https://github.com/ehwan/RustyLR/tree/e6dde5c9/playground) and input `1+2+3+4+5+6`, the search visits 42 leaves in 450 steps. The last restore starts branch 42 at step 441. Using that restore to locate the choice between branches 1 and 42 misses their first difference at step 7. Branches 1 and 2 share that choice and differ at step 22. [Regression tests](../playground/parser.test.js) compare the full paths in both orders.

**2027-01-01 · Short screens.** Letting the desktop grid row grow with its contents gave Bindings more space at 1280 × 600, but also let all 42 branch cards expand the page to 3,765 pixels. At 1024 × 675, reserving 400 pixels for the tree and a bounded path list pushed playback 34 pixels beyond its panel. The stacked list can use the same minimum as a pair. Let the viewer grow independently when precedence choices are open. [Layout checks](../playground/check-inspection.cjs) cover both sides of the breakpoints and keyboard access to playback.

## Editing large Playground grammars

**2027-01-01 · [Playground editor](../playground/README.md#open-a-project-grammar).** At `7ecd7aa0` the editor stopped numbering and coloring lines after 4,096 UTF-16 code units, including in [RustyLR's own grammar](../rusty_lr_parser/src/parser/parser.rustylr). Limiting rendering to the visible rows still duplicated an arbitrarily long line. Keep native textarea rendering for oversized windows and measure the prefix only when revealing a target. Counting characters gave incorrect horizontal positions for tabs.

In Chromium, jumping to line 2 of `abc\n123\ndef` from a search field without cancelling Enter replaced `123` with a newline. A simulated click missed this. [Browser checks](../playground/check-editor.cjs) use key presses and verify the original text, including a declaration after 35,000 tabs.

In Chromium 161 on WSL, one Playwright fill of the 37,809-character grammar sent 2,071 input events. The first already exposed the entire text. Adding relational CSS selectors for a separate dialog also made the multiline test time out. Use an explicit class on the dialog and ignore duplicate notifications only within the same revision, field and value. With the CSS fix on both sides, five warmups and 30 alternating pairs at 1366×768, median fill time including two animation frames fell from 2.88 s to 1.21 s after suppressing duplicate edits. This measures an automated browser interaction. Native paste, IME behavior in other browsers and parser execution time require separate measurements.

## Comparing saved Playground inputs

**2027-01-01 · [Checking explicit inputs](../playground/README.md#compare-inputs-after-editing).** Our [earlier study](#predicting-which-conflicts-an-edit-affects) tried to predict which conflicts an edit affects. Running both grammars on saved inputs directly tests specific outcomes. In the arithmetic example, changing `%left '+' '*';` to `%right '+' '*';` keeps one successful result for `2+3*4` but changes the grouping. With `S: A | B; A: 'p'; B: 'p';`, both results group `p` identically. Deduplication loses a success and hides a change in order. [Tests](../playground/cases.test.js) retain both results and compare written rule spans separately. Equal observations still leave other inputs and action results untested.

## Mixed dense and sparse tables

**2026-12-30 · `eabe17ed`.** Choosing a representation per state saved an estimated 2.33% in C and 1.92% in Lua beyond sparse tables with a shared rank index. Against the current dense layout, the model predicted more distinct 64-byte cache lines touched in all 42 input and result-mode combinations. The model used lookup traces and four array offsets. It did not measure cache misses or elapsed time.

**Revisit when** a workload shows substantial savings over the [existing layout choices](../rusty_lr_executable/README.md#explain-optimization-decisions) after accounting for tags and indexes. Measure lookup time on that workload before changing automatic selection.

## Caller-indexed LR rows

**2027-01-02 · `c2ce86b5` · [Decoder, Lean checks and measurements](caller-context/README.md).** The earlier [identical-row experiment](#sharing-identical-table-rows) could not share rows with different lookaheads. A local caller number, aligned across transitions, recovers all 480 DSL expression rows. A union would add 5,500 reductions. Even mutually inverse maps can attach callers to the wrong successors. Verify the restored rows against the original table.

Keep this as an experiment. Only one of 43 tracked grammars saved space with sparse storage. The C preprocessor and Lua also benefited, while C AST grew. Converting back to a state number on every lookup was costly. Keeping the packed address at both ends still slowed each measured case. Revisit when an executor can remove a lookup or when a concrete storage budget justifies the cost. Measure complete parsing and enumeration before adopting it.

## Sharing identical table rows

**2026-12-30 · [PR #254](https://github.com/ehwan/RustyLR/pull/254) · `f1fe18d6` vs. `a994f015`.** Sharing identical `DenseFlat` action and goto rows for grammars with conflicts or recovery reduced unformatted Rust by 9.95% for C and 8.65% for Lua. Earlier trials had already ruled out sharing sparse rows on whitespace-heavy JSON and deterministic dense rows on a large DSL because of input-specific slowdowns.

The default [real-language benchmark](../benchmark/real/README.md) took 0.98% longer to return the first result for C `for2` on WSL x86-64. All four code layouts slowed down in both runs, including the run with reversed measurement order. The separate `prefixes` binary did not reproduce the slowdown. We closed the PR without merging.

**Revisit with** a different placement strategy or a workload with an explicit size budget. Keep the default binary, first result and full enumeration in the comparison. Verify ordered actions and recovery targets for each state.

## Build dependencies and parser speed

**2026-12-30 · WSL x86-64.** A 470-case comparison from `fc1c6312` to `cd8b94e8` found repeatable slowdowns on the RustyLR side of the [Bison driver](../benchmark/bison/README.md#reproduce). Batch `calc_u8/deep_parens` took 4.30% longer across four layouts and 9.60% longer in a same-path rebuild. Matching function addresses brought that case to −0.15%, while Batch `token_lang/optional_heavy` still took 6.99% longer.

Follow-up experiments at `f1fe18d6` tested two proposed fixes.

- Removing the `build` and `derive` features from the driver's normal dependencies slowed `large_dsl_sparse/sql_queries` by 5.66% in Batch and 8.34% in Speed across four layouts.
- Restoring the dependency versions used before [the move to `syn` 3](https://github.com/ehwan/RustyLR/pull/228) left Batch `deep_parens` slower than `fc1c6312` in all 24 pairs for one build.

With pregenerated parsers and a fixed consumer build, the baseline and final executables matched byte for byte in all three modes. The original builds remain sensitive to code and data placement. The hardware cause is unresolved.

**2026-12-31 · `832de814` to `95b8ec7d` · WSL x86-64, Rust 1.101.** Generating [semantic value layouts](../RUNTIME.md#measure-semantic-values) by default left the regular benchmark's `.text` section byte-identical in a same-path rebuild. The Bison driver enables the `build` and `derive` features on its runtime dependency. Its exception table shrank by 668 bytes and the code moved by 672 bytes in all three modes.

Batch `error_recovery/periodic_errors` took 13.73% longer in the initial 12 pairs. A repeat with 16 pairs per layout measured +11.53% at the native address and −9.17% at +32 bytes. The four-layout estimate was +2.21%. Restoring the original section addresses with link-time padding in a separate control gave +1.27%. Batch `large_dsl_sparse/mixed_ddl_fn` measured +2.71% across the four layouts and +0.95% with the addresses restored. Batch `token_lang/optional_heavy` measured +5.59% across layouts and −0.20% in the control. The padding was confined to the control build. Future comparisons should record the exception table size and the placement of read-only data alongside parser function addresses.

**2027-01-01 · `04ed8910` working tree · Ryzen 5 7500F, WSL2, Rust 1.101.0.** On [`json/edge_escapes`](../benchmark/bison/main.rs) (1,024 copies of `\u0041`), Batch and Speed took 28.70 and 17.39 µs in one run, then 17.53 and 28.71 µs in another. The driver built inside the output directory. Rebuilding with the same three-byte path length difference reproduced the reversal. Twelve embedded paths grew by 36 bytes in total. In each mode `.rodata` grew by 32 bytes and the JSON function moved by 32 bytes. Both modes generated identical `json.rs` and parsing tables.

We relinked the same objects with padding before and after the JSON `parse` function, keeping other function and table addresses fixed. We tested four positions 16 bytes apart, reversing the order over eight runs on CPUs 4 and 10. In both modes the function took 29.7 µs at address 32 modulo 64 and 18.3–18.8 µs at the other three positions. Separate user-mode counter runs measured the same median 489,679 instructions and 97,503 branches per timed call. Median branch misses rose from 107–155 to 2,124 at the slow position. The specific branches and predictor mechanism remain unidentified.

The [Bison comparison](../benchmark/bison/README.md#code-layouts) now varies the layout independently of the output path. Keep the native timing, per-offset results and actual function addresses when investigating individual inputs. A suite average can hide a reproducible slowdown.

## Checking ambiguity certificates

**2026-12-31 · `f1fe18d6` · standalone Rocq prototype.** A verifier verified two distinct subtraction trees for `9-3-0` even though both evaluate to 6. After adding left associativity, RustyLR returned only 4 for `9-3-2`. The verifier still accepted the tree yielding 8 because its specification covered the underlying grammar alone.

**2027-01-01 · [Ambiguity replay](../verification/README.md#ambiguity-replay).** The verifier now connects a reported conflict to two complete LR executions. Suppression can remove a report. The absence of a report does not establish uniqueness.

**2027-01-01 · [Unique accepting paths](unambiguity/README.md).** For `S → A x | B y` with A and B both deriving `aⁿ p bⁿ`, a five-pair invariant separates successful suffixes although no fixed lookahead selects the winning reduction. Two copies of one EOF reduction still count twice. In a [merged table](unambiguity/merged.rustylr) Lean rules out every direct suffix certificate in this family. Nine pairs on the earlier rows suffice. The generator check now starts before pruning and reuses the ordered DFS correspondence through decoding.

**2027-01-01 · [Grammar optimization and path preservation](../verification/Uniqueness.md).** At `89e5f49a`, removing an unproductive context restored losing actions and changed the count on `pt` from zero to two. The current optimizer retains priority contexts. Recognition alone cannot count duplicate successes. The [paired proof](../verification/RustyLR/Uniqueness.lean) checks all preimages of merged terminals, restores forced reductions and unwinds rotated repetitions. It proves the same count of zero or one on both decoded tables. Nested folds and recursive lists now pass by using an exit assumption only on shorter runs. Pruning a competing occurrence of an otherwise retained nonterminal can still defeat the [choice labels](../verification/Uniqueness.md#boundaries).

**2027-01-01 · [Paired callers](../verification/RustyLR/Suffix/Callers.lean).** Recording new frames in pairs across shifts certifies [stack](../example/diagnostics/stack.rustylr) and the intervening shift in [after_shift](unambiguity/README.md#integration-decision). Assuming the callers always coincide would miss two successes on `pb`. Unequal pops can still defeat the check. Even perfect caller information leaves [disjoint suffixes with no regular separator](unambiguity/balance.rustylr).

## Certifying a parser result

**2027-01-01 · `54bbd14c`.** With [ordered DFS](../verification/README.md#ordered-syntax-paths) now available, the [Lean probe](parse-witness/Replay.lean) checks one occurrence on a supplied machine. Two copies of reduction 7 on EOF both produce the same reduction and shift. Recording the slot before preview pruning keeps them separate. Missing, extra and out-of-range choices fail replay. Insufficient fuel also gives no witness.

The [design](parse-witness/README.md) separates membership from the first result and exhaustion. On `w!`, the first of three alternatives rejects in Rust and the other two both return 7. Can a checked action specification rule out the first alternative without trusting a recorded rejection or running it twice? A correspondence for indexed choices through grammar rewrites is also open.

**Follow-up.** [Path replay and enumeration](../verification/Paths.md) now check the ordered addresses. The two Rust results alone fail the exhaustive syntax claim on `w!`. An independent [action specification](../verification/Actions.md) justifies the missing result and checks both 7s without another Rust call. Per-input comparison uses restored original trees and requires an exhaustive match. A general correspondence for all inputs remains open.

Grouping by symbol and token range alone would join unrelated branches on `px` in the [merge fixtures](../verification/merges.py). Counting a shared nullable subtree once per continuation would double its contribution. The [graph verifier](../verification/Actions.md#verify-a-merge-graph) retains prefix identities and separates participants from continuations. Distinct addresses restored to identical source postorders still need finer provenance. A combined account of recovery, action rejection and merging would also need evidence for unsuccessful prefixes.

**2027-01-01 follow-up.** The [path verifier](../verification/Paths.md) now binds the instance to the complete generator evidence. A deterministic witness can be empty and valid for many inputs. Supply the expected input and certificate separately.

**2027-01-02 · [PR #307](https://github.com/ehwan/RustyLR/pull/307).** The parser reading a grammar file is itself a RustyLR runtime. [Recording that execution](../verification/Frontend.md) moves its syntax check into generation. On the self grammar all choice lists were empty. They could not reveal an incorrect lexer fallback or a missing folded reduction. Bootstrap now checks actual probes, state and offset observations, and decoded moves for each rebuilt layout. The lexer and the conversion from a recognized grammar into Rust arguments remain trusted.

Counting equal productions from the end exchanged the two occurrences of `'x'` after pruning `Missing Missing`. The earlier proof still passed because either postorder was legal. [Forward occurrence checks](../verification/Grammar.md) now pin the surviving indices. A similar mutation changed an error location without changing recognition. [Recovery events](../verification/Paths.md#recovery-witnesses) must also justify the cut, span and ordered retry paths. Repeated list concatenation during inverse replay and repeated scans of shared merge nodes grew rapidly on long inputs. Deferred concatenation and checked indexes removed those scans. The step budget still bounds a search, not total time or memory.

[Ordered comparison](../verification/Paths.md#compare-syntax-paths-for-every-input) now establishes an all-input result for a sufficient class of rewrites. Of 16 small sparse `none` to dense `speed` comparisons, 14 passed, including `S: S '-' S | 'a';` and duplicate productions. A separated list rotation and `'a'{2,4}? 'a'+!` returned `Unknown`. Matching all caller shapes across rotation remains open. Twelve unit and duplicate-rule examples did not produce a real tie inversion, so the crossing tests deliberately reorder reported results. A total inverse for every optimized tree and an account of Rust side effects would require additional evidence. [Pure action contracts](../verification/Actions.md#verify-all-productions-without-an-input) instead prove sort safety for every original postorder under a supplied specification.

## Single-token edit suggestions

**2026-12-31 · [PR #240](https://github.com/ehwan/RustyLR/pull/240).** The query could suggest inserting `)` before `;` in `add(x,y;`. In `add(x,);`, the [call grammar](../README.md#expressive-grammar-syntax) accepts the comma as a separator and blocks on `)`. By then the query can no longer suggest deleting the comma. It also requires a live context and a suffix that can reach EOF after one edit. Callers handling a returned parse error and editors working with incomplete input often lack one of those conditions.

**Revisit when** a concrete editor or diagnostic workflow can use suggestions at the positions it needs. Test both inputs and incomplete lines without replaying Rust actions or changing recovery.

## Verifying LR table transformations

**2026-12-31 · `8aa56c5b`.** The grammar `Root : 'a' 'x' 'z' | 'b' 'y' 'z';` went from 10 rows to 10 after minimization and 8 after chain compression. The old size check still passed when minimization was disabled. The [recursive fixture](../rusty_lr_parser/src/grammar/verification/tests.rs) exercises pruning, minimization and compression separately. It went from 43 to 39 to 35 to 33 rows.

The [integrated verifier](../CONTRIBUTING.md#verify-lr-table-transformations) reconstructs row maps independently of the optimizer. The new test caught a deliberately skipped minimization pass. Flipping the first ordinary shift’s `push` bit after minimization also failed verification at the affected row. Extending this method to earlier rewrites needs a relation for changed production identities, stack shapes and observable action effects. Row correspondence alone cannot justify eliminating a reduction that can return `Err`.

**2026-12-31 follow-up at `aad94949`.** An unused, retained `Unused(char): 'x' 'y'!;` still needs the value of `'x'` to compile. Starting from observable effects alone would miss clearing the terminal’s `data_used` flag. The [demand check](../verification/RustyLR/Values.lean) now follows dependencies of retained computations too. It trusts the action summaries. The [unit substitution check](../verification/Grammar.md#action-timing-and-priority) also checks how the helper definitions arise.

**2026-12-31 follow-up to `eba528ae`.** [Lean validation](../verification/README.md) now shares grammar snapshots across both value passes and the intervening rewrite trace. Swapping the names in `a=E b=E { a - b }` preserves both read positions but changes the result. Keep binding identity and merge bodies in the evidence. The table proof covers arbitrary finite walks and emission checks the final row image against the encoder input.

**2027-01-01 · `89e5f49a` · [Semantic stack bindings](semantic-stack/README.md).** With the grammar and action unchanged, swapping two generated `char` reads in `lhs=Atom sep=Skip rhs=Atom` changed the difference on `932` from 7 to −7. Swapping only the locations kept 7. Lean rejected both and caught a missing operand even when the added discard agreed with the push bit. An incorrect parent span still reached the action.

The [shared plan experiment](semantic-stack/README.md#corpus-and-output-identity) preserved all 140 generated outputs. Comparing actual variant keys fixed two false alarms on nested generics. A valueless symbol sharing a name with a Rust constant exposed a separate false alarm. Checking only submitted plans missed a deleted calculator reduction. Exempting pattern consumers then missed a deleted AST reduction. The [generator test verifier](../verification/README.md#tagged-stack-plans) now derives the required sequence independently of the plans, with separate storage keys for private accumulators. It caught all 642 single omissions. Extending the proof to the list rewrite itself still requires a relation between a materialized list and its accumulator.

## Preserving semantics during optimization

**2026-12-31 at `832de814`.** In the [regression grammar](../rusty_lr/tests/integration/optimizations.rs), `Language` accepted `pcx` and `pcy` without optimization. Substituting `'p'` for both `C` and `D` made `High` and `Low` compete on `'c'`. Then `%dprec` discarded the only path for `pcy`. Separate examples exposed reordered actions, lost effects during recovery and a missing single-child location merge.

Requiring a symbol to occur just once in the grammar blocked safe substitutions in disjoint contexts. The [unit pass](../rusty_lr_parser/src/grammar/optimize/unit_elim.rs) instead groups possible LR items by their incoming symbol. The [terminal pass](../rusty_lr_parser/src/grammar/optimize/terminal_merge.rs) checks whether intervening alternatives could reduce on the same stack. The [IR tests](../rusty_lr_parser/src/grammar/tests/codegen_and_optim.rs) check that safe subsets still merge.

**Revisit when** a grammar loses a useful optimization because distinct states share an incoming symbol. A more precise analysis must still preserve the competing actions, their timing and the location history covered by the regression tests.

**2026-12-31 follow-up to `b093554a` on WSL x86-64.** The [bootstrap grammar](../rusty_lr_parser/src/parser/parser.rustylr) grew from 215 to 263 states. Sharing equivalent terminal-set reductions for custom locations brought it to 220 but left mean parsing time within 0.1% of the fix across four grammar inputs. Instead, the bootstrap parser now carries integer ranges on its stack. It converts them to the existing location type when storing spans or reporting errors. This brought the state count to 217. The [location tests](../rusty_lr_parser/src/grammar/tests/parsing.rs) cover empty input, recovery and token groups.

On the same grammar file from `832de814`, `Grammar::parse_args` took 7.1% less time than at `b093554a` across four code layouts. Against `832de814` it took 1.8% longer at the native layout and 1.1% less time across layouts. The separate [C ambiguity benchmark](../benchmark/grammars/c_ambig_glr.rustylr) still needs attention. Keeping the fallible `TypeName` reduction added one state and increased user instructions on `semantic_prune_160` by 24% for the first result and 20% for all results. Investigate the cost of the choice at `ident` while preserving the point at which `Err` rejects a branch.

**2026-12-31 follow-up to `8aa56c5b`.** A custom location used to record an extra merge for `A: 'a';`. Under the [location contract](../rusty_lr_core/src/location.rs), a single child retains its span and joining adjacent spans is associative. The [list and recovery comparisons](../rusty_lr/tests/integration/optimizations.rs) now track ordered token IDs and span endpoints across gaps. The distinction matters for empty rules. Moving an empty base from after a token to before it could include the preceding gap. Keep regrouping limited to nonempty list cores.

**2026-12-31 follow-up to `8aa56c5b`.** Scanning identifier tokens counted `node.child` as a read of a binding named `child` and missed `format!("{child}")`. The [action analysis](../rusty_lr_parser/src/nonterminal_info/action.rs) now separates binding reads from permission to skip unused work. [Grammar tests](../rusty_lr_parser/src/grammar/tests/codegen_and_optim.rs) check that a discarded tuple can make its inputs dead while a shared action chain retains a prefix that can reject. [Runtime tests](../rusty_lr/tests/integration/actions.rs) cover implicit captures and rejection through a macro or `?`.

Keep the timing guard on unit reductions. Syntax alone cannot resolve calls, macro expansion or implicit dereference coercions. Revisit moving an action across a sibling only with evidence that doing so preserves the value and branch effects.

**2026-12-31 follow-up to `3b44108d`.** In [two consecutive unit reductions](../rusty_lr/tests/integration/glr_results.rs), preparing the branch before computing a span lets it move the only child into the result. The watched location was cloned twice before the change. Afterward it was never cloned when both actions read `@$`, and cloned once when one action consumed an owned `@1`. Incremental and batch input agreed. Keep child bindings owned so a wider rule can move independent child spans into its result, and let `@$` borrow the combined location. These are operation counts. Elapsed time depends on the cost of `Clone`. Revisit lazy joins if a workload spends significant time constructing unobserved parent spans. Empty rules, recovery and EOF still need the previous endpoint.

The [contract review](optimization-contracts.md) documents the result order, synthesized values, recovery, and nullable prefixes at a merge.

**2026-12-31, `8aa56c5b` to `314e316e` on WSL x86-64.** In [the range calculator](../benchmark/grammars/calc_range_loc.rustylr), both revisions used 30 states. Peak depth stayed at 406 for nested parentheses and 8 for the flat expression. With [the comparison script](../.agents/skills/rustylr-benchmark/scripts/compare_refs.sh) and `--filter calc_range_loc`, geometric mean speedups across two layouts were 1.051× for the first result, 1.063× for enumeration and 1.057× overall. Native layout speedups were 1.061×, 1.071× and 1.066× respectively. All four inputs and modes improved in both layouts. This measures the combined action and location changes on one grammar. It does not isolate the cost of cloning a location.

In the [pattern folding tests](../rusty_lr/tests/integration/optimizations.rs), the optimized parser can group a letter into `Letter+` while the reference still awaits the semicolon. The tests originally compared subtrees under pending wrappers. After [removing runtime snapshots](#removing-runtime-tree-snapshots), they complete cloned prefixes and compare values, item order, locations and error positions.

**2026-12-31, after `e283c2e4`.** The [target action contract](optimization-contracts.md#target-contract-for-synthesized-values) moves required results into semantic values. Recovering an outer JSON object can discard a child's diagnostic. The contract for retaining that information is still open.

**2026-12-31, after `4076dc37`.** Recovery can discard a diagnostic carried
by a discarded semantic value. The [certificate fixtures](../verification/verify.py)
also exposed a chain `C → 't'`, `A → C`, `B → A!`. Looking up an already
redirected goto kept a value after the final discard. Follow the original
gotos and check the resulting payload bit for the whole chain. This was a
storage mismatch. No change to the accepted language was established.

Mandatory expansion of `'!'? Expr '&' Expr` used to give the same first
result for greedy and lazy on `!t&t` when `'!' 't'` was also an atom.
[The input split tests](../rusty_lr/tests/integration/contracts.rs) distinguish
both readings and their locations. Preserve the local choice before taking
the item, including when the other reading starts with an empty reduction.

Always inserting a marker for the present alternative created a new
zero-input cycle in `E: 't' | P? E '&' E; P: E ';';`. The prefix can return
to the identical decision before consuming a token. Check left corners
through nullable prefixes and retain the ordinary two productions in that
case. Treating the marker like a user reduction also let `N: %dprec 1;`
remove the prefix from `E: 't' | N '!' 't' | '!'? E '&' E;`, rejecting
`!!t&t`. Keep that internal choice outside rule priority and preserve
the original shift preference when a second quantifier competes.
An empty left corner must still compete with other reductions. Checking
only the first shift missed a later conflict in
`E: Low 't' | '!' High 't' 'x' | '!'? E '&' E; High: %dprec 1; Low: ;`.
The marker separated the two paths through `!` and let `!t&t` succeed.
Disabling every marker whenever either table resolved a conflict kept
that rejection, but adding an independent `Sum` with `%left '+';` then
changed the first reading of `!t&t` in a lazy expression grammar.

Compare the ordinary and proposed tables along the same production paths.
Pair the entry states for each nonterminal with its caller's lookahead.
Advance only the proposed state at a marker. Check shifts along the
right-hand side and the final reduction on the caller's lookahead. A
comparison of whole rows would mix actions from different callers.
A goto alone is insufficient. In `Root`, `High` removes the only way
to complete `Low` on `!`. Following that goto on `!` would make an
unreachable conflict in `Nested` suppress the preference in `Safe`.
Resume callers only after the child completes in both tables on the
required token. Reuse completed calls to handle left recursion. Walk
only productions with a finite yield and derive FIRST from those rules.
The actual table still includes the effects of priority on live rules.

In `Line: Expr ';' | error ';';`, splitting the shift of `!` made `!;`
return a recovered line twice. Both failed stacks unwound to the same
recovery point. Trace stack edges in both directions from states that
can shift or reduce on `error`. Keep the original decision if either
an ancestor or a continuation sharing that first token can recover.
A recovery alternative beginning with a different token can still
coexist with a preferred prefix. This guard is conservative. It does
not establish equivalence of arbitrary recovery histories.
Compare all decisions together first. In the `Pair` fixture, moving just
one of the two paths through `Atom` would hide the conflict on `x`.
The same optional in the same state also has a conflict on `q` where a
marker must be omitted. Neither the helper ID nor the set of preceding
states is enough to group decisions safely.

Identify a changed action by the original state, terminal, and production
for a reduction. Bisect prefixes of the enabled occurrences to find a
single step at which that change appears. Keep the other decisions and
recheck the entire table. This search needs a passing and a failing
endpoint. It does not assume that adding more markers always fails.
See [the local ordering rule](../SYNTAX.md#greedy-and-lazy-quantifiers) and
[normalization replay](../verification/Grammar.md#normalization).

As an independent check, enumerate trees with one to four leaves. Use
`t` and `!t` as leaves, then combine every ordered pair of smaller trees
with `&`, with or without a leading `!`. The semantic action distinguishes
the atoms and grouping and ignores optional prefixes. For all 120 strings,
the multiset of successful values agreed with all 714 derivations in each
of four parsers (greedy and lazy, each with two table construction settings). Repeat with a second start symbol for `Sum` and with a common
start that also reaches an unsafe occurrence of the same optional. Across
1,920 parses, adding these rules preserved the expression order. Every
two-chunk split preserved each parser's own result order.
A proof relating the supplied LR contexts to the source grammar remains open.

**2027-01-02 · `5bee5d0b` · [Reduce action experiments](reduce-actions/README.md).** Tracking closure parameters fixed a false move in `x=Word { let id = |x: String| x; id($1) }`. Recognizing two length queries cut context allocation requests from 4,117 to 18 for all lazy splits of 512 characters. A by-value trait method or a block-local import can change what `len()` does. A probe that copied the entire action caused a compilation cycle when a parser called itself. Structural inference recovered 359 of 600 hidden result types, up from 138. Lean now rejects a missing read in both snapshots for simple actions. How far can the independent check extend without Rust macro expansion and name resolution?

## Maintaining this log

Add one row and a short entry when an investigation changes what someone should try next. Include the date, revision or PR, the smallest useful example, the decision and the evidence that could change it. Distinguish a design concern or estimate from a measured regression. Link to durable evidence and keep detailed procedures in the relevant guide.

When revisiting an idea, append a dated result under its existing heading and update the row. Keep the original counterexample so the next design can be tested against it.
