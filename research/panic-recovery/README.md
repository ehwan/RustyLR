# Panic recovery across buffered input

**2027-01-01 · `40b95f1a` · Rust 1.101.0 and Lean 4.37.1 on WSL.** The
[Playground experiment](../README.md#playground-error-recovery) exposed an
extra answer from recovering too soon. Our first model at `89e5f49a`
compared logical LR plans and the first active Rust stack. The ordered DFS
work in #288 added a decoder, a checked predecessor graph and a proof of
the resume order. We reused those to examine the hidden alternatives and
compressed stacks. See the [proof boundary](../../verification/README.md#panic-recovery)
for the statements audited by Lean.

## Reproduce

Run from the repository root using the [pinned Lean toolchain](../../verification/lean-toolchain).

```sh
sh verification/recovery/verify.sh
(cd verification && lake env lean Audit.lean)
cargo test -p rusty_lr --features derive --test expected_tokens --test lookahead_merge --test chunks
cargo test -p rusty_lr_core --features builder,verification-tests --lib parser::nondeterministic::
```

The [script](../../verification/recovery/verify.sh) uses the supplied
`RUSTYLR_VERIFY` or interprets the local verifier. It removes the temporary
observations after each run. Set `CARGO_TARGET_DIR` to an absolute
path to share a build cache outside the default repository target directory.

The fixture build tracks the verifier file as well as its path. Tracking
only the environment variable let Cargo reuse a successful result after
we replaced the executable with one that rejected every input.

## Observations and counterexamples

[build.rs](../../verification/recovery/build.rs) verifies each complete
certificate and checks that its source matches the rows exported from the
same grammar that emitted the parser. Five certificates also exercised
the [ambiguity replay](../../verification/README.md#ambiguity-replay)
from #289 with 37 reported sites. [cases.rs](../../verification/recovery/cases.rs)
pins 46 named examples and enumerates every terminal class sequence of length
zero through four. Thirteen named examples are longer. Every two-piece cut uses
the original locations, including empty chunks. Rust compares ordered values
and surviving error spans. Selected failures have explicit expectations.
General split comparisons allow different diagnostics.

[Verify.lean](../../verification/recovery/Verify.lean) compares the suspended
and eager lists at every position, including the virtual start and EOF.
It checks the first surviving stack against `state_stack()` at initialization
and after each successful incremental feed. The Rust root already contains
the virtual shift target. The logical stack also stores its source state
zero. The ordinary-row fixtures also compare the logical plan interpreter
with the decoded DFS program. Each grammar has one start, no semantic
merges and no counted regions. Exactly the reductions of `Bad` reject.
The pure actions depend only on the selected route. In these examples a
surviving result exposes a recovery through its location. This convention
lets us compare each result's recovery flag with Rust.

The 13 grammars gave 11,388 inputs, 54,327 Rust splits and 40,603 active
stacks. Of the inputs, 18 succeeded ordinarily, 1,347 recovered and 10,023
failed. There were 87 inputs with multiple results. This sample heavily
favors invalid input.

| Fixture and input | Observation | What goes wrong |
|---|---|---|
| `survivor` · `aby` | Only B succeeds. | Recovering A immediately adds an answer. |
| `survivor` · `ab?y` | Two identical error spans `0..3`. | Combining equal stacks leaves one answer. |
| `survivor` · `abxy` | A recovers once at `y`. B failed earlier at `x`. | Adding B as a panic candidate gives two. Retrying B directly on `y` gives one ordinary answer, fooling a count-only comparison. |
| `mixed` · `aby`, `abxy` | A rejection on the current `y` blocks panic. A rejection on buffered `x` does not. | Filtering plans by action success before deciding eligibility recovers `aby` twice. |
| `nearest` · `pq;`, `pq!` | Reduce empty `Gap` after popping `q`. Retry `;` or discard `!` and fail at EOF. | Searching only for direct error shifts finds the outer `error '!'` and accepts `pq!`. |
| `reject` · `p;`, `q;x` | Reject during the error plan or retry. | Searching lower after rejection or absorbing a rejected retry admits a result. |
| `nested`, `selective` · `ab?;` | Two candidates with two error choices each give L, R, l, r. In the second grammar, a missing target and a rejecting choice still leave B and C. | Stopping at the first candidate loses live paths. |
| `nested` · `ab?xy`, `ab?xyx` | The R alternatives reject on buffered `x`. The two L alternatives recover again on `y`. Only the longer input succeeds, with L and l at `2..5`. | Counting the earlier rejections at `y` would block both survivors. |
| `end` · `a` | Fails at EOF. | Inserting `error` at EOF would complete the rule. |
| `optional`, `split` · `!;` | The lazy optional gives one recovery. An explicit empty `Take` before `!` gives two. | A separate decision duplicates the failed prefix. |
| `late` · `a`, `ab`, `ab;` | The first input gives L then R at EOF. On `b`, Bad rejects and the same token resumes A. B, C and the delayed shift S follow. All four recover at `;`. | Popping from the wrong end exchanges B and C. Releasing the pin when the last reduction is popped loses the saved shift. |
| `chain` · `pxxx?;;;` | After `pxxx` the same row occupies three frames, with live offset 2. Both branches have two plans on `error`, giving G, ?, G, ? at `0..5`. | Counting equal IDs once changes the pop distance. The deferred error shift must retain the span `0..4` before discarding `?`. |
| `fold` · `px,x,x,x,x,x,x,x?;` | A sparse append removes a separator on each repetition. Two stacks of three frames each recover with span `0..17`. | Pushing a fresh list frame changes the Rust stack and the nearest unwind distance. |

The `widened` grammar has a checked 15-to-14-state [lookahead merge](../../verification/README.md#lookahead-merging).
For this fixture the quotient is the emitted table. Translating every
stack frame through its state map gave the same trace as executing that
table. This comparison is experimental.
The extended row offers a reduction on the final `e` of `axxxe`, but its
caller cannot shift `e`. The parser unwinds three frames from the original
stack and retries `e` with span `1..4`. On `axxxd` a real plan exists and
`Bad` rejects it. As a negative control the probe adds an `e` shift after
`'a' Bad` in both sides of the witness. The row map still passes
`Lookahead.prepare`. Now the extended model loses the recovery on `axxxe`
and the closure check rejects the witness.

Each probe has 32 levels of search. With only one level on `axxxe`, the
original row proves a miss while the extended row runs out of fuel.
Treating a cutoff as a miss would hide the difference. With a cutoff after
the successful branch of `survivor/aby`, the first shift remains observable
but the complete result list is unavailable.

## Rust observations

The test-only [observer](../../rusty_lr_core/src/parser/nondeterministic/dfs/verification.rs)
captures input indices and candidate stacks at entry to
[`recover_terminal`](../../rusty_lr_core/src/parser/nondeterministic/dfs.rs).
The ordered logs were equal across all cuts. Counting each input once
gave 26,497 gate events, including recoveries that yielded no answer.
The verifier compares these events with the complete frontier at the
corresponding prefix. It reuses observations for equal sequences of
terminal classes within one fixture, with one-byte locations throughout.

On the unsplit run of every input the observer also reads the actual
checkpoint list immediately before and after each `resume_checkpoint`.
It follows the result iterator to exhaustion. Across 1,149 inputs that
resumed a checkpoint, 6,377 calls resumed an earlier token, 69 resumed the
current real token and one resumed a choice made at EOF. These 6,447
calls include choices created and consumed inside one feed, which token
boundaries alone cannot reveal. In 1,496 of 5,298 consecutive pairs
there was work left after the first call. In 40 pairs, more choices
appeared above that work before the next call.

Of 2,505 live error actions, 1,769 covered input and 736 represented
insertions. The generic hook preserves this distinction. The boundary
checks also compare concrete `Range<usize>` endpoints. In two extra Rust
checks, every token has span `0..0`. At `chain/pxxx?` the parked action
covers the unwound tokens. At `nested/ab?` it records an insertion.

At each of 7,533 distinct successful prefix boundaries, including the
empty prefix, the test reads the active segments, saved segments, pins,
buffer bounds and live classes. Three independent clones isolate the
following operations. The replay clone is needed only with live checkpoints.

| Operation | Observation |
| --- | --- |
| Drain `resume_checkpoint` without running actions | 2,124 entries, comprising 67 ordinary actions, 59 deferred error actions and 1,998 panic branches. Each entry records the remaining depth and pin count. |
| Repeatedly call `try_discard_branch` | 2,880 surviving alternatives in addition to the active stacks. Buffered execution can reject, miss or create further conflicts. |
| Call `find_panic_unwind_target` and `unwind_node_preserving_shared` | 12 misses and 7,521 hits. Among the hits, 274 retained a whole shared segment and 7 split a shared segment. The probe runs even if the next token would succeed. |

At `split/t&!`, recovery retains one frame in a pinned three-frame node.
[`split_shared`](../../rusty_lr_core/src/parser/nondeterministic/node.rs)
moves that prefix into a new parent. The old ID still names the suffix.
In all seven splits a freed child's ID was reused for the parent. The
verifier allows this reuse and reconstructs each parked path through the
new parent. The fixture also calls the Rust pool invariant checker.

The 26 negative checks in `corruptions` modify accepted observations or
their lookahead. Checking each path independently accepted two conflicting
views of one parent. Checking only the active cursor missed a damaged
parent cursor. Checking each pop independently allowed an omitted sibling
or an unfinished log. The current checks reject all of these, along with
a changed shift push bit, lost coverage, early release, lost duplicates,
an incorrect pop distance and a suppressed gate.

## Integration decision

Use the [proofs](../../verification/README.md#panic-recovery), the
[differential check](../../verification/recovery/verify.sh) and the
[focused Rust test](../../rusty_lr/tests/expected_tokens.rs) together.
The [existing DFS tests](../../verification/DFSTests.lean) also run the
additional graph check on their ten tables via [verify.py](../../verification/verify.py).
The generated certificate and production parser policy need no changes.

At `89e5f49a`, two temporary changes to [the driver](../../rusty_lr_core/src/parser/nondeterministic/dfs.rs)
each failed the Rust test. Ignoring `feedable_at_target` in `finish_feed` accepted
`abz` as `?`. Setting it on an earlier buffered rejection in
`replay_from_branch` rejected `abwy` at the final `y`. Separately, bypassing
[guard_recovery](../../rusty_lr_parser/src/grammar/normalize/choices/recovery.rs)
on the unchanged `optional` grammar produced two copies of `?@0..1`. All
three mutations were reverted. Keep the guard.

The refinement is conditional on a faithful observation and successful
checks. The log cannot reveal a whole unreported fork if no snapshot
records it. The Rust source, node allocation and ownership, private buffer
slots, arbitrary semantic effects and location arithmetic are still trusted.
An open question is how to preserve the relation across operations without
observing every boundary. Semantic merges need a separate relation since
they can intentionally combine alternatives.

The [result contract](../../RUNTIME.md#result-order) permits
different failure histories. A surviving `@error` in these examples cannot
justify retaining diagnostics from [discarded subtrees](../../SYNTAX.md#panic-mode-error-recovery).
