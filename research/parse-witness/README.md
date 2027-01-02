# Certifying one parse and enumerating results

**Design study at `54bbd14c`.** The [path replay probe](Replay.lean)
and proposals below record the initial design. Use the [verifier guide](../../verification/Paths.md)
for the implemented interface and its guarantees.

## What the consumer checks

The consumer supplies the expected generation evidence, start, input and
required claim. The producer supplies a witness. Keep the [version 4 generator
certificate](../../verification/README.md#what-the-verifier-proves) unchanged. Validate
it once and retain its decoded machine. Use generation or source-bound replay
to select the trusted build. A filename or a producer-supplied build ID cannot
establish that identity.

| Requested claim | Required evidence |
|---|---|
| One syntax path | A legal accepting occurrence in this decoded machine on the entire framed input |
| Two syntax paths | Two such occurrences on the same instance with a different slot at their first split |
| First or first k | The checked ordered search has exactly these first k occurrences in the requested domain |
| All | The prefix check plus exhaustion of every pending job, including EOF alternatives |
| A value | An independently checked relation between the path, inputs, locations and the supplied canonical result |

Syntax and semantic enumeration are different domains. A semantic prefix
needs evidence for every skipped syntactic success. An empty exhaustive
syntax result proves rejection. An empty prefix makes no such claim. Keep
the existing distinction between no answers and requesting zero from a
nonempty stream in [DFS.requested](../../verification/RustyLR/DFS.lean).
An invalid witness fails. A budget cutoff is inconclusive. An unsupported
claim fails closed without substituting a weaker one.

## The smallest useful witness

Start with complete `char` and `u8` input. Take the original scalars or
bytes from the consumer. Derive class IDs with [Classifier.Valid.word](../../verification/RustyLR/Classifier.lean)
and let [DFS.initial](../../verification/RustyLR/DFSTables.lean) insert the
virtual start and EOF. Later, custom tokens can supply pattern outcomes
in declaration order. This certifies the outcome stream only. Checking a
value also needs actual payloads and a specified location model, including
gaps, empty productions, zero-width tokens and EOF.

Proposed separate file for one path, with illustrative slot numbers:

```json
{"version":1,"claim":"syntax-path","start":0,"slots":[1,0]}
```

Compare the start and claim with the request. At each step compute
`DFS.order (DFS.moves t c)`. No action blocks the path. A single action
needs no evidence. For two or more, consume one zero-based slot from the
**full ordered cell** after policy and before viability filtering. Run
`DFS.transition` and reject a missing step. Only accept at the framed end
with a nonempty stack and no slots left. The verifier chooses its work
limit. Never treat running out of steps as a syntax failure.

The [probe](Replay.lean) proves `replay_sound` for a supplied machine and
configuration. It also checks a suffix with two copies of reduction 7 on
EOF. Slots 0 and 1 both erase to the same move sequence. Neither a rule ID
nor the erased trace identifies an occurrence. The probe uses `none` for
all unsuccessful checks. The public verifier must distinguish malformed
evidence from resource exhaustion.

```sh
cd verification
lake build RustyLR.Postorder
lake env lean ../research/parse-witness/Replay.lean
```

Next define an indexed version of `DFS.paths` over the original ordered
slots. Prove that erasing indices yields the existing list, that accepted
choice strings occur exactly once, and that replay accepts exactly those
strings with sufficient fuel. Link the theorem to
[Generator.validate_sound](../../verification/RustyLR/Generator.lean).
Two strings can prove multiple paths without proving different ASTs.
A claim about a particular conflict additionally checks the state,
lookahead and specified actions as in [Conflict](../../verification/RustyLR/Conflict.lean).

## Capturing choices during backtracking

Add an opt-in generated entry point such as `parse_with_witness(input)`
and a lazy `parse_all_with_witness(input)`. Return an ordinary Rust value
alongside an unchecked syntax witness. Only the independent verifier can
produce verified evidence. A standalone verifier should take the generator
certificate, expected start and input separately from the witness.

1. In the [planner](../../rusty_lr_core/src/parser/nondeterministic/plan.rs),
   attach the original slot to each candidate before relinking siblings.
   Keep the shift slot too. A conflict can become a singleton after pruning.
2. In [DFS](../../rusty_lr_core/src/parser/nondeterministic/dfs.rs), record
   committed choices through `pair_entry`, `compact_fork`, `enter_conflict`
   and pruned singletons. Include buffered replay and EOF. Preview and
   queries emit nothing. Initially use one instrumented interpreter and
   disable unsupported fast paths in this mode only.
3. Keep an append-only chain of (parent, slot) entries per live search.
   Save the parent cursor and remaining original slots at a checkpoint.
   On rejection discard the active cursor. On `resume_checkpoint` restore
   the saved prefix before appending the next slot. Do not key a choice
   by a recyclable node ID. Reclaim dead prefixes when no cursor uses them.
4. Freeze the current chain at `finish_branch`. The first answer may be
   computed before the iterator is returned. Further pulls resume the saved
   search. Dropping an iterator never drains it. No token or semantic value
   needs cloning for this witness. Allocation failure invalidates an
   unfinished request and cannot certify exhaustion.

For a path with F conflicts, store F indices plus framing. Verification
walks all of its moves and pays for lookups, stack updates and the cells
examined. A deterministic path can have an empty witness. Checking a
prefix can still require exponential search.

## Proving order and completion

Use an indexed version of [DFS.tick](../../verification/RustyLR/DFS.lean)
with a verifier-owned pending job list. Expand siblings in cell order,
resume the newest job first and stop at the requested answer. Initially
the verifier can recompute the search without pruning. Later accept a
skipped subtree only with a checked impossibility argument, such as
`prune_sound`. A producer's checkpoint dump cannot establish exhaustion.
For an incremental proof, reuse [Chunks.online](../../verification/RustyLR/Chunks.lean)
and finish only on explicit EOF. Caller-directed branch discards invalidate
an unrestricted prefix or exhaustion claim.

The [w! fixture](../../rusty_lr/tests/lookahead_merge.rs) tries A, B and C.
A rejects. B and C each return 7. A witness for B establishes a path.
Proving B first under a semantic specification needs A's rejection and B's
success. C is unnecessary until the next request. A full enumeration needs
both occurrences and an empty pending list. An unchecked report of A's
rejection would let the producer hide an earlier result.

## Relating optimized paths to trees

| Boundary | Check |
|---|---|
| Physical tables to decoded program | Reuse checked layout, chain offsets, progress and ordered DFS. Include original token identities behind merged classes. |
| Decoded program to ordered builder rows | Use [Route.Compiled](../../verification/RustyLR/Shortcut.lean) and [Trim](../../verification/RustyLR/Forks.lean). Check a proposed expansion of hidden forced reductions and folds, including the original slot at retained forks. Prove the indexed correspondence. |
| Builder rows to the transformed grammar | Use [Recognition.Valid](../../verification/RustyLR/Recognition.lean) and [Postorder](../../verification/RustyLR/Postorder.lean) on that exact raw execution, including the conflict vetoes. |
| Transformed grammar to the original typed grammar | Add a checked relation per rewrite. Restore production occurrences, unit children and helpers, erase internal preference markers, unwind list rotations in input order and restore discarded bindings and spans as needed. Check the resulting original policy path. |

Start the source-tree profile with a restricted grammar and an identity
map where it can be checked. Even `none` can perform mandatory rewrites.
For an unsupported pass, refuse that profile or regenerate and verify a
separate supported build before parsing. Never relabel a witness across
builds. [Acceptance equivalence](../../verification/Grammar.md#comparing-resolved-grammars)
does not transport a particular tree. [Uniqueness](../../verification/Uniqueness.md)
only transfers the zero-or-one case. A forward map proves one result. For
all ambiguous results across builds require a bijection of successful
occurrences preserving local preferences. Permutations are allowed only
among tied siblings under the applicable [result contract](../../RUNTIME.md#result-order).

## Rust actions and special paths

* **Opaque Rust** runs normally. Never replay a callback, infer success
  from a producer flag or claim that the Rust value follows from a syntax
  proof. External effects, mutable aliases and termination remain outside.
* **Checked output** uses a consumer-chosen relation over canonical data.
  For example, check an AST constructor, production occurrence and ordered
  children against the certified derivation. This validates the supplied
  output. A Rust-to-data conversion needs its own trust statement.
* **Checked action semantics** can begin with a total expression language
  for projections, constants, constructors, locations and explicit rejection.
  Interpret it in Lean over ordered children. An arbitrary Rust producer can
  supply candidate values for comparison. For semantic enumeration require
  a deterministic outcome for each relevant reduction, including rejected
  alternatives. Factor repeated pure rejections at a shared prefix. Keep
  [Values](../../verification/RustyLR/Values.lean) dependency and totality
  premises explicit. No proof here attests to which Rust instructions ran.
* Initially exclude recovery, semantic merges and counted drivers. A future
  recovery claim checks the gate over all current stacks, the nearest
  unwind, synthetic shift, retry or discard and locations with the
  [recovery model](../../verification/README.md#panic-recovery). Only
  `NoAction` qualifies. A merge requires an ordered graph of participating
  paths with the same eligible prefix and span and a checked merge operation.
  A counted driver needs a checked expansion to ordinary logical actions.

## Delivery and falsification

1. Check one path against a real v4 certificate. Mutate the start, input,
   slot bounds, EOF and trailing choices. A different legal path is valid
   for membership but must fail when a specific occurrence was requested.
2. Record choices lazily. Compare identical builds with empty chunks,
   pruned first choices, nested rejection, delayed shifts and duplicate EOF
   reductions. Assert no additional action calls after early drop.
3. Certify syntax prefixes and exhaustion. Delete, duplicate and reorder
   answers, omit a pending sibling and stop one step short.
4. Add tree expansion and checked semantic results. Swap operands of
   subtraction, change a zero-width span, forge a rejection and omit a
   hidden reduction. Require each affected claim to fail.
5. Extend only with separate checks for cross-build enumeration, recovery,
   merges and counted drivers. Preserve existing parser APIs by default.
