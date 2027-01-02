# Certifying at most one accepting path

**Research study · 2027-01-01 · `89e5f49a` through `c98c59b5`.** A checked certificate proves
that a start symbol and a complete word of terminal classes determine **at
most one** successful sequence of action occurrences in a fixed resolved
table. It covers all starts and words at once. A rejected word has zero
successes. Missing evidence, an unsupported table or any uncovered pair
gives **Unknown**.

The [earlier grammar verifier](../README.md#checking-ambiguity-certificates)
could accept a derivation discarded by precedence. Here the object of the
proof is the [generator's symbolic table](../../rusty_lr_parser/src/grammar/certificate.rs)
after priority resolution and the selected optimizations. Removing an action
through `%left` or `%dprec` matters. Suppressing a report with `%allow` does
not. The full replay uses the actual version 4 emission, checks the
optimization evidence and encoding, and proves uniqueness on the logical
expansion of that same final table. The [production verifier](../../verification/Uniqueness.md)
also compares two builds across grammar transformations.

The [merge example](merged.rustylr) needs this distinction. It is provably
unambiguous on the optimized table, yet **every three-list certificate
on those final rows fails**. Reconstructing the pre-merge states provides
the missing caller information. See [State transformations](#state-transformations).

## Reproduce

Use Linux or WSL, Python 3.10+, Cargo with Rust 1.101 and elan with the
[repository toolchain](../../verification/lean-toolchain). From the repository root run

```sh
python3 -B research/unambiguity/check.py
```

The [driver](check.py) builds a standalone [extractor](tables.rs) and
`Main:olean` in the verification package. It compiles the local fixture
actions into one Rust test binary, so use trusted fixtures. It runs the
repository verifier via `RUSTYLR_VERIFY` or a Lean wrapper, compares fresh rows with and without the
verification hooks, then checks the additional proofs. No CLI build,
installed verifier binary or bootstrap run is required.

To replay the saved cases after the check, run

```sh
cd research/unambiguity
export ELAN_TOOLCHAIN="$(tr -d '\r\n' < ../../verification/lean-toolchain)"
export LEAN_PATH="target:../../verification/.lake/build/lib/lean"
lean --run Replay.lean replay < target/nested.replay.jsonl
SUFFIX_REPLAY=target/optimized.replay.jsonl lean Versioned.lean
SUFFIX_REPLAY=target/merged.replay.jsonl lean Versioned.lean
lean Optimized.lean
```

To extract a fresh complete envelope and generate a candidate in that
directory, use the wrapper written by the driver. This also works with
explicit `%optimize speed;`, `%optimize balanced;`, `%optimize size;` or
`%optimize none;`. The extractor reads grammar files beginning with `%%`.

```sh
RUSTYLR_VERIFY="$PWD/target/verify" target/debug/suffix-tables --verified merged.rustylr > target/records.jsonl
SUFFIX_PROPOSE=target/records.jsonl lean Versioned.lean > target/candidate.jsonl
SUFFIX_REPLAY=target/candidate.jsonl lean Versioned.lean
```

[Versioned.lean](Versioned.lean) accepts one JSON value per line. The
proposal mode first tries the final table. If necessary and available, it
uses the input of the lookahead merge. Replay accepts either
`[records, certificate]` or `[records, {"beforeMerge": certificate}]`.
Only the second form requests transport. Neither path repairs the supplied
evidence. Check for `"status":"Certified"` on each replay result.

For a smaller table-only check, try existing diagnostics without executing
their actions.

```sh
fixtures=../../example/diagnostics
target/debug/suffix-tables "$fixtures/pruned.rustylr" "$fixtures/stack.rustylr" |
  lean --run Replay.lean propose |
  python3 -c 'import json, sys
for line in sys.stdin:
    r = json.loads(line)
    print(r["status"], r["forks"])'
```

[Pruned](../../example/diagnostics/pruned.rustylr) gave Certified.
[Stack](../../example/diagnostics/stack.rustylr) gave Unknown in this study's three-list verifier. Although
the two 129-symbol reductions expose the same caller, rows 6 and 23
both shift the first `t` into row 7. On reducing `Run` in row 19 the
abstraction has lost which goto must lead to `x` or `y`. The
[production verifier](../../verification/Uniqueness.md#how-the-verifier-works)
now certifies this case with a separate caller proof.

[Replay.lean](Replay.lean) reads one JSON value per line. `plain` and
`propose` take an `Encoding.Source` and search for evidence. `propose` also
tries the common-caller refinement. `replay` takes `[source, certificate]`
and never fills gaps. Read the `status` field on each line. Process success
alone means only that the batch ran. A returned candidate with `Unknown`
has no evidentiary value.

## Why the check is sufficient

[Suffix.lean](../../verification/RustyLR/Suffix.lean) numbers the shifts in each row and then the
individual entries of its reduction lists. A site is a row and a slot.
Two copies of one rule have distinct slots. The numbering serves as an
identity and makes no claim about DFS order. A run shifts one virtual start,
ordinary tokens and one final EOF. A reduction pops the actual production
width, follows the exposed goto and retains the lookahead.

If two successful paths differ, their first different slots share a row,
a stack, a held token and the entire remaining input. The certificate has
three finite lists. The verifier recomputes all obligations from the table.

* **`live`** contains every root site and is closed under abstract steps.
  For a nonempty reduction any row with the required goto can be the caller.
  An empty reduction uses the current row. Only actions retaining the held
  token can follow a reduction. Every concrete step is included. For each
  live cell all unordered pairs of distinct slots require evidence.
* **`apart`** separates successful suffixes independently of either stack.
  Treat reductions as epsilon edges and shifts as consuming edges in two
  finite automata. Advance a pending reduction on one side or synchronize
  two shifts and follow every common next token. Every successor pair must
  remain in `apart`, including a pair of identical slots after a rejoin.
  Joint EOF shifts are forbidden. Closure handles cycles without a lookahead
  bound. `disjoint` proves exclusion by induction on total path length.
* **`shared`** can use equality of the stacks below the two tops at the first
  split. Equal positive pop widths expose the same caller. Two empty pops
  also need the same top. For every possible common caller, all matching
  successors must be covered. Such paired reductions preserve equality below
  the new tops. A shift or an unmatched reduction requires `apart`, whose
  successors can never assume a common caller again.

`check_sound` follows equal choices until the first difference, where one of
the last two tests rules out joint success. It needs no termination premise
for unsuccessful branches. [Bridge.lean](Bridge.lean) proves `embeds` and
`unique_traces` for the existing [Lookahead.Run](../../verification/RustyLR/Lookahead.lean)
with `extended = true` and matching rows and production metadata, including
folds. Every such successful run maps to a slot path whose projection
recovers its reductions before each shift. Projecting to rule IDs alone
loses duplicate occurrences.

## State transformations

The study's [loader](Evidence.lean) checks the complete generator envelope
and expands its own `payload.source`. The theorem `certify_sound` proves
`Unique` for this expansion given the loaded input and a successful check
on either route below. The [production theorem](../../verification/RustyLR/Uniqueness.lean)
starts at the table before state pruning and uses the checked DFS route
through decoding. It also proves that the records passed validation.

**Check the final rows directly.** [Expanded.lean](Expanded.lean) uses
[`Tables.expand`](../../verification/RustyLR/Tables.lean) to give every
chain offset its own logical row and renumber all destinations. A shift
always advances one terminal. Normal shifts and fold initializers push a
state. An append drops the intervening separator frames and requires the
remaining top to equal the destination. The `push` bit describes value
storage. The product may forget the stack after a shift, but the concrete
run used in the proof enforces this stack operation.

**Recover caller information before a lookahead merge.** In
[merged](merged.rustylr), `A` and `B` both derive `pk`, `G` and `H` both
derive `uvw`, and `R` reads a nonempty string of binary digits. After
`pkuvw` and a digit, old rows 11 and 20 admit the base reduction on `x`
and `y` respectively. Merging them gives logical row 11, physical row 10
after compression. Both abstract runs can then take the `x` reduction,
choose the same caller and reach EOF. One caller is impossible for the
second stack.

* [Transport.lean](Transport.lean) proves that a checked row image maps
  accepted paths forward with their slot numbers intact. For fixed start
  and input, equal slot sequences determine the same original path. This
  works for partial pruning maps, many-to-one minimization and compression
  offsets. Conversely, `lift` reconstructs an old path for every new one
  when `rigid` holds. It requires unique preimages only at append destinations.
  `Alias.trap` shows a synthetic quotient that passes the row check but
  changes the append equality test.
* [Merge.lean](Merge.lean) uses the old states with the proposed lookaheads.
  It checks the composed merge and compression image against the expanded
  final rows, then lifts successful paths. It reconstructs predecessor
  edges and the reduction plan up to each shift. The existing
  [lookahead theorem](../../verification/RustyLR/Lookahead.lean) rules out
  a newly added reduction on a successful plan. Every remaining occurrence
  needs an original slot that maps to it. This preserves multiplicity even
  when adding a cell changes slot numbering. A certificate on the actual
  merge input now suffices for uniqueness of the final table.

In [Optimized.lean](Optimized.lean), `CheckedMerge.no_direct` proves that
**no** three-list certificate on this final table can satisfy `check`.
`CheckedMerge.unique` uses nine pairs on the merge input to prove the
same table has at most one accepting path on every input. The kernel
checks the candidate expansion, composed image, coverage, and closure of
the newly enabled reductions. For this instance the immediate successors
already form a closed set. Its list representation has the same membership
as the verifier's hash set. The separate version 4 replay also validates
the other generator records.

## Proofs and controls

[Examples.lean](Examples.lean) contains concrete kernel checks and an axiom
audit. For [nested](nested.rustylr), the fork in row 3 on `b` has the two
reductions `A → p` and `B → p`. Five product pairs suffice. Their successful
suffixes fit inside the disjoint regular languages `b+ x EOF` and `b+ y EOF`.
For each positive depth n, both `aⁿ p bⁿ x` and `aⁿ p bⁿ y` succeed. Their
shifts through `p` agree. `Nested.no_fixed` uses depth k+1 to defeat every
predictor using the full history and the next k tokens, counting the held
token. These proofs cover both choices of real-token payload storage.
The driver compares the two instances with all four optimization levels.

For the two starts in [optimized](optimized.rustylr), `Optimized.unique`
checks the actual compressed table. `Optimized.folded` constructs a success
for `fe` followed by any number of `,e` pairs and a semicolon. Replacing
the last `y` of the second chain with `x` creates two paths for `pkuvx`.
`Optimized.impossible` excludes every direct certificate on that mutation.

`Hidden.two` constructs two accepting slot paths for `p` in the
[hidden EOF conflict](hidden.rustylr) and in a mutation with the same
production ID twice. `Hidden.impossible` rules out **every** certificate for
both tables. Elsewhere an `Unknown` result alone never establishes ambiguity.

For [balance](balance.rustylr) the grammar gives the disjoint suffix families
`aⁿ bⁿ` and `aⁿ bᵐ` with m > n ≥ 1. A DFA separating them must distinguish
every pair `aⁱ`, `aʲ` for 1 ≤ i < j because appending `bʲ` and EOF requires
opposite answers. `no_finite_separator` formalizes this finite-state obstruction.
Deriving the two families from the grammar is a separate paper argument.

The following are **experimental controls**. The Rust checks compare sorted
`parse_all()` results including duplicates and use `parse()` for rejection.

* The generated-parser tests cover 54 study fixtures and the four modes
  of the [combined example](../../verification/examples/unique.rustylr).
  The latter exercise all starts, both suffixes and recursive lists up to
  depth 2048. These finite runs are separate from the all-input theorem.
  Direct replay certified 29 of 54
  cases and the separate literal nested witness. All 844 negative replays
  returned Unknown, including 795 single-entry deletions.
* Of 28 complete version 4 envelopes, 22 were certified, including two
  `none` controls. The three optimized merge cases and a variant with a
  separator fold needed the earlier proof. Adding `B H R 'x'` left two
  successes on `pkuvw0x` and yielded Unknown. All 55 negative controls
  failed, including 35 deletions from the earlier proof, stale state IDs,
  damaged pass maps, a missing guard and a changed packed step.

| Fixture | Level | Table passes in order | Fork and evidence |
| --- | --- | --- | --- |
| [Two starts](optimized.rustylr) | `none` | Prune 41 → 41 | Row 30, rules 10 and 11 |
| Two starts | `balanced`, `speed`, `size` | Prune 38 → 35, Minimize → 33, Merge → 32, Compress → 26 | Physical 21, logical 23, rules 8 and 9, four pairs |
| [Merged callers](merged.rustylr) | `none` | Prune 26 → 26 | Direct proof |
| Merged callers | `balanced`, `speed`, `size` | Prune 23 → 23, Minimize → 23, Merge → 22, Compress → 20 | Nine pairs before Merge |

The initial tables can differ because the optimized grammar and production
numbers already changed. No proof uses a row index copied from `none`.

| Case | Observation |
| --- | --- |
| [Three choices](../../example/diagnostics/grouped.rustylr) and nine hidden choices | All 3 and all 36 pairs were required. Overlap in just the last of 36 made the verdict Unknown. |
| [Callers](callers.rustylr) | After `lp` and `rp`, the same suffix `bx` selects opposite reductions. Independent callers gave Unknown. Sharing the exposed caller certified both this grammar and a version with two consecutive reductions. |
| [Unreachable](unreachable.rustylr) | Removing the only `Low` reduction left a reported EOF conflict outside the closed live set. Restoring it gave two successes on `pxq`. |
| Empty input, two starts and shift/reduce | Two empty derivations, an ambiguity confined to the second start and the overlapping shift/reduce pair all prevented certification. |
| Precedence and Rust actions | `9-3-2` gave 4 and 8, then only 4 with `%left`. The hidden EOF table gave two 7s. Rejecting one branch in Rust left one 7 and the identical syntax table. |

## Integration decision

**Merge candidate for explicit static checks.** The implementation now
lives under [verification](../../verification/Uniqueness.md). A
[paired check](../../verification/RustyLR/Suffix/Transfer.lean) proves
that each successful optimized path has an unoptimized witness on the
same input. Distinct successes have distinct witnesses. The argument
compares stack transitions across both grammar and table transformations.
It can handle renumbered rules, different path lengths and arbitrarily
many pending reductions in a rotated list. The [combined example](../../verification/examples/unique.rustylr)
also exercises an item that recursively calls itself. The native verifier
certified the three optimized levels from the same `none` proof.
Combined with the shared policy theorem, [`PairCertified.sameCount`](../../verification/RustyLR/Uniqueness.lean)
proves that the eventual number of decoded successes is identical at both
levels and bounded by one for every start and original token stream.
With the version 4 classifier proof, `PairCertified.sameInputCount`
applies the result to bytes, Unicode scalars and ordered pattern outcomes
even when the terminal classes differ.

**The implication without a check failed on `89e5f49a`.**
[Productivity pruning](../../verification/Uniqueness.md#why-grammar-optimization-needs-verification)
could remove the winning action. Both a winning reduction (`%dprec`)
and a winning shift (`%right`) gave zero results for `pt` at `none`
and two at the other three levels. All four levels accepted `z` once.
Main already retained priority contexts during pruning at `87e498d0`.
The [Rust tests](../../rusty_lr/tests/integration/contracts.rs) now
require rejection of `pt` and `pu` (distinct lookaheads in the combined
fixture) and one success for `z` across all levels. The
[kernel proof](../../verification/UniquenessTests.lean) rules out
preservation on the former reduction example for every refinement graph.
The retained priority contexts can increase table size.

**Tracking the caller across shifts.** In `after_shift` in
[check.py](check.py), swapping `'a' C` for
`C 'a'` in the two-step caller example moves a shift between reductions.
All four words still have one success, but the three-list verifier loses the common
ancestor. Simply keeping the shared assumption is unsound. In `diverged`,
`S → A U | B V` with both A and B deriving `p` and both U and V deriving `b`,
the final reductions expose different callers. Forcing one caller would miss
two real successes on `pb`. The [paired caller proof](../../verification/RustyLR/Suffix/Callers.lean)
records exactly which frames must be popped before the shared ancestor
is exposed again. It certifies `after_shift` with five entries and at
most one frame pair. Unequal pop widths, distinct callers and two empty
reductions all have negative controls with two successes on `pb`.

**Nested optimizations.** A folded repetition inside a rotated item
initially yielded two direct proofs but no transfer. The
[rotation proof](../../verification/RustyLR/Suffix/Rotation.lean) now
checks nested returns, including recursive list calls. An assumption
about a repeated pair of entries can be used only after an actual parser
step. A separate check covers appends to an already left-recursive list
inside the item. The [tests](../../verification/uniqueness.py) include
four distinct nested repetitions, a real choice inside an item, and an
overlap that must fail.

**Further research.** A surviving nonterminal may lose just one competing
use. In the [context-dependent pruning example](../../verification/Uniqueness.md#boundaries)
the old choice labels still count that use. Each table has a direct
proof but the transfer stays inconclusive. A transfer request must never
fall back to comparing two independent uniqueness verdicts.

The list-based search can visit quadratically many pairs in the number of
action slots and repeatedly scans rows. Before enabling checks by default,
index transitions and refine the caller approximation. The [proof boundary](../../verification/Uniqueness.md#boundaries)
leaves recovery, the Rust driver and user callbacks outside this guarantee.
No diagnostic suppression or DFS ordering policy changes.
