# Logical LR stack depth

**2027-01-01 · based on `40b95f1a` · Lean 4.37.1 · Rust 1.101 · WSL x86-64**

Use the [optional verifier](../../verification/README.md#optional-logical-stack-bound)
for complete certificates. This study compares its checked DFS ranking with
an independent [closure proof](Depth.lean) first tested on `89e5f49a`.

For one syntax path on a checked table, let `n` be the number of real input
tokens. Count state zero, the virtual start and the final EOF shift. The
independent prototype computes a grammar-dependent number `K` and proves
the following bound at **every finite prefix**, including a failed branch
or a partial reduction sequence before EOF.

```text
logical state depth ≤ 2 + (n + 1) × (K + 1)
```

When all enabled reductions have positive arity, `K = 0` suffices. A
reduction pops its arity and pushes one goto. A shift adds at most one
state. An append fold keeps a list frame and can pop separators.

## Where K comes from

Fix one pending lookahead. An empty reduction can add an edge from its
current state to the goto destination. Close this set under every enabled
reduction whose entire right-hand side can be popped along such edges.
Follow the predecessor graph back by the production length and add the
goto from each exposed base. Do this separately for each lookahead.

The proposed graph has a natural number at each vertex. `checks` repeats
the closure test and requires a strict decrease along each required edge.
It clips every rank at the claimed `K`. A missing edge or insufficient
decrease fails verification. Synthesis uses longest paths, but soundness
requires neither optimality nor a correct synthesis algorithm.

Suppose the starting depth for the pending token is at most `B`. The
suffix above `B` follows a decreasing path. Popping through it frees at
least one old slot for the goto. Popping only new frames uses the closure
check. Thus at most `K` extra frames survive simultaneously, however many
reductions execute. The shift adds at most one more and starts a new
phase. No comparison of ranks across different tokens is needed.

* `no_empty` proves that an empty graph suffices in the positive-arity case.
* `prefix_bound` gives `start.length + k × (K + 1)` after `k` shifts,
  with an additional `K` allowed while another lookahead is pending.
  `run_prefix` embeds [Lookahead.Run](../../verification/RustyLR/Lookahead.lean)
  with the current rows. The prefix relation also allows actual stack
  drops without requiring an independently supplied predecessor proof.
* `certify_sound` connects successful checking to the expanded table.
  `input_bound` starts at `[q, 0]` just after the virtual start. At most
  `n + 1` real or EOF shifts remain, including the pending token.
* `unbounded` constructs arbitrarily deep zero-shift prefixes in a synthetic
  empty self-loop. `rejects_loop` rules out **every** witness for that table.
  Executable tests also reject an omitted unit replacement, a reduced cap
  and erased ranks. A cycle requiring two different pending tokens passes.

The proof concerns the supplied [encoding](../../verification/Encoding.md).
The driver reads the last record of a v3 or v4 certificate, checks its encoding
and uses [Tables.expand](../../verification/RustyLR/Tables.lean) for chain
positions. The CLI and the integrated depth check both verify the complete
file, including any [ambiguity evidence](../../verification/README.md#ambiguity-replay).
The depth proof assumes faithful table extraction, production metadata
and the stated transition semantics. A missing goto has no successor.
Stack safety, progress, callbacks, panic recovery, semantic merging and
execution of the generated Rust are separate obligations. A unit cycle
can run forever at constant height. An unreachable growth cycle can
prevent certification because every row is checked.

## Evidence and counterexamples

[check.py](check.py) contains the grammars and expected bounds.
[probe.rs](probe.rs) samples generated contexts **between** input calls.
Rust's `state_stack()` omits state zero. Its sampled heights do not measure
intermediate reduction peaks.

| Case | Static K | Observation at this revision |
| --- | ---: | --- |
| Left and right recursive lists | 0 | After 32 `x` tokens the active stacks had 3 and 33 states. Both tables had six rows. |
| `S: 'x' S \| ;` | 1 | The pending EOF can add a frame, even on empty input. |
| `S: E 'x' S \| 'z'; E: ;` | 1 | The first and recursive rows enable the same empty reduction and goto. The following shift returns to the recursive row. |
| `S: P E F 'x' S \| 'z'; P: A B; A: ; B: ; E: ; F: ;` | 3 | Reducing `A B` to `P` leaves room for `E F`. Each `x` retains four states. After 32 the stack had 129. EOF failed there and adding `z` succeeded. |
| [No fixed lookahead](../../example/diagnostics/README.md#why-a-conflict-can-need-unbounded-lookahead) | 0 | Both endings of `3 aⁱ p dⁱ` succeeded for i = 1, 17 and 128. The CLI reports the repeatable conflict. |
| `'x'{128} ';'` | 0 | Eight physical rows expanded to 134. After 128 shifts the active stack had 129 states. |
| `$sep('x', ',') ';'` | 1 | The empty list and an append with a separator both succeeded. |
| Digit field `{2,128}` | 1 | The ordinary table has 48 rows. The [counted driver](../../verification/Encoding.md#counted-repetitions) used one field frame plus the virtual start after each digit and rejected digit 129 at index 128. |
| Two choices per item | 0 | At 12 tokens the active stack had 3 states and 11 checkpoints. Full enumeration yielded 4,096 results. |
| One fork before a left-recursive list | 0 | At 16 and 128 list items the active stack had 4 states and one checkpoint. The runtime debug field reported 16 and 128 buffered inputs. |

For `S: E 'x' S | 'z'; E: ;`, `check_two_frames` checks the generated
cells against the hypotheses of `two_frames`. This Lean theorem constructs
prefixes of depth `2 + 2m` after m repeated shifts. On `xᵐz` the input
length is only `m + 1`, ruling out `n + constant` even for one fixed grammar.

The digit bound applies to the ordinary logical table represented by
`encoding.source`. The counted region has its own projection and counter.
No theorem here relates its physical frame peak to the ordinary peak.
Likewise, a bound on one path gives no estimate of the number of saved
paths, replay storage, total work, semantic value sizes or allocated bytes.

## Cost and reachability

After DFS verification landed in `0f1fb1d2`, the verifier could reuse an
already validated ranking. [StackDepth.lean](../../verification/RustyLR/StackDepth.lean)
now contains the proof previously tested against a separate DFS build.
[The verifier guide](../../verification/README.md#optional-logical-stack-bound)
describes the command, budget and theorem scope.

For each surviving new edge from b to q, the top rank at q plus that
edge's weight is strictly less than the top rank at b. The inequalities
sum over a popped suffix. `Ranking.step` reestablishes the inequality
for the replacement using the decrease in the whole measure. Each base
was exposed by an actual empty reduction when the level first grew.
Thus a strictly decreasing sequence uses each eligible rank at most
once. This works with zero edge weights. Termination by itself gives
no such counting argument.

The integrated pass inspects the existing entries and their reduction
IDs once. It groups distinct ranks by lookahead, then visits the groups
to find the two maxima. With usual hash table costs the extra work is
linear in entries and action references. Temporary storage scales with
distinct (lookahead, rank) pairs. The default invocation skips the pass.

| Grammar | Largest top rank | Independent K | Integrated bound |
| --- | ---: | ---: | ---: |
| Empty binary tree of height 8 | 511 | 9 | 3 + 10n |
| Nested nullable prefix | 5 | 3 | 3 + 4n |
| Empty alternative on EOF alone | 1 | 1 | 4 + n |
| Digit field `{2,128}` | 7 | 1 | 3 + 8n |
| RustyLR's own grammar | 5 | 3 | 3 + 5n |

For `N0: ; Ni: N(i-1) N(i-1);` the reduction count doubles plus one
at each level. The largest top rank tracked this count at heights 2,
4, 6 and 8. The number of simultaneous marks grew by one per level.
On 30 of the 33 tables, the larger of the ordinary and EOF allowances
matched K. The inactive prefix below needed fewer marks. The digit field
and RustyLR grammar used more. Different paths through the digit field
can use different ranks without stacking those frames together. The
independent formula for RustyLR's own grammar is `6 + 4n`.

### Unreachable rows

With optimization disabled, append `A B C D 'x'` to each prefix below
as a second alternative of `S: 'x';`. All four nonterminals are empty.
The independent verifier visits every row. The integrated pass uses
`Ranking.active`, backed by the same predecessor graph as `Ranking.step`.

| Prefix | Inactive entries / total | Independent K | Integrated bound | Rate after removing error actions |
| --- | ---: | ---: | ---: | ---: |
| No second alternative | 0 / 4 | 0 | 3 + n | 1 |
| `Never` with only `Never: Never 'y';` | 9 / 13 | 4 | 3 + n | 1 |
| `'y'` | 0 / 11 | 4 | 3 + 5n | 5 |
| `error` | 0 / 11 | 4 | 3 + 5n | 1 |

A goto in a row does not establish that a reduction can push it. The
unproductive `Never` leaves 12 physical states versus five in the
baseline, with identical coefficients. The inactive entries still cost
a scan. [DFSTests.lean](../../verification/DFSTests.lean) also assigns a
large rank to an inactive row and checks a disconnected empty cycle.
Connecting the cycle must fail the existing progress check.

An ordinary input cannot supply the error class. The full predecessor
graph still admits its pushes, so an ordinary lookahead **after** that
shift can increase the reported rate. The last column is an experiment
in [Cost.lean](Cost.lean). It filters out the error class, recomputes
predecessors and checks the original weights with this new graph. It
reduced the per-token rate only for the error fixture among 33 tables.
The comparison leaves the transfer proof from the restricted table open.
Can the checked graph exclude more infeasible contexts at low cost?

### Timings

WSL Ubuntu 22.04 on an AMD Ryzen 5 7500F, one logical CPU, Lean 4.37.1
native objects built with `-O3`. Five warmups preceded 30 measurements.
The table gives median microseconds per call. The report column starts
with a checked ranking. The restricted experiment includes the extra
graph work. The progress column repeats synthesis and checking on the
same table for scale. These measurements exclude JSON, generator time,
and execution of a Rust parser.

| Table | Entries | Report µs | Restricted µs | Progress µs |
| --- | ---: | ---: | ---: | ---: |
| Calculator | 38 | 0.54 | 61 | 107 |
| JSON example | 614 | 17.05 | 926 | 1,913 |
| RustyLR grammar | 1,541 | 22.99 | 3,014 | 7,348 |
| Digit field | 65 | 1.81 | 619 | 904 |
| Inactive prefix | 13 | 0.26 | 3.93 | 5.34 |
| Error prefix | 11 | 0.60 | 3.78 | 19.86 |

The synthetic stress case supplies a checked chain of n different ranks
at one lookahead. A separate map lookup followed by insertion caused a
copy of the growing set on every update. At 4,096 entries the first
implementation took about 12 ms. Updating via `HashMap.alter` brought
this to 0.29–0.39 ms. In the corpus run, 64, 256, 1,024 and 4,096 active
entries took 4.8, 18.6, 72.3 and 291.1 µs. With no active entries
they took 1.1, 4.4, 16.4 and 64.4 µs.

A separate process test alternated the order of two runs on the same
file. Each invocation started the same native verifier from the mounted
Windows worktree, read the file and checked the complete evidence.
Deltas are computed within pairs. Times include process startup and
output. The middle half of the deltas spanned zero on all five inputs.

| Table | Ordinary median ms | Report median ms | Median paired delta ms | Paired Q1 to Q3 ms |
| --- | ---: | ---: | ---: | ---: |
| Calculator | 451.16 | 452.45 | 6.73 | −11.28 to 23.99 |
| JSON example | 549.19 | 538.14 | −11.30 | −30.00 to 4.30 |
| RustyLR grammar | 699.54 | 667.28 | −6.75 | −51.80 to 32.02 |
| Inactive prefix | 428.45 | 419.69 | −6.83 | −27.11 to 10.22 |
| Error prefix | 424.95 | 429.61 | −3.89 | −15.33 to 19.99 |

**Decision.** Keep the single pass optional. It needs no second graph,
certificate version or runtime change. Keep the independent closure
verifier for precision comparisons. A hard allocation limit or automatic
stack reservation would require a separate argument about representation,
sharing and the counted driver.

## Reproduce

Build the [matching CLI and verifier](../../verification/README.md#build-and-replay)
and set `RUSTYLR_VERIFY` as shown there. With Cargo dependencies cached,
run from the repository root.

```sh
python3 -B research/stack-depth/check.py target/debug/rustylr --corpus
```

Omit `--corpus` for the 19 focused fixtures. The extra 14 tables cover
the calculator, JSON, RustyLR and 11 benchmark grammars. The script checks
the integrated output, compares K, tries a rejected grammar and exercises
the generated Rust contexts. Add `--static-only` to skip compiling and
running those contexts. The generator and complete verifier require v4.
The independent encoding study can also read the original v3 files,
which have the same final encoding. For a previously verified file, use
`(cd verification && lake env lean --run ../research/stack-depth/Depth.lean /absolute/path/parser.json)`.

For the optional native cost comparison on Linux, reuse the verifier
objects and link the small driver against the pinned Lean libraries.
Choose an available CPU for `taskset`. Omit `--timings` to skip the
separate process measurements.

```sh
out="$PWD/target/stack-depth"
mkdir -p "$out"
(
  cd verification
  prefix=$(lean --print-prefix)
  lib="$prefix/lib/lean"
  lake env lean --root=../research/stack-depth -c "$out/Cost.c" ../research/stack-depth/Cost.lean
  cc -I"$prefix/include" -O3 -DNDEBUG -o "$out/cost" "$out/Cost.c" \
    .lake/build/ir/RustyLR/{Encoding,DFS,Progress,Chunks,Ranking,DFSTables,StackDepth}.c.o.export \
    -L"$lib" -Wl,-rpath,"$lib" -lleanshared -lleanshared_3 -lleanshared_2 -lleanshared_1 -lInit_shared -lm
)
taskset -c 2 python3 -B research/stack-depth/check.py target/debug/rustylr \
  --corpus --cost "$out/cost" --timings
```
