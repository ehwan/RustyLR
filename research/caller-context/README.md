# Caller-indexed LR rows

A caller number can recover all 480 expression rows in
[`large_dsl_sparse`](../../benchmark/grammars/large_dsl_sparse.rustylr). Keep
this as a **size experiment and a decoder for executor studies**. The four
timed grammars give no reason to enable this decoder by default. The
generator, runtime, stack and verification protocol are unchanged.

[Sharing identical rows](../README.md#sharing-identical-table-rows) previously
saved space at the cost of input-dependent slowdowns. This experiment also
admits unequal rows. It retains the exact destination, caller and lookahead
membership in each cell and tests the cost of keeping that information.

## What can share a row

Start with the last `encoding.source` of a verified version 4 certificate.
[Partition refinement](src/partition.rs) pins state zero and every compressed
chain. It preserves shift labels, goto labels, push bits, folds and ordered
reductions with their preferences. There is one relaxation. When all
reductions in a row are the same single rule, on ordinary terminals or EOF,
without a competing shift or preference, their keys can vary. Refine by
successor classes until stable.

For each candidate block, visit corresponding transitions in order.

- A fixed edge selects the same original destination in every row, including
  its particular caller in another block.
- A varying edge must be a bijection onto a block of equal size. Propagate
  the caller order along the bijection and its inverse. If any two paths
  disagree, even on a cycle, split the affected component into singletons.
  A partial or many-to-one varying map also invalidates its source component.
- [Packing](src/encode.rs) checks the proposal against every original cell.
  A varying reduction has a shared rule and a bit mask of the exact callers
  that have it. Zero bits are misses. Reuse equal masks across rules.

The DSL has 855 rows before the existing `Compress` pass. That pass leaves
838 physical states plus their chain offsets. One connected component has
20 blocks of 24 callers each. The remaining 358 states stay separate. Of 193
transition sites in the component, 154 are fixed and 39 carry the caller.
Ten `Expr` productions share the same 27 varying columns and 18 distinct
masks. Taking the union of the lookaheads would add **5,500 reductions**.
The 378 stored blocks still describe 855 logical positions.

## Interface for the executor study

[The Rust decoder](src/lib.rs) exposes the following contract. Addresses are
local to an image. Only use raw lookup functions with a valid address and a
key inside the corresponding alphabet.

| Operation | Meaning |
|---|---|
| `Source::from_certificate`, `Source::encode` | Read trusted input and build a state-indexed control plus a candidate. Keep the ordinary table if encoding or verification fails. |
| `address(q)`, `state(a)` | Convert between a final physical state and a 16-bit address. |
| `parts(a)`, `at(b, c)` | Split or construct an address using a zero-based block and a caller local to that block. |
| `cursor((q, off))`, `position((a, off))` | Convert both ways with checked offsets. The ordinary offset is zero. |
| `action_at(cursor, key)` | Return an optional shift with its next cursor and push flag, the fold triple, the entire ordered rule slice and the shift preference. Keep repeated rules. |
| `goto_at(cursor, nt)` | Return a cursor and push flag. The existing verifier requires a zero fold for gotos. |
| `action`, `goto` | Perform the same queries in original position coordinates. A missing key or invalid position returns `None`. |
| `action_word`, `goto_word`, `Sparse::resolved` | Resolve the ordinary cell only, with native addresses on both sides. A chain needs a separate step. `physical_word` translates a resolved destination back to the control's numbering. |

For mixed cells, [DFS order](../../verification/RustyLR/DFS.lean) places the
shift before the rule slice if `shift_first`, and after it otherwise. Pass the
push flag through even when it is false. It governs the semantic value and
does not decide whether to keep an LR state. The fold triple is
`[kind, rule, pop_extra]` in the [existing order](../../rusty_lr_core/src/parser/table.rs)
of packed tags 0–4, with zero for no fold, then `Init`, `AppendLoop`,
`AppendEmptyLoop` and `InitEmpty`.

To identify a pre-compression row `i`, read `(q, off) = Compress.image[i]`
and take its cursor. Invert the same pass map on `position(cursor)` to
recover `i`. The map is one-to-one for this pass. A chain step checks the
stored terminal and returns its push bit. An interior success increments
the offset in the same block. The last step selects a fixed address with
offset zero.
No non-head position has a goto. This recovers the rows immediately before
chain compression. Any earlier grammar transformation, merge, minimization
or pruning retains its own proof and numbering.

### Word format

Let `stride = 1 << block_bits`, the smallest power of two strictly above
the block count. The address is `c * stride + b + 1`. A zero edge is a miss.
A nonzero edge uses bits 0–13 for the address, bit 14 for carry and bit 15
for push. With carry, the stored address has caller zero. Copy the caller
bits from the source and clear bit 14. A fixed edge already contains its
next address. The inverse directory is `members[bases[b] + c]`. The control
uses `q + 1` in the same low field, so a non-pushing goto to state zero
remains distinguishable from a miss.

An action uses the low 16 bits for the edge and bits 16–30 for a detail
index. Detail zero has no fold, reduction or preference. Bit 31 replaces
the edge field with a mask index for a conditional reduction. Test the mask
before interpreting **any** low bits. A hit retains just the detail field.
Terminal keys are the ordinary classes followed by error, EOF and the
virtual starts in order. Goto keys are nonterminal numbers.

For example, DSL block 144 has stride 512. Its key 2 permits rule 65
only under mask `0x180` (callers 7 and 8). The same block's key 71 shifts
to block 7 with the caller preserved and push clear.

| State | Caller | Address | Key 2 | Key 71 |
|---:|---:|---:|---|---|
| 374 | 0 | 145 | Miss | Address 8, state 7 |
| 477 | 7 | 3,729 | Reduce by 65 | Address 3,592, state 83 |

Blocks larger than 32 callers stay separate. The experiment declines an
image if the state count or any packed address exceeds 16,383, if a key
width or the chain step count exceeds 65,535, or if the detail or mask
dictionary overflows. It also declines unsupported preference or fold
combinations. Keep the ordinary table when every block is a singleton, when
the savings cannot pay for the directory or when lookup latency matters.
No stack convention, frame elision, DFS transition or global layout policy
follows from this format.

## Evidence

The [independent Lean reader](Check.lean) runs the existing generator
validation on the original records. It reconstructs each state in order
from the packed data and checks the whole array, including absent cells.
It also reconstructs both dense arrays from the sorted sparse keys and
offsets. The Rust partition and representative rows are outside the proof.

- `Image.position` and `Image.address` prove both inverse laws.
  `Image.carried` proves that a successful `edge` decode with bit 14 set
  preserves the caller and push flag.
- `check_sound` relates the restored states to the validated payload with
  `DFS.Ordered`. `cells` yields the same logical action and goto arrays,
  fold dictionary and chain expansion. The proof does not verify compiled
  Rust or an executor. Rust compares every lookup separately, including
  binary search and intermediate chain positions.
- [Regression checks](check.py) recover all 855 original row IDs and reject
  31 damaged copies. These include the full DSL lookahead union, a caller
  permutation that still has a valid inverse, missing carry, a changed
  priority or rule order, push and fold changes, malformed chain interiors,
  invalid sparse keys and error, EOF and virtual-start changes.

## Storage

At the verified `c2ce86b5` base, the 43 tracked grammars gave 2,638 expanded
positions, 2,554 final states and 2,070 blocks. They exercised 116,580 action
and 125,615 goto cells. The [prepared C and Lua grammars](../../benchmark/real/README.md)
added 94,441 action and 85,735 goto cells. Only the following eight grammars
had any shared blocks.

| Grammar | Positions | States | Blocks | Dense bytes, control → shared | Sparse bytes, control → shared |
|---|---:|---:|---:|---:|---:|
| DSL | 855 | 838 | 378 | 373,202 → 169,006 | 77,662 → 35,726 |
| JSON benchmark | 127 | 120 | 106 | 26,716 → 24,528 | 9,370 → 9,562 |
| `calc_u8` | 29 | 29 | 25 | 2,214 → 2,136 | 1,734 → 1,744 |
| `calc_range_loc` | 30 | 30 | 26 | 2,304 → 2,232 | 1,806 → 1,822 |
| Calculator u8 example | 25 | 25 | 23 | 2,050 → 2,072 | 1,480 → 1,556 |
| C AST | 348 | 346 | 344 | 182,872 → 183,924 | 53,074 → 55,034 |
| C preprocessor | 264 | 262 | 176 | 84,346 → 58,930 | 34,286 → 28,054 |
| Lua | 817 | 817 | 316 | 294,198 → 119,798 | 112,880 → 47,176 |

Each column compares the same representation with and without factoring.
Dense storage uses four bytes per action, two per goto and omits a suffix
of empty goto rows. [Sparse storage](src/sparse.rs) uses sorted 16-bit keys,
the same nonzero words and 32-bit row offsets. Both charge element bytes
for the detail dictionary including padding, rule slices, step data and
one span boundary per row plus a sentinel. The shared layout also charges
both maps, block starts, masks and the block width. These are standalone
array budgets on x86-64. They exclude vector headers, spare capacity, allocator
overhead, general grammar metadata and executable code.

For example, the DSL control has 291,624 bytes of actions and 74,572 of
gotos. Factoring leaves 131,544 and 27,192. Its directory costs 4,184 bytes.
The certificate, generated Rust source and final binary have different sizes.
The unshared control also uses a detail dictionary even where production can
encode a reduction directly.

Six extra checks varied `--optimize` on the DSL and JSON. The DSL at
`none` had 954 states and 402 blocks. Both `speed` and `size` gave 838
states and 378 blocks, with the same 131 blocks containing gotos. Row
ordering left 132 and 376 stored dense goto rows respectively after
trimming the empty suffix. That changes the factored dense budget from
169,006 to 219,270 bytes while both sparse budgets remain 35,726 bytes.
These are budgets for the two experimental layouts. The generator chose
packed direct tables for `speed` and sparse flat tables for `size`.
JSON at `none` saved 230 sparse bytes, while at `speed` and `size` it grew
by 192 bytes.

## Lookup cost

[The example](examples/lookup/main.rs) uses 12 successful inputs from the
DSL, JSON and the two calculator benchmarks. It checks every direct cell
against the certificate for these four conflict-free parsers. A
[recording table provider](examples/lookup/trace.rs) uses the existing DFS
driver with direct, default and batch shortcuts disabled. It checks the
result against normal parsing and checks both the complete result list and
the probe sequence in exhaustive mode.

Of 335,686 action probes, 25,312 reach a shared block and 16,415 probe a
chain row. Of 197,007 goto probes, 26,252 reach a shared block. An ordinary
action probe on a chain is a miss. The separately forwarded chain step,
dispatch, rule access, stack operations and semantic actions are outside
timing. The trace is a mix of table requests from that instrumented driver.
It cannot predict end-to-end parser speed or peak stack depth.
The C and Lua results cover storage and equivalence only. A generated
executor could specialize the block width, which this decoder reads at
runtime.

Each run replays the same requests independently, then with an artificial
data dependency. In the latter, XOR with the preceding resolved word and
its 16-bit rotation recovers the next recorded argument. This serializes
lookups without implementing another executor. In `mapped` the input and
output use original state IDs. In `address` both use native addresses,
including the target of a fixed or carried shift or goto. All targeted
results are translated back and checked outside timing. The `direct`
column loads the generated raw arrays with their own tags. The `add`
column replaces lookup with addition. Both are references. All columns
include the loop and checksum. Short inputs repeat for at least 65,536
probes per sample, so these are hot-cache measurements.

The measured code is `5afdd44d`, built in release mode with Rust 1.101.0
on an AMD Ryzen 5 7500F under WSL x86-64, CPU 4. All 48 combinations of
input, operation and dependency slowed down at every offset.
Values below are geometric mean **control time / shared
time**, with each case weighted equally. Each control uses the matching
dense or sparse storage. The four operation rows combine all four layouts.

| Replay | Dense mapped | Dense address | Sparse mapped | Sparse address |
|---|---:|---:|---:|---:|
| Independent action | 0.382× | 0.754× | 0.638× | 0.874× |
| Independent goto | 0.146× | 0.460× | 0.454× | 0.727× |
| Dependent action | 0.446× | 0.853× | 0.716× | 0.939× |
| Dependent goto | 0.264× | 0.713× | 0.515× | 0.883× |
| Native layout only | 0.285× | 0.677× | 0.572× | 0.852× |
| All four layouts | 0.285× | 0.678× | 0.572× | 0.852× |
| DSL only, all layouts | 0.282× | 0.689× | 0.586× | 0.860× |

With packed addresses the largest dense slowdown was the independent goto
on JSON `keyword_heavy` (0.420×). The fastest sparse case was the dependent
action on JSON `medium_nested_api` (0.954×). Layout still mattered. The
independent sparse goto on JSON `whitespace_heavy` varied from 0.691× to
0.877× across offsets, with a combined ratio of 0.745×.

On DSL `sql_queries` in the unshifted layout, independent dense action
probes went from 0.52 to 0.68 ns and gotos from 0.37 to 0.78 ns. The
addition reference took 0.13 ns. User instructions per probe rose from
10.0 to 17.4 and from 11.5 to 19.3 respectively. Reconstructing state
numbers every time raised them to 32.5 and 50.0.

The first prototype (`f656904f`) stored a pair and returned a physical
state. Supplying a precomputed pair hid the cost of finding the next
address. Packing both ends into 16 bits fixed that measurement gap and
reduced the DSL directory from 5,858 to 4,184 bytes.

We also tried reserving the upper field zero for singletons. Encode a
shared caller as `c + 1` and bypass both tests on addresses below `stride`.
This Rust-only variant passed exhaustive comparison on the same 46 grammars.
Across four layouts the sparse address ratio improved to 0.930×, while the
dense address ratio fell to 0.634× (independent actions 0.428×). None of
its cases beat the ordinary control across the layout sweep. It also
excludes the last caller in a full address field. We dropped the variant.

## Reproduce

Run from the repository root on Linux with the repository Rust and Lean
toolchains, Python 3.10+, and Git. Use new output directories. The optional
`--real benchmark/real/sources` argument to the first command adds the
three grammars from [the real-language setup](../../benchmark/real/README.md#reproduce-a-run).
Add `--levels` for the six additional optimization settings.
For a mounted checkout whose Git metadata is on another host, supply
`--file-list FILE` containing that checkout's `git ls-files -- '*.rustylr'`
output.

```sh
python3 -B research/caller-context/check.py target/caller-corpus
export RUSTYLR_VERIFY="$PWD/verification/.lake/build/bin/rustylr-verify"
python3 -B research/caller-context/measure.py target/caller-corpus target/caller-times --counts
```

The first command builds the existing verifier, the additional checker,
the CLI and the Rust probe, runs the unit tests and writes certificates,
images, logs and `sizes.tsv`. Each tracked grammar uses its own settings.
Run the second command alone on Linux x86-64 with `cc`, Rust-aware `nm`
and rust-lld. Use `--cpu` to select an allowed logical CPU. The study used
Lean 4.37.1, serde 1.0.230 and serde_json 1.0.158. Save the generated
Cargo lockfile with raw results when comparing toolchains.

The [timing driver](measure.py) verifies that every replay symbol retains
its size and moves by exactly 0, 16, 32 or 48 bytes. It rotates the four
layouts across four rounds. Each process rotates eight alternatives,
reversing direction on successive rotations, with eight warmups and 48
timed samples. For each layout take the median log ratio of paired process
medians, then the geometric mean across layouts. See `addresses.tsv`,
`times-*.tsv`, `summary.tsv` and `means.tsv`. Optional `counts.tsv` uses the repository's
[hardware counter](../../benchmark/scripts/instructions.c) after timing.
For each DSL input and JSON `whitespace_heavy`, subtract totals for 50
replays from 350 and divide by 300 times the trace length. Repeat in reverse
order and take the median. A missing or multiplexed counter leaves timing
results usable.
