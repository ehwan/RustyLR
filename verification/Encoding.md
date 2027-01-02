# Parser table certificates

Each complete emission records one `encoding` entry. The [Lean verifier](RustyLR/Encoding.lean)
takes the optimized logical states and productions as its reference. It assigns
terminal discriminants, combines shifts and reductions in key order, and checks
the physical representations selected for this grammar.

| Representation | Properties checked |
| --- | --- |
| Common metadata | Production names and lengths, dimensions, compressed chain targets, terminals and push bits |
| DFS rows | Fixed stride, trimmed dense or sparse spans, occupied slots and holes, sorted keys, optional rank bytes including misses, fold references, reduction order and shift preference |
| Deterministic interpreter | Every nonzero action and goto word, packed folds and field bounds. An omitted word represents zero. Conflicts must route back to DFS. |
| Default reductions | A single forced rule and the exact terminal mask, including exclusions |
| Batch continuations | Column offsets and source indices. Every displaced slot in use preserves its goto destination and push bit. Class-specific slots also preserve the lookahead. |
| Repeated scanner shifts | Every state and class in the reported block shifts to the computed destination with no payload, fold or chain. |
| [Counted repetitions](#counted-repetitions) | Ordinary packed words, compact actions and gotos, transitions on each input class and the synthesized value at each exit |

The [exporter](../rusty_lr_parser/src/grammar/emit/tables/certificate.rs)
captures DFS cells before rendering them as Rust. It obtains deterministic words
from the same [const functions](../rusty_lr_core/src/parser/table.rs) used by
the generated parser. Separate DFS rows preserve goto membership. In that mode
the direct interpreter reads a goto required by a reduction and decodes zero as
state zero without a push. When the interpreter shares storage with DFS, zero
must mean a miss, so the verifier rejects a non-pushing goto to state zero.

Some wide deterministic tables use a separate displacement for each pair
of a production's left-hand side and its lookahead class. The generator
groups related predecessors and keeps state zero fixed. It compares the
storage for the displaced slots and the stored goto rows against the
ordinary column layout, keeping the original order on failure or a tie.
An omitted suffix of goto rows must be entirely empty.

The `byClass` recipe contains the stored row count and a sorted list of
keys and offsets. The verifier derives the keys from *all* reductions. For
each key it reconstructs the entire column of possible goto predecessors.
Two slots can overlap only on the same lookahead with identical goto words.
The generated const functions build each slot from the final goto and
the destination's action on that same lookahead. The batch reduction
uses 8 bits for the rule, 17 for the displacement, 6 for the length
and the high tag bit. Only a following nonempty reduction can pop
a pending goto without materializing it. The [generated parser tests](../benchmark/tests/lookahead_guards.rs)
compare every emitted continuation with the direct tables.

For a `shiftBlock` with first state `a`, first terminal class `b` and
width `m`, a shift from `q >= a` on `b <= k < b + m` goes to
`q - (q - a) % m + (k - b)`. The compiled scanner still pushes one
empty value and one state per such shift. The certificate checks the
formula on the final rows after any renumbering. Each row must have
exactly these shifts because the shared arm replaces all of them.

Lean proves the field extraction identities for targets, shifts, reductions and
folds under their width bounds. [DFS decoding](RustyLR/DFSTables.lean)
recovers the complete rule list and preference of a conflict, plus
shift destinations and folded append widths. The [ordered path
proof](README.md#ordered-syntax-paths) compares decoded choices with the
logical program. The two programs share verified goto and chain metadata.
Slot membership and row layout are executable Lean checks.
Their scope ends before quoting Rust, padding fixed-capacity rule lists, compiling
the generated code and executing runtime lookups. They assume faithful snapshots
and valid optimized input states. In a complete certificate the
[recognition proof](Grammar.md#syntax-recognition) connects this ordinary
program to the original grammar. Layout fragments alone carry no such
guarantee. Generated source and runtime tests cover the Rust implementation
of the lookup semantics.

## Counted repetitions

Use [a counted execution report](Paths.md#counted-repetitions) to expand
the runs on one input and check the complete path through the caller.

Consider a byte field `[b'0'-b'9']{2,128}` followed by `b';'`.
After one digit only another digit is possible. After two digits a semicolon
can also end the field. After 128 digits the next digit is an error at its
own input index. A check in the final action would be too late to enforce
these lookahead decisions.

The [generator](../rusty_lr_parser/src/grammar/emit/counted.rs) starts with
the same normalized grammar, resolved conflicts and optimized LR table as
ordinary emission. For each candidate entry it symbolically executes the
first shift and every subsequent prefix up to the upper bound. Reductions
must stay above the entry and may only discard data or construct an ordered
list from the tokens. Each lookahead must shift one more item, fail, or
return the field to its caller with the same lookahead still pending. All
allowed lengths must have the same continuation. A failed check or exhausted
analysis budget keeps the ordinary implementation.

The generated driver stores a single frame and uses the existing 16-bit
cursor as a count. Its open row loops on the item class. A separate row
exposes the smaller expected set below the minimum when necessary. At the
upper bound the driver installs the caller's exit row and clears the count.
An earlier delimiter uses the same actions as that exit. The zero-length
path, if present, keeps its original reductions. No per-length stack is
emitted.

An initial shift chain can be part of the field if every step matches the
same class and value policy. The generator checks each step of the chain.
For a discarded run, the parser can advance the counter in a local variable
and publish it at a delimiter, the upper bound or the end of a chunk.
For retained tokens the parser can keep one to three items inline while
the count is below the minimum. Every permitted return sees the completed
vector in the context allocator.

Two callers can share a reduction on a delimiter that only one caller
accepts. In that case a real token may complete the field and then fail in
the caller. The driver preserves the caller's expected set on this miss.
EOF uses the existing noncommitting lookahead planner. The
[integration tests](../rusty_lr/tests/counted_loop.rs) exercise both paths,
chunk boundaries, cloning, action rejection and repeated use of a field.

Selection currently targets small deterministic tables with automatic
layout, a single `u8` or `char` class per field, default locations and
short gaps between fields. A field can be inside a nested or separated
list. Its outer productions still run normally. Competing actions, recovery,
semantic merges, surviving shift chains, explicit layouts and insufficient
savings keep the ordinary parser. Specifying `%location` or `%moduleprefix`
also keeps the ordinary parser. A custom runtime module can supply a
`DefaultLocation` that needs a location stack. The generated compact table
checks at compile time that the resolved type is a no-op. For a selected field,
the generator emits the compact rows and their counter driver together.
The compact table retains the original production indices. All shift chains
in the ordinary table have been absorbed into the counter.

In a complete certificate, `packing = "counted"` requires one
`counted` record immediately before `encoding`. The latter still describes
the ordinary table and passes the usual packing checks. The
[counter verifier](RustyLR/Counted.lean) independently replays the original
actions with distinct token occurrence numbers,
checks the list at each return and reconstructs every compact cell.
Each exterior shift maps to the same logical target or a checked field. A deleted
goto must be private and unused by every surviving reduction. The verifier
also compares expected terminal classes after a failed lookahead has
triggered partial reductions.

At generation, `Counted.verifyRows_sound` gives a field's physical entry,
exit and phase obligations. The loop word names the open row. The batch
arm uses the count to choose the actual row before ordinary dispatch.
`Rows.enter` and `Rows.resume` prove the projected row and offset for a
single shift or any in-bounds batch of matching tokens. `Rows.tooShort`
covers premature delimiters. `Rows.handoff` equates every permitted
delimiter cell with the exit cell, and `Rows.failedReturn` proves that
a declared failed return with a zero action publishes the exit and clears
the offset. These are properties of the modeled dispatch. The diagnostics
proof concerns the next query at a failure, without assuming a subsequent
retry or any user repair.

`Counted.check_sound` proves by induction that, after the shared first shift,
every finite suffix of legal classes gives the same pending count or the
same stopping position, lookahead and return value. A miss returns no
value. A successful handoff includes the ordered token occurrences or the
empty semantic value. `stored_step` and `stored_exit` justify the delayed
list construction for every inline capacity. `skip_sound` covers a batch
of matching classes within the upper bound. `validate_sound` connects
the field theorem to the grammar and table in an accepted file. These results
use the checked model of the private region. Quoting Rust, executing user
actions, allocation behavior and runtime dispatch remain outside that proof.
The generator's checks always run when selecting a loop. Independent Lean
replay follows the [verification settings](README.md#build-and-replay).

## Mutation tests

After building the verifier, run the [mutation tests](EncodingTests.lean) from
this directory on one or more emitted certificates.

```sh
lake env lean --run EncodingTests.lean /tmp/parser.json /tmp/sparse.json
```

Each file must contain exactly one valid encoding. Local checks mutate every
occupied terminal and goto, including ordered reductions, preferences,
destinations and push bits. Whole-stream tests add, remove and reorder
packed entries. Separate layout mutations exercise masks, keys and
presence flags. Include sparse and conflicting grammars to exercise those
paths. The reported mutation count includes all three kinds of checks.
