# Parser table certificates

Each complete emission records one `encoding` entry. The [Lean checker](RustyLR/Encoding.lean)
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

The [exporter](../rusty_lr_parser/src/grammar/emit/tables/certificate.rs)
captures DFS cells before rendering them as Rust. It obtains deterministic words
from the same [const functions](../rusty_lr_core/src/parser/table.rs) used by
the generated parser. Separate DFS rows preserve goto membership. In that mode
the direct interpreter reads a goto required by a reduction and decodes zero as
state zero without a push. When the interpreter shares storage with DFS, zero
must mean a miss, so the checker rejects a non-pushing goto to state zero.

Some wide deterministic tables use a separate displacement for each pair
of a production's left-hand side and its lookahead class. The generator
groups related predecessors and keeps state zero fixed. It compares the
storage for the displaced slots and the stored goto rows against the
ordinary column layout, keeping the original order on failure or a tie.
An omitted suffix of goto rows must be entirely empty.

The `byClass` recipe contains the stored row count and a sorted list of
keys and offsets. The checker derives the keys from *all* reductions. For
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
folds under their width bounds. It also proves that two logical conflicts
accepted for one DFS cell agree on shift preference. The remaining checks run
as executable Lean code.
Their scope ends before quoting Rust, padding fixed-capacity rule lists, compiling
the generated code and executing runtime lookups. They assume faithful snapshots
and valid optimized input states. A successful check alone cannot establish that
the optimization preserved the original grammar or that the generated parser
implements the lookup semantics. Generated source and runtime tests still cover
those boundaries.

## Mutation tests

After building the checker, run the [mutation tests](EncodingTests.lean) from
this directory on one or more emitted certificates.

```sh
lake env lean --run EncodingTests.lean /tmp/parser.json /tmp/sparse.json
```

Each file must contain exactly one valid encoding. The tests then change one
field at a time in memory, including conflict order, masks, keys and presence
flags, and require rejection. Optional layouts contribute mutations only when
present. Include sparse and conflicting grammars to exercise those paths.
