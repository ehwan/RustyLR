# Lean verification and certificates

This standalone checker consumes a JSON document from a file or standard
input. Install [elan](https://github.com/leanprover/elan) and run these
commands from the repository root with the [pinned toolchain](lean-toolchain).

```sh
(cd verification && lake build && lake env lean Audit.lean && lake env lean ChoiceTests.lean)
verification/.lake/build/bin/rustylr-check /path/to/certificate.json
```

A valid document yields exit code 0. A failed check returns 1. The Rust
producer is a separate integration. Building this checker is independent
of the normal Cargo build and does not affect generated parser APIs.
The checker alone cannot authenticate the source of a certificate.

## Shared semantics

[Semantics.lean](RustyLR/Semantics.lean) defines one attributed derivation with
ordered children. Each production selects a deterministic action on child
values, their locations and the reduction location. A failed child propagates
its error even when the parent discards its value. A token contributes a span
regardless of width. Only an empty yield gets its position from the preceding
token. Location joins must be associative up to the user's notion of equality.
The value checker specializes its action theorem to this reduction operation.

The derivation relation describes complete candidates before conflict policy.
Existence alone loses multiplicity. For already ranked lists of successes,
`Equivalent` requires exact order within a fixed parser and permits permutations
within ties across translations. `fixed_order` and `same_results` lift those
conditions to the whole sequence and multiset, respectively. Relating actual
DFS results to those lists, including recovery and merge groups, is a
separate obligation.

## What is checked

[Main.lean](Main.lean) accepts generator certificates at version 2. The generator records the emitted
grammar and the production usage mask. All builds include normalization,
early LR states, pruning and encoding. Optimized builds also include the
grammar trace between two value passes, minimization and chain compression.
Each stage checks its input against the preceding output. The final encoding
must use the checked rows and production metadata.

| Stage | Evidence and scope |
| --- | --- |
| [Value demand](RustyLR/Values.lean) | Start results, merge bodies, required actions, types, bindings and every retained computation's inputs. A backwards walk at each occurrence allows dropping unused pure helpers. The helper and reduction proofs preserve rejection and demanded results when input and effect summaries are sound and locations agree. |
| [Grammar rewrites](Grammar.md) | Replay terminal partitions, reachability, productivity, unit substitution and compaction. The unit proofs cover nested helper execution order for any interpreter. |
| [Normalization](Grammar.md#normalization) | Replay optional expansions, marker trials, reduction cycle checks and repetition rotations. Match the ordered productions and priorities supplied to the LR builder. |
| [Early LR states](Grammar.md#early-lr-states) | Recompute preferences and payload requirements. Check forced unit reductions, terminal folds, production usage and helper renumbering. |
| [LR and LALR tables](RustyLR/Tables.lean) | Expand chains into single shifts, check the root, reachable domain, coverage and successor maps. Only minimization may identify rows. Pruning may omit unreachable input. Virtual starts cannot enter a compressed cursor. |
| [Table encoding](Encoding.md) | Compare decoded actions, packing, ranks, folds, default masks and continuations. Field extraction and conflict preference have separate theorems. |

`Tables.check_sound` states that successful replay gives logical tables that agree from the root along **every finite path**, including paths looping through a cycle. A path selects successor positions. At the endpoint both walks fail or both expose the same ordered row after renaming destinations. Observations include reductions, preferences, shift and goto labels, push flags, folds and multiplicities. The physical interpretation of a chain is part of the model.

## Trust boundary

[Audit.lean](Audit.lean) checks named results for dependencies beyond Lean's standard propositional extensionality, choice and quotient axioms. Most other checks are executable Lean programs. File acceptance uses the compiled checker and its JSON decoder. Rust supplies the snapshots, symbol identities, helper signatures and action analysis. Standalone replay can establish consistency of this evidence only. A coherently substituted source and translation require an external reference.

The trusted steps include parsing and typing the original grammar, LR and
LALR construction (including the supplied item sets and conflict resolution),
Rust emission, compilation and the runtime. The checker replays the recorded
rewrites and validates their guards. The [local theorems](Grammar.md#proof-boundary)
do not yet give language equivalence for the whole pipeline.
Arbitrary Rust callbacks and shared-state effects remain subject to the [action](../SYNTAX.md#reduce-actions) and [result-order](../RUNTIME.md#result-order) contracts.
