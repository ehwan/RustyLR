# Lean verification and certificates

With the Cargo feature `verification`, RustyLR exports snapshots of the transformations it actually performed. One native Lean executable checks them. A new grammar built through the CLI, derive macro or build script exercises the same checks. A grammar with only one parse still exercises every row of each recorded table.

## Build and replay

Install [elan](https://github.com/leanprover/elan) and use the [pinned toolchain](lean-toolchain). Run the following from the repository root. Rebuild with Lake after changing Lean sources.

```sh
(cd verification && lake build && lake env lean Audit.lean && lake env lean ChoiceTests.lean)
cargo build -p rustylr --features verification
mkdir -p target/certificates
grammar=example/calculator/src/parser.rustylr
out=target/certificates/calculator
target/debug/rustylr --emit-certificate "$out.json" "$grammar" "$out.rs"
verification/.lake/build/bin/rustylr-check "$out.json"
target/debug/rustylr --verify-certificate "$out.json" "$grammar" "$out.rs"
```

The generator looks for the executable in the checkout that built `rusty_lr_parser`. Set `RUSTYLR_CHECKER` to the absolute path of a compatible, trusted binary when using another checkout or a packaged generator. Ordinary builds need neither the executable nor Lean. Generator builds with `--all-features` include `verification` and require the checker. See the [Cargo feature instructions](../CONTRIBUTING.md#verify-lr-table-transformations).

* **Standalone replay** consumes one JSON document from a file or standard input. Success exits with code 0. A rejected witness exits with code 1. The file contains grammar facts, action text, type names, tables, row maps and encoding data. Treat it like source code. It is local build evidence and may change across revisions.
* **Replay against a grammar** uses the same generator revision, flags and input. The CLI regenerates and validates the evidence, compares the exact certificate bytes and checks the existing Rust file as with [`--check`](../rusty_lr_executable/README.md#check-a-generated-parser-in-ci). Neither file is rewritten. Use separate regular files for the grammar, certificate and Rust output. Export prepares both files before replacing either. The two renames are separate operations. Replay detects stale output after an interrupted update.
* **Automatic verification** runs at grammar optimization, table construction and emission. Analysis can stop before emission. A complete emitted parser must pass full replay even when no file is requested. Internal fragments support earlier hooks and deliberate mutations. The ordinary file reader rejects fragments.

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

[Audit.lean](Audit.lean) checks named results for dependencies beyond Lean's standard propositional extensionality, choice and quotient axioms. Most other checks are executable Lean programs. File acceptance uses the compiled checker and its JSON decoder. Rust supplies the snapshots, symbol identities, helper signatures and action analysis. Standalone replay can establish consistency of this evidence only. A coherently substituted source and translation require an external reference, which the CLI supplies by rebuilding.

The trusted steps include parsing and typing the original grammar, LR and
LALR construction (including the supplied item sets and conflict resolution),
Rust emission, compilation and the runtime. The checker replays the recorded
rewrites and validates their guards. The [local theorems](Grammar.md#proof-boundary)
do not yet give language equivalence for the whole pipeline.
Arbitrary Rust callbacks and shared-state effects remain subject to the [action](../SYNTAX.md#reduce-actions) and [result-order](../RUNTIME.md#result-order) contracts.

## Development checks

```sh
cargo test -p rusty_lr_parser --features verification --lib
python3 -B verification/check.py target/debug/rustylr
```

[Corruption tests](check.py) exercise complete files, exchanged sections, missing fields and stale output. [Rust fixtures](../rusty_lr_parser/src/grammar/verification/tests.rs) test false witnesses and actual optimization progress. An identity transformation can preserve semantics while losing an optimization. Hand-edited layout fixtures check encoding alone because they deliberately break the translation history.

CI retains generated-byte comparisons, feature isolation, [differential execution](../scripts/grammar-diff/README.md), input partition tests, error recovery, allocator and compilation tests. These observe behavior outside the proved relations.
