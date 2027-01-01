# Lean verification and certificates

**Unreleased.** RustyLR can check each parser it generates against the actual grammar rewrites, table transformations and encoding. The native Lean checker sees every recorded row, even for a grammar with only one parse. Generated Rust contains neither the checker nor a certificate. Running a parser never requires Lean.

## Build and replay

The CLI and `build.rs` look for a separate, trusted `rustylr-check` executable on the build host. If it is missing, they warn and generate the parser without verification. If a checker is found but fails to run or rejects the evidence, generation fails before replacing the output. A successful ordinary build alone does not establish that verification ran.

| Entry point | When the checker runs |
| --- | --- |
| CLI generation, `--check` and `--locate` | Automatically when available. Pass `--require-verification` to fail on absence. |
| `--emit-certificate FILE` and `--verify-certificate FILE` | Always required. |
| `build.rs` | Automatically during generation. Use `Builder::new().require_verification(true)` for a required check. |
| `lr1!` and `lr1_with_diagnostics!` | Off by default even with all features. The [test suite](#development-checks) opts in explicitly. |
| `lr1_with_verification!` | Explicit opt-in for one macro. A missing checker produces a warning. |
| LSP and analysis without code generation | Never. No parser is emitted. |

Use a compatible checker built from the same revision. A prebuilt executable for your host needs no Lean installation. Set `RUSTYLR_CHECKER` to its absolute path, or put `rustylr-check` on `PATH`. An explicit setting overrides all other locations. A CLI or build script running inside the checkout that built the generator checks its local Lake output before `PATH`. Macro expansion runs in the compiler process. For macros or an external target directory, set `RUSTYLR_CHECKER` or use `PATH`. Only absolute `PATH` entries are searched. The host executable receives the grammar and Rust action text on standard input.

To build it yourself, install [elan](https://github.com/leanprover/elan) and use the [pinned toolchain](lean-toolchain). Run the following from the repository root. Rebuild with Lake after changing Lean sources.

```sh
(cd verification && lake build)
export RUSTYLR_CHECKER="$PWD/verification/.lake/build/bin/rustylr-check"
cargo build -p rustylr
mkdir -p target/certificates
grammar=example/calculator/src/parser.rustylr
out=target/certificates/calculator
target/debug/rustylr --require-verification "$grammar" "$out.rs"
target/debug/rustylr --emit-certificate "$out.json" "$grammar" "$out.rs"
"$RUSTYLR_CHECKER" "$out.json"
target/debug/rustylr --verify-certificate "$out.json" "$grammar" "$out.rs"
```

* **Standalone replay** consumes one JSON document from a file or standard input. Success exits with code 0. A rejected witness exits with code 1. The file contains grammar facts, action text, type names, tables, row maps and encoding data. Treat it like source code. It is local build evidence and may change across revisions.
* **Replay against a grammar** uses the same generator revision, flags and input. The CLI regenerates and validates the evidence, compares the exact certificate bytes and checks the existing Rust file as with [`--check`](../rusty_lr_executable/README.md#check-a-generated-parser-in-ci). Neither file is rewritten. Use separate regular files for the grammar, certificate and Rust output. Export prepares both files before replacing either. The two renames are separate operations. Replay detects stale output after an interrupted update.
* **Generation** sends one complete certificate to the checker, including when no file was requested. The CLI exports or compares the same bytes. The generator's own tests also use internal fragments to cover earlier stages and deliberate mutations. The ordinary file reader rejects fragments.

### Compile-time generation

Enable `build` on the `rusty_lr` build dependency for a [build script](../example/calculator/build.rs). A strict build can use the following call.

```rust
rusty_lr::build::Builder::new()
    .file("src/parser.rustylr")
    .require_verification(true)
    .build(&output);
```

To check one macro, enable `derive` and `verification` on the `rusty_lr` dependency and use the following form. The feature makes the macro available. Other invocations can share the same generator without recording snapshots or starting the checker.

```rust
rusty_lr::lr1_with_verification! {
    %tokentype char;
    %start S;
    S: 'x';
}
```

Cargo can reuse build-script output or a macro expansion after a change to the external checker alone. A cached macro expansion may not repeat a warning. For a fresh check, rerun the CLI or rebuild the consuming package. A build script can track the checker setting with `println!("cargo::rerun-if-env-changed=RUSTYLR_CHECKER");` alongside its grammar inputs.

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
When [lookahead merging](#lookahead-merging) saves states, an extra table
and a record of changed reductions describe the transformation.
Each stage checks its input against the preceding output. The final encoding
must use the checked rows and production metadata.

| Stage | Evidence and scope |
| --- | --- |
| [Value demand](RustyLR/Values.lean) | Start results, merge bodies, required actions, types, bindings and every retained computation's inputs. A backwards walk at each occurrence allows dropping unused pure helpers. The helper and reduction proofs preserve rejection and demanded results when input and effect summaries are sound and locations agree. |
| [Grammar rewrites](Grammar.md) | Replay terminal partitions, reachability, productivity, unit substitution and compaction. The unit proofs cover nested helper execution order for any interpreter. |
| [Normalization](Grammar.md#normalization) | Replay optional expansions, marker trials, reduction cycle checks and repetition rotations. Match the ordered productions and priorities supplied to the LR builder. |
| [Early LR states](Grammar.md#early-lr-states) | Recompute preferences and payload requirements. Check forced unit reductions, terminal folds, production usage and helper renumbering. |
| [LR tables](RustyLR/Tables.lean) | Expand chains into single shifts, check the root, reachable domain, coverage and successor maps. Minimization can identify equivalent rows. Pruning may omit unreachable input. Virtual starts cannot enter a compressed cursor. |
| [Lookahead merging](#lookahead-merging) | Check an optional extension of reduction masks, its exact quotient and the affected cells of the compressed table. |
| [Table encoding](Encoding.md) | Compare decoded actions, packing, ranks, folds, default masks and continuations. Field extraction and conflict preference have separate theorems. |
| [Counted repetitions](Encoding.md#counted-repetitions) | Replay bounded fields against the ordinary LR rows and check the compact actions, gotos, counter transitions and ordered values. |

`Tables.check_sound` states that successful replay gives logical tables that agree from the root along **every finite path**, including paths looping through a cycle. A path selects successor positions. At the endpoint both walks fail or both expose the same ordered row after renaming destinations. Observations include reductions, preferences, shift and goto labels, push flags, folds and multiplicities. The physical interpretation of a chain is part of the model.

## Lookahead merging

The optional `Merge` pass follows ordinary minimization and precedes chain compression. It starts from the LR table after conflict resolution. It preserves the existing alternatives, preferences, shifts, gotos and folds. A candidate may add a previously absent reduction only in a row with a single forced production. The generator splits incompatible groups and retries the remaining proposal as a whole. It compares final state counts and estimated action and goto storage with chain compression applied to both candidates.

[Lookahead.lean](RustyLR/Lookahead.lean) projects the proposed reduction masks onto the original predecessor graph. For every new cell it follows the forced reductions on the same terminal or EOF. It remembers the exposed caller after a pop, includes all possible earlier frames and checks closure under further reductions in the entire proposal. A reachable shift, missing goto, possible underflow, subsequent empty production or non-consuming unit cycle invalidates the proposal. The initial reduction may be empty. A long chain can depend on arbitrarily many **past** stack frames while requiring only the current lookahead.

`Lookahead.same_language` proves that a checked extension accepts exactly the same finite words for every start symbol in this syntax model. Each run starts in state zero and shifts a virtual start, the input and EOF. `same_runs` keeps the sequence of rule IDs before each shift and the final stack, including the effect of folded appends. `same_choices` preserves the ordered reduction list, including duplicates, at every cell that can reach a shift. The model uses original state IDs throughout.

`Lookahead.check_sound` also covers expected symbols. `same_plans` preserves whether a terminal can shift from the current stack. A failed reduction prefix can still expose a nonterminal goto. For each such report in the extended table, `same_reports` gives a prefix with the same reductions from the original stack on some original lookahead, and conversely. A different lookahead may witness a report only from the initial row of the query.

The ordinary table checker verifies the exact quotient of the extended model. Separate executable checks protect conflict previews and exclude semantic merges. The `guards` record lists changed cells in the original rows and their physical coordinates after both merge and chain compression. The generator runs its own checks even when the optional Lean checker is absent.

The generator partitions eager rows by their real terminal sets before refinement. This retains independent EOF-only gains, since EOF always uses planning. It permits wider real terminal sets only when conflict search or recovery already plans the entire token. For recovery this requires locations that exclude the compiled prefix. The checker independently requires a conflict or an error shift on both sides and reconstructs the changed cells even if the record claims both lists are empty. Rust checks driver eligibility and excludes a compiled prefix for such a table. No validation masks are emitted.

[Generated parser tests](../rusty_lr/tests/lookahead_merge.rs) cover rejection, result order, repeated answers, EOF, expected tokens and recovery. These tests exercise Rust execution outside the theorem. As elsewhere, actions on impossible paths may be skipped.

## Trust boundary

[Audit.lean](Audit.lean) checks named results for dependencies beyond Lean's standard propositional extensionality, choice and quotient axioms. Most other checks are executable Lean programs. File acceptance uses the compiled checker and its JSON decoder. Rust supplies the snapshots, symbol identities, helper signatures and action analysis. Standalone replay can establish consistency of this evidence only. A coherently substituted source and translation require an external reference, which the CLI supplies by rebuilding.

The trusted steps include parsing and typing the original grammar, LR
construction (including the supplied item sets and conflict resolution),
Rust emission, compilation and the runtime. The checker replays the recorded
rewrites and validates their guards. The [local theorems](Grammar.md#proof-boundary)
do not yet give language equivalence for the whole pipeline.
Arbitrary Rust callbacks and shared-state effects remain subject to the [action](../SYNTAX.md#reduce-actions) and [result-order](../RUNTIME.md#result-order) contracts.

## Development checks

```sh
(cd verification && lake env lean Audit.lean && lake env lean ChoiceTests.lean)
cargo test -p rusty_lr_parser --features verification-tests --lib
RUSTYLR_REQUIRE_MACRO_VERIFICATION=1 cargo check -p rusty_lr --features derive,verification --tests
python3 -B verification/check.py target/debug/rustylr
```

The explicit CI setting `RUSTYLR_REQUIRE_MACRO_VERIFICATION=1` compiles the `verification`-enabled proc macro with mandatory checking for all expansions, including existing `lr1!` fixtures. Set `RUSTYLR_CHECKER` first. Ordinary builds do not set this variable.

[Corruption tests](check.py) exercise complete files, exchanged sections, missing fields and stale output. [Rust fixtures](../rusty_lr_parser/src/grammar/verification/tests.rs) test false witnesses and actual optimization progress. An identity transformation can preserve semantics while losing an optimization. Hand-edited layout fixtures check encoding alone because they deliberately break the translation history.

CI retains generated-byte comparisons, feature isolation, [differential execution](../scripts/grammar-diff/README.md), input partition tests, error recovery, allocator and compilation tests. These observe behavior outside the proved relations.
