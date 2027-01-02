# Checking semantic stack bindings

**2027-01-01 · base `40b95f1a` · Generator test integration.** Exchanging
two generated reads can preserve the [grammar and value demand](../README.md#verifying-lr-table-transformations),
the LR rows and every Rust type. The generator now uses a shared plan for
tagged stack reads and writes. [Generator tests](../../verification/README.md#tagged-stack-plans)
submit this evidence separately from ordinary generator certificates.

## Reproduce

From the repository root, use Rust 1.101 and the [pinned Lean toolchain](../../verification/lean-toolchain).
Run the first command for the fixture alone, or the second to include the
corpus comparison on Linux with Bash and `sha256sum`.

```sh
bash research/semantic-stack/check.sh
bash research/semantic-stack/check.sh --corpus
```

The [script](check.sh) builds `RustyLR.Stack` and its dependencies, checks the
[axiom allowlist](../../verification/Audit.lean) for the main theorem, and
pipes one compiled parser's evidence to Lean. The script fails on any
unexpected acceptance, rejection or rejection reason. It keeps Cargo output
and optional corpus evidence under `target/semantic-stack`. Lake stores the
proof objects under `verification/.lake`. The
[generator tests](../../rusty_lr_parser/src/grammar/tests/codegen_and_optim.rs)
exercise boxed tokens, positional spans, aliases, symbols without a value,
split stacks and repeated emission. [Native verifier tests](../../rusty_lr_parser/src/grammar/verification/tests.rs)
corrupt plans for ordinary and rewritten lists.

```sh
CARGO_TARGET_DIR=target/semantic-stack CARGO_PROFILE_DEV_DEBUG=0 CARGO_INCREMENTAL=0 \
  cargo test -p rusty_lr_parser --lib --features certificate-data grammar::tests::codegen_and_optim
(cd verification && lake build rustylr-verify && lake env lean Audit.lean)
RUSTYLR_VERIFY="$PWD/verification/.lake/build/bin/rustylr-verify" \
  CARGO_TARGET_DIR=target/semantic-stack CARGO_PROFILE_DEV_DEBUG=0 CARGO_INCREMENTAL=0 \
  cargo test -p rusty_lr_parser --lib --features verification-tests tagged_stack_plan
```

## One plan for code and evidence

[`emit_stack_kind`](../../rusty_lr_parser/src/grammar/emit.rs) pairs each value
read or discard with the location of that RHS occurrence. The [plan](../../rusty_lr_parser/src/grammar/emit/stack.rs)
supplies the pop order, unit location handoff, slot reuse and conditional
result store to both the Rust emitter and an optional observer. Type keys
come from the actual variant chosen for a read or write.

With `certificate-data`, `Grammar::emit_compiletime_with_stack_plans()`
returns the parser tokens and a separate stack report in one traversal.
It reports eager custom reductions that move the payload out of the first
RHS slot and reuse that slot in the tagged layout. Rewritten lists carry
their physical accumulator keys.
The report omits aliases, inlined action chains and the column layout.
Ordinary emission skips stack serialization. Rule and RHS indices refer to the final
grammar. The fixture establishes their connection to the reference
grammar by comparing both snapshots.

## One production, three occurrences

In [pair.rustylr](pair.rustylr), `Pair: lhs=Atom sep=Skip rhs=Atom` reads
two values and three child locations. On `932` the numeric shifts replace
these reductions, listed in execution order.

| Source binding | Reference reductions | Optimized payload | Location |
| --- | --- | --- | --- |
| `lhs` | `Digit`, `Atom` | `'9'` | `2..3` |
| `sep` | `Digit`, `Atom`, `Skip` | `Empty` | `5..5` |
| `rhs` | `Digit`, `Atom` | `'2'` | `11..13` |

The reduction takes `rhs`, removes the empty slot and takes `lhs` while
reserving its slot for the result. The location stack still has all three
entries. On `9z2`, a custom unit needs the shifted `'z'` even though its
goto suppresses the result. The driver moves the only child span into
`location0` before calling the generated method.

## Proof and assumptions

[Stack.lean](../../verification/RustyLR/Stack.lean) proves `SemanticStack.reduction_sound` for any
accepted list of operations, child observations, caller stacks and fixed
action on the named inputs and parent location. Each payload can include an
arbitrary occurrence ID. Equal values, equal spans and shared enum variants
therefore do not justify exchanging slots.

* `route_sound` composes [unit forwarding and discard](../../verification/RustyLR/Shortcuts.lean)
  along a finite chain. Identity requires a live payload with the same
  storage type key and boxing. Discard leaves the span intact.
* `validate_sound` relates the top-first reads to the original bindings in
  source order. It accounts for the separate unit location path, the
  reserved empty slot and both caller tails.
* `stores_sound` uses [the existing observation](../../verification/RustyLR/Semantics.lean)
  of an action result. Success writes the checked tag or leaves an empty
  slot according to the goto. Rejection propagates even for a discarded result.
  This makes no claim about restoring a failed branch.

The theorem starts with the supplied occurrence names, types, unit steps
and read summaries. Both evaluations receive the same parent location.
Rust type compatibility, user effects, cloning, allocation and action
execution remain assumptions. The model does not derive LR control flow,
compute spans, or establish the semantics of DFS order, list folding,
split stacks or checkpoint restoration.

## Executable evidence

[build.rs](build.rs) obtains reference rows at `%optimize none` and optimized
rows at the default setting. It requires identical grammar snapshots apart
from terminal demand. It passes the emitter's original plans to Lean.
A separate `syn` decoder checks those plans against the outer statements of
`reduce_Pair_0` and `reduce_Digit_1`. It leaves the action initializer opaque.
Two more compiled methods exchange the binding declarations and a third
removes the guard on the result store.

[Replay.lean](Replay.lean) runs [Values.check](../../verification/RustyLR/Values.lean)
once. It uses [Early.finish](../../verification/RustyLR/Early.lean) to compare
the usage mask with the reductions in the supplied rows. Both live custom
productions must have a plan in production order, with each original RHS
index in pop order. The replay follows numeric and `'z'` paths from the
virtual start, traces units from the original caller and checks the actual
shift and goto flags. These are executable checks for this fixture. The
source summaries, dispatch, decoder and Rust lowering remain trusted.

All 19 original mutations failed at their intended checks. Three change
compiled Rust methods, seven flip individual table bits and nine change
the plans or unit paths. Adding a discard and clearing the matching push
bit agree locally. The parent still requires `rhs`, so extraction fails.
Six further mutations failed too. They remove or duplicate a plan, change
a production ID, swap or omit occurrence IDs, or hide a live production.

[Rust execution](src/main.rs) checked 12 successful complete inputs,
including a literal `'-'` separator, and the rejection of `9z2` with the
middle span at `7..7`. The literal separator only has runtime coverage.
Direct method calls preserved a caller frame under the children. With
`push=false`, the unguarded `Digit` method left `'z'` where the original
left `Empty`. Inspecting the slot catches this even if the parent ignores it.

| Method on the same three child frames | Difference | Child starts | Parent end |
| --- | ---: | --- | ---: |
| Original | 7 | 2, 5, 11 | 13 |
| Swap value declarations | −7 | 2, 5, 11 | 13 |
| Swap location declarations | 7 | 11, 5, 2 | 13 |
| Original with a deliberately wrong parent argument | 7 | 2, 5, 11 | 99 |

The last row is an out-of-scope control. The same accepted plan propagated
the caller's incorrect end. None of these injected errors was observed in
ordinary parsing.

## Corpus and output identity

The [comparison](examples/emission.rs) uses 34 repository grammars and
`pair.rustylr`, each at `balanced`, `none`, `speed` and `size` with the default
table layout. All 140 ordinary `emit_compiletime().to_string()` outputs
matched the unmodified generator at `40b95f1a` byte for byte. Collecting
plans left all 140 outputs identical too. This compares 11,740,803 bytes
of unformatted generated Rust. It does not compare compiler spans,
executables or CLI formatting.

The script prints the SHA-256 of the ordinary stream. For this corpus it
was `31cbc0d23b0fe082d038424436227bc90a7da930d7aa0c47a7f7138779366872`
both before and after. In sorted path order each record starts with the
relative path, mode and byte length separated by spaces, then a newline
and exactly those bytes. The pre-change run used the same inputs and
skipped the observer. The digest is a dated comparison point. Updating the
base from `89e5f49a` changed the output for [order](../../example/diagnostics/order.rustylr)
and [work-limits](../../example/diagnostics/work-limits.rustylr) in all
four modes. Both generators agreed when compared on the same base.

[Corpus.lean](Corpus.lean) checks the same report as the generator tests.
It replays all 140 collections, including empty ones, and deletes each
required entry in turn. The verifier rejected all **642 single omissions**
at the affected production. These counts include the same grammar in
different optimization modes.

| Mode | Grammars with plans | Ordinary storage | Private list storage | Required plans |
| --- | ---: | ---: | ---: | ---: |
| `balanced` | 17 | 199 | 15 | 214 |
| `none` | 0 | 0 | 0 | 0 |
| `speed` | 17 | 199 | 15 | 214 |
| `size` | 17 | 199 | 15 | 214 |

Three negative results changed the implementation.

* Initially 197 of 199 ordinary `balanced` entries passed. The AST grammar's
  rule 13 and the bootstrap grammar's rule 6 exposed different spacing
  between `>` and `,` in nested generic types. Evidence now uses the
  generator's [variant key](../../rusty_lr_parser/src/grammar/optimize/mod.rs),
  matching `Early.storage`. Reintroducing the unnormalized key failed.
* Removing the first [calculator](../../example/calculator/src/parser.rustylr)
  plan initially passed. Requiring plans for plain named inputs caught that
  deletion, but only covered 552 of 597 supplied plans. Deleting rule 13
  of the [AST grammar](../../benchmark/grammars/ast_lang.rustylr) still left
  nine acceptable entries. Requiring every eligible pattern consumer
  closed the remaining 45 gaps. Recording the physical layout separately
  also allowed checking 45 additional consumers of optimized lists.
* A valueless nonterminal `Marker` can share its name with a Rust constant.
  The read summary alone then suggested a stack read that the emitter never
  generated. The verifier now requires a stored type for a payload read
  and independently checks any use of `@Marker`.

## Integration decision

Use the [native verifier](../../verification/Main.lean) in generator tests.
Its internal fragment validates the final grammar, rows and stack report
together. The corpus check uses the same Lean function. Only the Pair
fixture independently follows the incoming unit paths and decodes actual
Rust declarations. Neither check evaluates Rust action bodies.

Keep stack plans in the test fragment. The corpus and the complete
verifier share the [generator header](../../verification/RustyLR/GeneratorHeader.lean)
so both readers accept the classifier evidence in version 4.
Before widening the guarantee,
connect alias assignments and helper inputs to their original occurrences,
relate the private accumulators to list values, and check the [runtime's
unit location handoff](../../rusty_lr_core/src/parser/nondeterministic/dfs.rs).
The incorrect parent in the direct call above shows why checking the
declarations alone cannot establish the driver's span.
