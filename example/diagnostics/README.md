# Reproducing GLR conflict diagnostics

From the repository root, run the same grammar through the macro, Cargo build script, executable and language server.

```sh
python3 example/diagnostics/reproduce.py
```

The script uses Python 3 and the local Rust workspace. It runs Cargo checks in temporary projects with only the relevant feature enabled (`derive` or `build`), puts their build cache in `target/diagnostics`, and prints the actual LSP diagnostics as JSON. The script preserves Rust declarations before `%%` and replaces the separator with the opening macro invocation so line numbers match the grammar.

To inspect a single interface, choose the filename without its extension and a mode.

```sh
python3 example/diagnostics/reproduce.py multiple --mode macro
python3 example/diagnostics/reproduce.py multiple --mode macro --per-group
python3 example/diagnostics/reproduce.py grouped --mode buildscript
python3 example/diagnostics/reproduce.py stack --mode cli
python3 example/diagnostics/reproduce.py recovery --mode lsp
```

To run the CLI directly and include LR backtraces, use the local generator.

```sh
cargo run -p rustylr -- --analyze example/diagnostics/multiple.rustylr
```

| Fixture | What to look for |
| --- | --- |
| [multiple](multiple.rustylr) | Four independent conflicts. The expression is ambiguous on `+`. The pair on `b` has `k <= 3`. No fixed lookahead works on `d`. The pair on `q` needs 65 tokens and reaches the 64-token search limit. |
| [contexts](contexts.rustylr) | The same reductions in different states produce a hint on `'b'` and a warning on `'c'`. |
| [targets](targets.rustylr) | One group spans two terminals. The suggested `%allow` hides the ambiguity on `'c'` and leaves a hint on `'b'`. |
| [grouped](grouped.rustylr) | Three reductions in one group. A/B have a different bound from A/C and B/C. |
| [lalr](lalr.rustylr) | LALR state merging introduces a conflict on `d` and `e`. Remove `%lalr;` to see it disappear. |
| [sampled](sampled.rustylr) | The fourth pair B/C is ambiguous on the input `ptqqqqqqqqy`. Its example displaces a lower priority result. |
| [others](others.rustylr) | The quick fix for `<Others>` uses the complement `[^num]`. |
| [precedence](precedence.rustylr) | Each side can reach T through a different token after precedence resolution. Expect a hint with `k <= 3`. |
| [three](three.rustylr) | All three reductions accept `pqb`. B precedes C in their pair, but DFS returns A. |
| [pruned](pruned.rustylr) | After `b c`, only A can finish starting with `t`. B needs `z` after precedence resolution. |
| [order](order.rustylr) | Greedy and lazy repetitions put Shift and Reduce first respectively. |
| [stack](stack.rustylr) | A decision depends on a predecessor beyond the stack limit. |
| [work-limits](work-limits.rustylr) | The first groups use up their individual search budgets. Later groups reach the shared table budget. |
| [end-of-input](end-of-input.rustylr) | Both branches reach EOF beyond the example search depth. |
| [recovery](recovery.rustylr) | The conflict involves the special recovery symbol `error`. |

The defensive case of a missing predecessor uses a synthetic LR table in `cargo test -p rusty_lr_core --features builder missing_predecessor`. The generator normally supplies the predecessor, so a hand-built table exercises the fallback directly.

## Reading the summaries

The default `lr1!` macro and Cargo build script show one summary per grammar. The [multiple](multiple.rustylr) example produces the following macro message, omitting the compiler prefix and source highlight.

```text
4 GLR conflict groups (1 warning, 2 notes, 1 hint)
  GLR Shift/Reduce on '+' | ambiguous | DFS Reduce -> Shift
  suppress with `%allow shift_reduce_conflict_glr('+');`
  see all groups with `lr1_with_diagnostics!`
```

Adding the suggested directive after `%glr;` leaves two notes and one hint. The next summary shows the recursive conflict on `'d'`. Use `--per-group` to inspect all visible groups. This selects `lr1_with_diagnostics!` and `.cargo_conflict_warnings(true)`. Cargo shows the following messages with file locations, suppression suggestions and a final analysis command omitted here for brevity.

```text
[warning] GLR Shift/Reduce on '+' | ambiguous | DFS Reduce -> Shift
[hint] GLR Reduce/Reduce on 'b' | k <= 3 | DFS A before B
[note] GLR Reduce/Reduce on 'd' | no fixed lookahead | DFS C before D
[note] GLR Reduce/Reduce on 'q' | unknown (64-token limit) | DFS F before G
```

The CLI and LSP include examples and branch order. The CLI suggests suppression directives, and the LSP supplies the same directives as quick fixes. For example, adding `%allow reduce_reduce_conflict_glr('q');` after `%glr;` in `multiple.rustylr` hides the last group while the other three stay visible. See [Reading conflict diagnostics](../../GLR.md#reading-conflict-diagnostics) for the scope of each result.
