# Conflict diagnostics

[Read a report](#reading-conflict-diagnostics) · [Reproduce the output](#reproducing-the-reports) · [Example grammars](#example-grammars)

## Reading conflict diagnostics

Run `rustylr --analyze src/grammar.rustylr`. Start with the token in the heading. If the same rule permits both actions, the underline shows the choice in one place. In [multiple.rustylr](multiple.rustylr), the parser can finish `Expr` at `n+n` or read the next `+`. Compare the groupings under **Parse order** to see how both paths accept `n+n+n`.

For a replayable ambiguity, [open the CLI link](../../rusty_lr_executable/README.md#open-a-result-in-the-playground) next to the example. In `multiple.rustylr` the full input starts with `1` to select `Expr` from `S`. The link opens at the second plus with the two accepted trees available.

For a lookahead example, use **Lookahead N** to [compare the two actions](../../playground/README.md#compare-lookahead). Run `rustylr --analyze example/diagnostics/grouped.rustylr` and switch from case 1 to case 3. Both use state 2 on `b`. A and B share `b c` while B and C differ immediately after `b`.

| Report | What it tells you | What to check |
| --- | --- | --- |
| Ambiguous | Two parses succeed on the same input. | Decide whether to keep both or disambiguate the grammar. |
| `k <= 3`, for example | At most three tokens distinguish these choices, counting the current token. | Find where the example continuations diverge. |
| No fixed lookahead | The two branches can share arbitrarily long prefixes and still finish. | Check for recursion that delays the decision. |
| Unknown | The analysis could establish neither a finite bound nor unbounded lookahead. | Read the reason and inspect the rules leading to the conflict. |

A **shift/reduce** conflict means the parser can read the next token or finish a production. A **reduce/reduce** conflict means two productions can finish on the same lookahead. For ordinary conflicts, the parser generally tries reductions in rule order before shifting. This can change across versions and optimization settings. Use [precedence](../../SYNTAX.md#operator-precedence) or [greedy and lazy patterns](../../SYNTAX.md#greedy-and-lazy-quantifiers) to express your intent.

For reduce/reduce conflicts, the numbers beside the rules show the order the parser tries them. Each example compares two branches by name, or by number if both reduce to the same name. In [three](three.rustylr), all three reductions accept `pqb`. The example comparing `B` and `C` still refers to the second and third choices. The parser tries `A` first.

### Following conflicts in the editor

Open [three.rustylr](three.rustylr) in an editor that shows related diagnostic information. Follow the links on the first reduction (`A`) to the alternatives for `B` and `C`. Each alternative has a short hint linking back to `A`. For a shift/reduce conflict, the links identify where the parser can read the next token or finish a production. A rule that supplies both actions has no link to itself.

The primary diagnostic keeps the full explanation and the [`%allow` quick fix](#conflict-severity-and-suppression). Editors without related information receive just the original diagnostics. To inspect the links in JSON, run `python3 example/diagnostics/reproduce.py three --mode lsp` from the repository root.

### What a lookahead bound covers

Consider the two alternatives in the [multiple](multiple.rustylr) example that start with the same token.

```rust
Short: A 'b' 'c' 'x' | B 'b' 'c' 'y';
A: 'p';
B: 'p';
```

After `p`, the parser sees `b`. It can reduce `p` to either `A` or `B`. Both paths read `b` and `c`, then only one can read the next token. Count `b`, `c` and the distinguishing `x` or `y` to get `k <= 3`. If the parser tried `A` and sees `y`, it [backtracks](../../README.md#how-backtracking-works) and tries `B` instead.

The bound covers **one pair of actions, on one terminal, in one state** across all incoming stacks. The example illustrates just one such stack. State numbers refer to the [table before compression](#inspecting-a-conflict-state). The bound is an upper limit. It says nothing about the minimum lookahead for the whole grammar or how long the runtime will keep a checkpoint.

The analysis considers the grammar after precedence and rule priority, before Rust actions and panic-mode recovery. It first searches common prefixes up to 64 tokens. Further checks can rule out paths that shift input but can never reach acceptance.

### Inspecting a conflict state

Use `--analysis-state N` with the number in the lookahead report. Keep the same grammar and optimization level. For example, override `%optimize none;` in [multiple.rustylr](multiple.rustylr) for both commands.

```sh
rustylr --analyze --optimize balanced example/diagnostics/multiple.rustylr
rustylr --analyze --optimize balanced --analysis-state 20 example/diagnostics/multiple.rustylr
```

In this example, analysis state 20 can reduce `'p'` to either `C` or `D` on `'d'`. Its incoming states are 18 and 19. Follow these numbers with `--analysis-state` as well.

The [CLI](../../rusty_lr_executable/README.md#check-a-grammar) also offers `--state N` for the final parser table. Compression can remove states, merge equivalent rows or combine a sequence of shifts. Here, `--state 15` shows the two reductions and `--state 20` shows only `S → '3' Nested`. Different analysis states can share a final row even when their incoming stacks require different lookahead bounds.

State numbers can change between versions. The editor uses the optimization level in the grammar, so omit CLI overrides when following a report from the editor.

### Why a conflict can need unbounded lookahead

```rust
%%
%tokentype char;
%start S;

S: A 'x' | B 'y';
A: 'a' A 'b' | 'p';
B: 'a' B 'b' | 'p';
```

After `aaap` the first `b` permits either reduction of `p`. Both branches can read `bbb`. Only the final `x` or `y` distinguishes them. Each extra `a` before `p` adds another shared `b`, so no fixed number of tokens works for every input. The grammar is still unambiguous.

In the diagnostic, `('a')^n` repeats input before the conflict, and `'b' ('b')…` describes the shared prefix starting at the conflict. RustyLR checks that both paths can reach the choice together, repeat the stack operations and finish successfully. Each path can have a different ending.

In [multiple.rustylr](multiple.rustylr), the same pattern uses `d` for the shared suffix. Each extra `a` lets both branches read one more `d` before they need different endings.

![Terminal output showing two reductions that can share arbitrarily long runs of d](../../images/lookahead.svg)

### When the result is unknown

For example, two paths might share exactly 64 copies of `q` before one expects `x` and the other expects `y`. The prefix search can reach its limit even though token 65 settles the question. The parser can keep reading beyond that limit.

| Reason | Interpretation |
| --- | --- |
| Token limit | The branches still agree at the end of the search. |
| Parser stack limit or incomplete stack history | Earlier input may affect the decision. The search could not cover all incoming stacks. |
| Work limit for this pair | The search ran out of work budget while comparing these actions. |
| Work limit shared by the table | Other conflicts used the same budget. Isolating the rules can help. |
| End of input | Both paths have a possible action at EOF. Check for two complete parses. |
| Parser-only token | A symbol such as `error` cannot appear in ordinary input. |

RustyLR reports ambiguity only after replaying competing derivations on a common input and checking for an accepting continuation. Two paths reaching the same nonterminal can still require different input, as in [precedence](precedence.rustylr). The search is bounded and can miss ambiguities.

### Conflicts introduced by LALR state merging

In the [LALR example](lalr.rustylr), the default table remembers what came before `c`. On lookahead `d`, it reduces `c` to A after `a` and to B after `b`. With `%lalr;` both contexts share a state, so both reductions become available.

If every original state was conflict-free on that token, RustyLR identifies the merge as the cause and skips lookahead analysis for that entry. Try removing [`%lalr;`](../../SYNTAX.md#lalr-parser-generation). Mixed groups retain examples for the original conflicts.

### Conflict severity and suppression

| Strongest evidence in a group | CLI | Editor | Build summary |
| --- | --- | --- | --- |
| Confirmed ambiguity | Warning | Warning | Warning |
| LALR merge, no fixed bound, unknown or incomplete coverage | Note | Information | Note |
| Complete coverage with finite bounds only | Help | Hint | Hint |

RustyLR checks up to 32 action pairs per group and shows up to three examples. A later ambiguity takes priority over a lookahead example. **Sampled pairs** means the display shows selected comparisons. Unchecked pairs or missing examples raise the group to at least a note.

[`%allow`](../../SYNTAX.md#diagnostic-suppression) filters matching conflicts before grouping.

Before applying a conflict quick fix, check its title. The editor counts the groups the directive would hide completely or partially, including other rules that use the same lookahead. It flags confirmed ambiguity on the matched lookahead and exceptions to [`%deny`](../../SYNTAX.md#diagnostic-suppression). The title also flags incomplete analysis in any affected group. The diagnostic lists up to three other groups with rule locations. Counts include evidence beyond the displayed examples and exclude existing allowances.

In [targets](targets.rustylr), the fix for `'c'` hides the ambiguity in **part of one group** and leaves a hint on `'b'`. If you already allow `'b'`, the same fix hides **one whole group**. A fresh check can find more evidence within the search budget. The editor never marks a conflict suppression as a preferred fix.

A [recursive merge](../../SYNTAX.md#recursive-merge-costs) can also produce a separate cost note. Allowing a shift/reduce conflict leaves this note visible.

## Reproducing the reports

From the repository root, run the [command-line tool](../../rusty_lr_executable/README.md) on [multiple.rustylr](multiple.rustylr).

```sh
rustylr --analyze -b example/diagnostics/multiple.rustylr
```

Expect one warning, two notes and one hint. Omit `-b` to include parser backtraces. Try adding `%allow reduce_reduce_conflict('q');` after `%%` to hide the last group. The other three stay visible. The editor offers the same directive as a quick fix.

## Example grammars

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
| [three](three.rustylr) | All three reductions accept `pqb`. B precedes C in their pair, but the parser tries A first. |
| [pruned](pruned.rustylr) | After `b c`, only A can finish starting with `t`. B needs `z` after precedence resolution. |
| [order](order.rustylr) | Greedy and lazy repetitions put Shift and Reduce first respectively. |
| [stack](stack.rustylr) | A decision depends on a predecessor beyond the stack limit. |
| [work-limits](work-limits.rustylr) | The first groups use up their individual search budgets. Later groups reach the shared table budget. |
| [end-of-input](end-of-input.rustylr) | Both branches reach EOF beyond the example search depth. |
| [recovery](recovery.rustylr) | The conflict involves the special recovery symbol `error`. |

The defensive case of a missing predecessor uses a synthetic LR table in `cargo test -p rusty_lr_core --features builder missing_predecessor`. The generator normally supplies the predecessor, so a hand-built table exercises the fallback directly.

## Maintaining the examples

Run these commands from the repository root with Python 3 and Cargo. The first regenerates the terminal images in the [README](../../README.md) and [CLI guide](../../rusty_lr_executable/README.md), runs the first parser in a temporary project and updates the example output and the summaries below. The second checks for differences without rewriting the examples. [Bootstrap tests](../../scripts/bootstrap_test.sh) run this check in CI.

```sh
python3 example/diagnostics/sync.py
python3 example/diagnostics/sync.py --check
```

The [generator](sync.py) wraps and highlights excerpts from the local CLI. The [RGB example](../../rusty_lr/examples/rgb.rs) supplies the runtime error image. Its action provides the message and the span of the rejected digits. The caller adds the label with `with_label`. Run it from the repository root to see the plain text diagnostic and exit code 1.

```sh
cargo run -q --example rgb --features derive,source -- 'rgb(255, 256, 32)'
```

<details>
<summary>Compare reports from the editor, macros and build scripts</summary>

Run [reproduce.py](reproduce.py) to compare all four interfaces. Pass the name of a grammar and `--mode` to check just one.

```sh
python3 example/diagnostics/reproduce.py
python3 example/diagnostics/reproduce.py multiple --mode macro
python3 example/diagnostics/reproduce.py grouped --mode buildscript
python3 example/diagnostics/reproduce.py recovery --mode lsp
```

The script enables `derive` for the macro example and `build` for the build script. Both features are optional. It caches builds in `target/diagnostics`, preserves source line numbers in macro examples and prints LSP diagnostics as JSON.

The CLI and language server show detailed examples. By default, `lr1!` and build scripts count visible groups and summarize one group at the highest severity.

- **[Macros](../glr/src/parser.rs)** report each group separately with `lr1_with_diagnostics!`. Both macros use Rust's `deprecated` lint for confirmed ambiguity. Denying that lint or all warnings can fail the build. Notes and hints go to standard error.
- **[Build scripts](../calculator/build.rs)** report each group with `.cargo_conflict_warnings(true)`. Cargo can prefix even a note or hint with `warning:`, so read the bracketed level. Use `.cargo_conflict_warnings(false)` for ordinary build script output or `.note_conflicts(false)` to hide conflict reports and recursive merge cost notes.

Here is the default `lr1!` message without the compiler prefix and source highlight.

<!-- generated: macro -->
```text
4 conflict groups (1 warning, 2 notes, 1 hint)
  Shift/Reduce on '+' | ambiguous | Reduce first
  suppress with `%allow shift_reduce_conflict('+');`
  see all groups with `lr1_with_diagnostics!`
```

Adding the suggested directive after `%%` leaves two notes and one hint. The next summary shows the recursive conflict on `'d'`.

To see each group in the original grammar, add `--per-group`. This selects `lr1_with_diagnostics!` for macros and `.cargo_conflict_warnings(true)` for build scripts.

```sh
python3 example/diagnostics/reproduce.py multiple --mode buildscript --per-group
```

Look for these four lines in the Cargo output. File locations and suppression suggestions are omitted here.

<!-- generated: buildscript -->
```text
[warning] Shift/Reduce on '+' | ambiguous | Reduce first
[hint] Reduce/Reduce on 'b' | k <= 3 | A before B
[note] Reduce/Reduce on 'd' | no fixed lookahead | C before D
[note] Reduce/Reduce on 'q' | unknown (64-token limit) | F before G
```

</details>
