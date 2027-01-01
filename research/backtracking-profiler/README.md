# Backtracking profiler and DFS preferences

A sample can reveal a costly choice. It cannot tell us how often production input reaches either path or which successful tree a user wants first. Ask those questions separately. Keep both answers unset by default.

This study extends the late rejection experiments with three inputs that reach the same C conflict. The [saved-input study](../README.md#comparing-saved-playground-inputs) also covers comparing ordered syntax results after an edit. The [CLI](mix.py) and [Playground](preference.html) are standalone English prototypes. They preview a choice for one input without editing the grammar or saving user data. The product now includes a [syntax profile](../../playground/README.md#profile-backtracking) and an [opt-in runtime recorder](../../RUNTIME.md#profile-a-generated-parser). The prototypes below retain the original C measurements.

## Try it

Open [preference.html](preference.html) locally in a browser, or run these commands from the repository root with Python 3.

```sh
python3 -B research/backtracking-profiler/mix.py --ask
python3 -B research/backtracking-profiler/mix.py --a-count 20
python3 -B research/backtracking-profiler/mix.py --a-count 40 --mode first --ask
python3 -B research/backtracking-profiler/mix.py --a-count 50 --mode all
```

Choose **Read x as the declarator** and try **40% A** with **First result**. The lower replay count favors the other reading. Change to **20% A** and the ranking reverses. Clearing the mix keeps the selected reading. In the CLI only `--ask` prompts, and pressing Enter records no preference. An explicit choice previews an expectation such as `{"input":"int x;","first_role_of_x":"direct_declarator"}`.

## What the C parser did

RustyLR `04ed8910`, [C grammar and benchmark inputs](../../benchmark/real/README.md#reproduce-a-run) at `3ba286a`, Rust 1.101.0. At `declaration_specifier+` followed by `ident`, shifting extends the list. Reducing finishes it. The table counts attempted reads of buffered tokens in a fresh parser for each input. Columns give **shift first / reduce first**. No timings were taken.

| Input | Observed syntax | `parse()` | Exhausted `parse_all()` |
|---|---|---:|---:|
| A · `const T (*p);` | Only shift succeeds. The reduction path fails at `*`. | 0 / 2 | 3 / 2 |
| B · `int a[3];` | Only reduction succeeds. The shift path fails at `[`. | 1 / 0 | 1 / 2 |
| `int x;` | Both succeed. The first reading of `x` switches between type specifier and declarator. | 0 / 0 | 2 / 2 |

Assume `T` already names a type in A. These are syntax trees before C type checking. Only the third example can answer “Which reading should come first?” The other two show where each order has a cost.

For `n` copies of A and `100 − n` of B, first-result attempts are `100 − n` versus `2n`. At 40 copies of A the counts are 60 versus 80, even though B is more frequent. At 20 they are 80 versus 40. Full enumeration gives `100 + 2n` versus `200`, tying at 50. Do not extrapolate these weights to all pointers and arrays. Even `int *p;` bypasses this fork.

## Finding examples from the grammar alone

Run `rustylr playground path/to/ast/parser.rustylr --profile` or choose **Find examples** in the [Playground](../../playground/README.md#profile-backtracking). Unlike a single accepting derivation for a production, this check needs all syntax paths below one specific shift/reduce decision. A guessed prefix or an incomplete trace supplies no evidence. Search budgets can leave a category open.

With the C grammar above the search checked 44 candidate token sequences and found all three outcomes at both conflicts on `ident`. For `specifier_qualifier+` it found these examples. Positions start at zero.

| Complete token sequence | Position | Successful actions |
|---|---:|---|
| `union_ lbrace int_ ident semicolon rbrace semicolon` | 3 | Reduce only |
| `union_ lbrace int_ ident ident semicolon rbrace semicolon` | 3 | Shift only |
| `union_ lbrace int_ ident ident lparen ident rparen semicolon rbrace semicolon` | 4 | Both |

The last input has a shift-only decision at position 3. Combining outcomes across visits would mislabel it. These are grammar witnesses. No C lexer, type checker or Rust action has validated them. The runtime examples above remain a separate check with explicit inputs.

For `auto ident semicolon`, the same token belongs to `declaration_specifier+ ["auto", "ident"]` on Shift and to `init_declarator_list` after `declaration_specifier+ ["auto"]` on Reduce. A left-recursive list can extend an existing prefix before its final reduction. Matching only that final production misses the Shift path on `auto ident typedef semicolon`. Following confirmed list operands back to the saved stack node recovers the list in source order. Names alone cannot distinguish adjacent uses of `Spec+ Spec+`.

## Rebuilding a list edit

Use the [grammar preview](../../playground/README.md#preview-a-grammar-edit) to check a concrete change against the original inputs. With the C grammar above, run the first command for all six written occurrences of `declaration_specifier+` and the second for just the declaration with `init_declarator_list` on line 776.

```sh
rustylr playground path/to/ast/parser.rustylr --profile --preview='declaration_specifier+'
rustylr playground path/to/ast/parser.rustylr --profile --preview='declaration_specifier+' --occurrence 2
```

These counts are shifts and reductions on the unoptimized syntax table. Each pair shows work to the first result / work across all paths.

| Generated input | Original | All six lazy | Only line 776 lazy |
|---|---:|---:|---:|
| `auto ident semicolon` | 15 / 27 | 16 / 27 | 20 / 31 |
| `auto ident ident lbracket ident rbracket semicolon` | 45 / 47 | 42 / 47 | 68 / 72 |

Both edits reversed the first input's two results. The second input kept its only result, yet a smaller edit cost more work. Editing one use can split paths that shared a reduction. Reordering actions at just one LR cell cannot predict this increase in exhaustive work. For both scopes the CLI and WebAssembly agreed on all six generated inputs. Parsing separate, manually edited copies confirmed the counts. Generated examples supply no workload frequencies. Rust action behavior still needs a generated parser.

## From a profile to advice

1. **Locate the earlier choice.** Attribute each replay attempt once to the checkpoint that resumed it. Keep visits, resumes, reductions and replay attempts separate. Show the origin and the later failure together. For example, in `int f() { return 0; }` the parser extended the list at `f` and failed at `)`. Distinguish a missing syntax action from a Rust reduction returning an error. The unmodified C samples showed no Rust rejection.
2. **Find concrete examples.** Search supplied inputs first. If needed, generate short continuations from the same reachable stack and lookahead. Replay each complete example with both alternatives available. Label inputs as observed or generated. A search that finds no competing success leaves that question open. Generated examples carry no workload weight.
3. **Separate intent from cost.** Show the competing subtrees when both branches succeed. Record the expected first reading for that input, with a way to abstain. Separately show work for the user's corpus or explicit weights, including the stopping point. Flag conflicting expectations. Playground can show syntax without running Rust. Require a user-run parser trace for claims about action rejection, returned values or real parser work.
4. **Preview a scoped change.** For an intentional list preference, show a diff from `declaration_specifier+` to [`declaration_specifier+?`](../../SYNTAX.md#greedy-and-lazy-quantifiers) at the affected occurrences. Keep both paths. A future local DFS hint would need a stable grammar location and competing productions. Avoid encoding it as precedence or `%dprec`, which can remove alternatives. Do not infer a safe action rewrite from a late rejection.
5. **Report regressions before offering an edit.** Compare first results, ordered enumeration including duplicates, early stopping, input splits, errors, recovery and merge behavior. List unverified effects, especially arbitrary Rust side effects. Never apply a preference from a sample majority or a lower replay count alone. Keep instrumentation in a separate profiling build so ordinary parsers have no counters or event branches.

The earlier 17-input C study attributed 83 of 86 first-result replay attempts to this choice. Making all six list occurrences lazy reduced the count to 3, changed the first AST on 6 inputs and increased full enumeration from 2,657 to 2,701 attempts. A narrower member-list edit, even through a dedicated nonterminal, passed the corpus but reordered `struct S { int f(T); };`. A token-only heuristic changed the first tree of `int f(T);` with input chunking. These are reasons to show a counterexample beside the diff.

## Verify the three examples

The optional check uses the [benchmark prerequisites](../../benchmark/real/README.md#reproduce-a-run), including both local repositories because it reuses `prepare.sh`. Only the C parser runs. Have a populated offline Cargo cache and a workspace lockfile from a local CLI build. No prepared source tree is required.

```sh
python3 -B research/backtracking-profiler/mix.py --verify
# Optional browser check with Playwright and Chromium installed
node research/backtracking-profiler/check.cjs
```

[verify.py](verify.py) checks the CLI build in the usual debug cache and generates the benchmark parsers in a temporary directory. It uses the `profile` feature on a temporary copy of the runtime and compares the recorded CLI and HTML counts against Rust. The [driver](driver.rs) reverses just one table entry, keeping both targets. It checks the first AST fingerprint and the ordered fingerprints at every two-part input split. The verifier checks the syntax branches with `rustylr playground --json` and the mixed outcomes and list hint with `--profile`. It also omits the input and checks the three outcomes for each C conflict at its exact token position. The [browser test](check.cjs) checks 101 mixes in each mode at widths of 375 and 1366 pixels.

The runtime cell `149/ident` and reduction `196` are fixture-specific. Playground used state `155`. Match the competing production, token and input position across representations. Recheck the mapping if generation changes. The verifier also compares both grammar previews with independently edited copies on every generated syntax example. The runtime measurements cover the three original C inputs. AST fingerprints and the observed traces cannot establish equivalence of arbitrary Rust actions.
