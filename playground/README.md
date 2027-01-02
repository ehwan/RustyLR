# RustyLR Playground

[Open the Playground](https://ehwan.github.io/RustyLR/) to step through a grammar in your browser. Parsing runs locally in WebAssembly. Your files stay in this tab. See the [CLI walkthrough](../rusty_lr_executable/README.md#debug-a-grammar-interactively) for terminal sessions or [build the browser engine](#rebuild-the-browser-engine) for a local checkout.

![The two parse trees for 2+3*4 are available as branches. The selected branch reduces the addition first.](preview.png)

## Try a sample

Use the search button beside the example selector to find a sample by name, path or purpose. For instance, choose **Backtracking** and type `multiple`. Select **Edited** to return to a draft or **My files** to see files opened in this tab. Both filters appear when applicable. The arrow keys and Enter work in the list. Selecting the current example preserves its position.

**Guide** starts with an action for the current grammar or trace. Open a section for details or choose **Input guide** to go straight to grammar and input help. On phones, **Files** contains open, save and share actions.

Use the selector above the editor. **Guided** includes examples of list folding and [DFS preferences](#profile-backtracking). **Examples**, **Diagnostics**, **Benchmarks** and **Repository** load the project's tracked `.rustylr` files with editable inputs. **Reset** restores the original grammar and input.

Try **Diagnostics → Multiple** with `2pbcy` to watch backtracking, **Benchmarks → Repetition stress** for folded shifts or **Examples → JSON** for nested values. Choose **Error recovery** to [step through a syntax error](#follow-error-recovery). **Diagnostics → Recovery** also exercises competing reductions on the synthetic symbol.

## Follow error recovery

Use the default **none** table and select **Error recovery → Block recovery**. The [recovery production](../SYNTAX.md#panic-mode-error-recovery) lets the parser finish `{a??}`. Open **Recovery** below the tree and select **Token 2**. Step forward or select a stage to revisit it. If recovery is off for a CLI link or an optimized trace, **Try recovery with none** reruns the input on the unoptimized table with recovery enabled.

| Step | What changes |
| --- | --- |
| Detect | The first `?` blocks at token 2. The stack still holds `{ a`. |
| Unwind | The parser pops `a` to reach a state that can shift `error`. Dashed nodes show the discarded subtree. |
| Shift error | A synthetic symbol covers `1..2`. The cursor stays on the same `?`. |
| Retry and Absorb | The retry fails. Absorbing the first `?` extends the range to `1..3`. The next `?` triggers a second recovery. |
| Resume | The closing brace shifts normally. `@error` covers `1..4`, or `a??`. |

Select a discarded node to revisit its creation. Click the violet `@error` range to see its last update. At the final reduction, open **Bindings** to compare the synthetic symbol with the range of the entire block. **Feed** counts a shift or an absorption as one input token. The half-open ranges count Unicode scalar values for `char`, bytes for `u8` and token names for other token types.

Try **Another branch survives** with `aby`. A sibling can shift `y`, so recovery is unnecessary. In **Duplicate recoveries** with `ab?y`, both branches block. Select **All blocked** to see the saved stacks, then follow each candidate. Two results remain separate even when the resulting trees are identical. **Context** links to pending alternatives.

Compare **JSON · Inner error discarded** and **JSON · Both errors retained**. Select a discarded range to visit the outer unwind that removed it. **Error paths** keeps the stack roots and productions containing error symbols. Dotted edges skip intermediate symbols. Toggle it off to see the complete tree.

The browser models syntax only. A real token and a missing action on every path reaching it are required for recovery. EOF cannot trigger it. A Rust action returning `Err` rejects that branch. The browser never evaluates those actions. Recorded results refer to specific unedited examples. Recovery involving `%merge` can remain **Unresolved**. Optimized trees, ordinary CLI traces and **Optimize → Input replay** skip recovery. A CLI trace keeps recovery off when you rerun it or change tables. Open the grammar as a separate file to try recovery. When a table compresses or bypasses stack transitions, choose **none** to replay the full unwind.

## Open a project grammar

Choose **Open .rustylr** or drop one UTF-8 file onto the page. The editor opens the source even if the grammar has errors.

Try the [calculator](../example/calculator/src/parser.rustylr). Enter `num plus num star num` or choose **Insert token** to add names at the cursor. Choose **Run parser**. Switch between examples and opened files with the selector above the editor. Each keeps its own edits and input until you close or reload the tab. A dot beside **Reset** indicates a change. **Undo reset** restores the previous draft until you make another edit to that entry. **Save copy** downloads only the grammar. Use [Share](#save-or-link-a-view) to include the input and position.

Open **Grammar → Go to** or press **Ctrl+G** in the editor to find a rule, `%start`, `%token` or line number. Arrow keys and Enter select a match. Line numbers still work when the grammar is invalid. Large files highlight the visible lines. For exceptionally long lines, the editor falls back to plain text and keeps line numbers. On wide screens, drag the divider or focus it and use the arrow keys. Double-click it to reset the width.

Use **Ctrl+O** to open a file, **Ctrl+S** to download a copy and **Ctrl+Enter** to run. On macOS, use **Command** instead of **Ctrl**.

For grammars with multiple start symbols, select one in **Start**. When importing a diagram preview, the parser uses the selected rule if it is a start symbol. Otherwise it uses the [dependency graph](#follow-rule-dependencies)'s **From** selection, initially the first start. Input depends on the grammar's [token type](../SYNTAX.md#token-type).

| Token type | What to enter |
| --- | --- |
| `char` | Text, including any spaces and newlines the grammar should match |
| `u8` | Text encoded as UTF-8 bytes |
| Custom type | Whitespace-separated `%token` names, without Rust values or payloads. Use `<Others>` for the fallback class. |

## Compare inputs after editing

In **Ambiguous arithmetic**, open **Edit precedence** and choose `%left`. Choose **Cases → Add input** to save `2+3*4`. Add `2*2` and an empty input. Close the dialog, change precedence to `%right`, then choose **Cases → Check all**. Both grammars accept the first input once. Expand **Grouping changed** to compare `((2+3)*4)` with `(2+(3*4))`. The second input keeps its grouping and both grammars reject the empty input.

The first save captures the grammar, start and actual table selected by **Auto** or an explicit level. Later additions use that same baseline. Expand **Baseline** to see its source or confirm **Replace baseline**. Changing the table in the editor, removing an input or using **Reset** leaves the baseline intact. **Open copy** opens one side in a separate file with recovery off and restores the previous table when you leave the copy. Each file or example has its own cases in memory. Reloading clears them. Links and replay files omit the case set.

Each check runs the same text against both grammars under the pinned start and table. A missing start, invalid grammar or [trace limit](#scope) is **Inconclusive**. Tokenization changes are reported before comparing groups. The viewer preserves successful branches in depth-first order, including duplicates. Parentheses show how written rules group operands. Generated list and optional helpers flatten into their operands. A written empty rule contributes `ε`. Literal input parentheses and `ε` appear in quotes. Changes to written names or unary wrappers can keep the grouping intact. In that case the details show rule names with zero-based, half-open token ranges.

These checks cover only the saved inputs. Recovery, Rust actions, external token matchers and merges stay off. Use parser tests for semantic results.

## Inspect bindings

Open [Function call](https://ehwan.github.io/RustyLR/#call) or choose **Binding inspector → Function call**. With your own grammar, open **Bindings** beside **Context**. Select a nonterminal or move to a reduction. The panel follows the chosen branch, even when two parses cover the same input. Closing the panel restores the full tree and click-to-step navigation.

![The second argument links the written binding and reference to the matched subtree and input.](bindings.png)

Hover over a row or focus it with the keyboard. Click, tap or press Enter to pin the match. Press Escape to clear it. Use the arrow keys to move between rows. On a phone, select **Show in grammar** to reveal a pinned declaration. **All positions** includes unnamed patterns.

For `hello(foo,bar);`, `name` covers `0..5`, `args` covers `6..13` and `@$` covers the entire match at `0..15`. Choose `args[0]` or `args[1]` to inspect `foo` at `6..9` or `bar` at `10..13`. The comma belongs to the list. These indices navigate syntax matches. They do not introduce variables in a Rust action.

- Ranges count Unicode scalars for `char`, UTF-8 bytes for `u8` and input token names for custom types. Each range excludes its end. The token strip shows individual bytes when a match splits a character.
- Source links include declarations and direct references in simple expressions, tuples and arrays. Complex Rust expressions and ambiguous source mappings can leave links unavailable. The panel displays matched text. It cannot determine Rust values or custom locations.
- Try [List without values](https://ehwan.github.io/RustyLR/#bindings) with `a,a`. Both items are available even though neither rule has a result type. In **Empty item or empty list**, compare two branches at `0..0`. One matches a single empty item, the other matches no items.

**Table** reruns the input and clears the old selection. The initial arithmetic example uses `none`, as does the CLI tree. **Auto** follows [`%optimize`](../SYNTAX.md#optimization-levels) and defaults to `balanced`. An explicit choice overrides the directive in the tree without editing the grammar.

On optimized tables, **Fold** joins an item during a shift. **Bypass** identifies a forced reduction skipped by a transition. **Inlined** identifies a rule substituted at its use site. The latter two have dashed outlines. Their step links open the real event containing the match. No extra reduction is added to the timeline.

## Save or link a view

Choose **Share** in the main toolbar or **Share view** from Context, a diagram or an analysis window. **Save replay .rustylr** writes the current grammar with a `// rustylr-playground` comment on the first line. Drop this single file into a compatible Playground or use **Open .rustylr**. The viewer restores the operation, start symbol and input when applicable. For parse steps it restores the table, pinned pair and followed branch. It checks the recorded state, production, branch choices and result order before moving to that step. A dependency graph remembers the rule, start symbol and graph mode. To share a file preview, open it in the editor first. **Save copy** downloads the grammar alone. A certificate must be opened separately.

**Copy link** includes the destination and any input in the URL. A bundled example uses its sample ID. A [cached CLI document](../rusty_lr_executable/README.md#cache-and-privacy) uses the local path and document revision. For a separate grammar, open the link and select the same file when prompted. The page checks its name and contents, allowing changes in line endings. Use the replay file to take a view to another computer or preserve unsaved edits.

Select **Include the full grammar in the URL** only when you want anyone with the link to be able to read that source. A URL can be recorded in history or copied into a message. The fragment limit is 32 KiB. Replay files have a separate 1 MiB limit including the header. No server receives a grammar from this feature. A local file URL reveals the local path and works only where its page exists. The normal [syntax-only limits](#scope) still apply.

### Reproduce a view in the CLI

Choose **Share → CLI command**. Review the command, then copy it into Bash with the same revision of [rustylr](../rusty_lr_executable/README.md#debug-a-grammar-interactively) on your path. Commands include any test input and may appear in shell history. The Playground never executes them. They use `--playground-links never` to avoid creating cached reports.

- For an unmodified example shipped with the CLI, the command uses `--sample`. Otherwise choose **Save grammar**, work in the directory containing that file and adjust the filename if your browser changed it. Analysis states before compression use the compiler's `--analyze` mode and require a file.
- For a matching step, the command prints that position and exits. A shared Context also asks for the current stack. A browser step on an optimized table maps to its own track in the paired replay. For example, the last step in **List folding** on `balanced` is step 18 at replay frame 21. **Full JSON** prints the complete result when available.
- The CLI skips recovery and Rust actions. When recovery changes the walk, the command shows the unoptimized syntax trace without jumping to an unrelated step. Pinned pairs, followed paths and graph layouts are browser features. Use the replay file to retain them.

## Analyze a grammar

Choose **Analyze** to check the grammar with or without test input. The report shows the algorithm, state count, warnings and conflict explanations. Select a line number to jump to the corresponding source. Open **Original report** to read or copy the full diagnostic.

Try **Diagnostics → Multiple** with `2pbcy`. The conflict on `b` appears first because the input reaches that pair of reductions. **Show split** goes to step 4. **Compare at 'y'** opens the stacks at steps 8 and 12. Select a branch outcome to see its rejection or final acceptance. With several cases or visits, use the selector to choose a particular pair and split.

**Ambiguity evidence** describes a grammar example. **Both branches accept** describes this input only when different choices at the same split each lead to a complete syntax parse. A later split can have multiple descendants. Each column shows one accepting descendant if available, otherwise the first rejection. Rust actions stay off. Links require matching production choices, a terminal class and an analysis state on a complete ordinary trace at `none`. Recovery attempts and compressed tables can change that correspondence.

Enter any state number in the displayed range and choose **Inspect**, or open **Context → Explore this state** from the trace. The dot marks how far each production has advanced. Select a lookahead to see the actions in exploration order. **Show all items** includes items unrelated to that token. When the current input has no action, the selector keeps the blocked token visible.

Follow a shift, goto, chain or possible predecessor to inspect another row. A predecessor can lead to this state in the table. The actual stack history is in **Context**. Rows with the same LR(0) items can have different lookaheads. Each state and its neighbors belong to the table shown in the heading. A diagnostic uses the analysis table before compression. A trace and **Optimize → Tables** use final tables.

**Back** returns to the previous row and lookahead. **Close state** returns to the originating view. Select a linked rule name to open its declaration or expand **Original state listing** to copy the generator text.

### Compare lookahead

Choose **Compare lookahead** in an unresolved conflict or follow a [Lookahead link from the CLI](../rusty_lr_executable/README.md#open-a-result-in-the-playground). Choose an action pair to see the two rows side by side. **Inspect analysis state** opens the cell's table row before compression. **Share view** saves the state on display, even if you have typed a different number without submitting it. **Compare production backtraces** shows each action's LR items from the diagnostic. The dot marks a position in a production.

- **k ≤ N** is an upper bound for this pair in this cell across incoming stacks. Column 1 is the conflict token. The example shows one stack prefix and the terminals the branches can share. The next terminals are representative possibilities. They can lead to dead ends.
- **No fixed bound** means the analyzer proved that both branches can read arbitrarily long common prefixes and still finish. Adjust **Shared tokens** to expand the two repeating patterns. The endings may differ. A repeated block in the input before the conflict describes the entry stack separately.
- **Unknown** includes the reason the search stopped. A limit leaves the bound and ambiguity undecided. Other pairs in the same diagnostic can have different results.

The CLI command `rustylr playground grammar.rustylr --analyze --json` returns the same evidence at `none`. A diagnostic with these examples has a `lookahead` array. Its one-based `number` matches the displayed case. `selection` contains the analysis state, terminal class key and ordered action IDs for this build. `result.kind` is `bounded`, `unbounded` or `unknown`. Re-run analysis after editing a grammar. The [scope limits](#scope) apply to all views.

## Profile backtracking

Open the [guided profile](index.html#profile) in a local build, or choose **Profile** next to **Run parser**. With an empty input or the original **Guided → DFS preferences** example, the Playground searches the grammar automatically. Otherwise, choose **Find examples**. **Restore my inputs** brings back your inputs and weights. Use **Compare paths** to analyze those inputs, including an empty string. The same [CLI report](../rusty_lr_executable/README.md#compare-dfs-preferences) supports text and JSON.

Choose a conflict by state and lookahead. **Shift only** means a complete parse succeeds through the shift and none through any competing reduction at that visit. **Reduce only** means at least one reduction succeeds and the shift fails. **Both** needs a success on each side at the same visit. Select a card to inspect that exact decision. Use **Visit** or its arrows to review every occurrence. A second visit can produce a different answer on the same input. The highlighted token is the lookahead at that decision. Positions start at zero.

The search tries short prefixes from the selected start and completes them using the LR stack. It replays each candidate from the start. Only complete syntax traces count. The search tries up to three contexts per state and checks at most 128 candidates of up to 48 tokens, returning at most 16 inputs. The cell count includes all start symbols. A missing example is inconclusive. Named tokens use `%token` names and byte inputs must be valid UTF-8. Generated inputs carry no statistical weight.

The guided example has one decision on `x`. Should `Spec+` take another item or leave `x` for `End`? Only the shift path accepts `ixp` and only the reduction path accepts `ixa`. Both accept `ix`. Select **Both**. The two panels show the first differing groups around the lookahead in one successful tree per action. **Shift** shows `Spec+ ["i", "x"]`. **Reduce** shows `Spec+ ["i"]` and `End "x"`. Highlighting uses the input position, so you can tell repeated items apart. Expand **Tree previews and action details** for the production and the surrounding tree.

A repetition shows one array of matched input in source order. Each item can span several tokens. A separated list omits its delimiters, nested lists keep their boundaries and duplicate items remain separate. `[]` means no items, `[""]` means one empty match and `[null]` marks an omitted optional item. These are syntax matches. The Playground never runs Rust actions to compute values.

Choose the reading of `ix` you expect first. **Copy JSON** exports the expectation for this visit using the original branch numbering. **Clear choice** removes it. A different choice at another visit flags conflicting preferences. **Share view** includes the inputs, weights and selected visit. Choices stay local. Reopening a generated view checks the examples again before restoring any weights.

Weights are optional and independent of this choice. For `ix`, `ixp` and `ixa` try the following counts in order.

| Input counts | Shift first | Reduce first | Exhaust all paths |
|---|---:|---:|---:|
| 0, 40, 60 | 840 | 860 | 920 |
| 0, 20, 80 | 820 | 780 | 860 |

Each count is a number of independent parses. A zero keeps a witness visible without including it in the totals. **Clear weights** removes the workload assumption. The report never applies an edit. Changing an input invalidates the comparison and its choices.

The report walks the `none` table, without batch pruning, recovery, Rust actions or merges. A repeated shift consumes a token position already reached by another path. The profile charges it once to the most recent restore. The conflict list ranks repeated shifts before restore counts, across all paths and before weighting. Counts of visits can include nested paths on the same input.

The work table counts **shifts and reductions** until the first syntax success or exhaustion. Trying action `k` first moves its entire subtree ahead at every visit to that one cell. The other alternatives keep their relative order. Exhaustive syntax work stays constant under this permutation. The first branch and the order of later results can change even on a tie. A missing example is inconclusive. Up to 16 inputs are supported, each subject to the [trace limits](#scope).

For a shift and one competing reduction, the profiler looks for the written list in the successful trees. A shared internal reduction can belong to both `Spec*` and `Spec+`. When the observed callers disagree, the profiler withholds the edit. For a confirmed list, the hint can show a [greedy or lazy](../SYNTAX.md#greedy-and-lazy-quantifiers) spelling and source lines. Choose a line to select that pattern in the editor. Open **Profile** again without editing the grammar or input to resume your comparison. A source edit can affect more than one table cell.

### Preview a grammar edit

Choose **Preview edit** next to a list hint such as `Spec+ → Spec+?`. This changes a copy of the grammar, rebuilds its table and replays the same start, inputs and optional counts. Generated examples stay fixed. If a pattern occurs more than once, use **Edit scope** to compare changing all listed occurrences with editing just one. The locations refer to parsed list patterns. Rust code and comments stay intact.

Select an input in the table to see the original and edited results. In **DFS preferences**, changing `Spec+` to `Spec+?` gives these counts.

| Input | First result | All paths | Effect |
|---|---:|---:|---|
| `ix` | 8 → 6 | 12 → 12 | The two results swap. `x` now belongs to `End` in the first result. |
| `ixp` | 9 → 11 | 11 → 11 | Same result, more work to reach it. |
| `ixa` | 8 → 7 | 8 → 8 | Same result, less work to reach it. |

![The lazy list gives a different first reading for ix and raises the weighted first-result count from 840 to 860.](profile-preview.png)

**Result 1 · was #2** means the edited grammar returned the original second syntax tree first. The comparison uses complete trees with list items in source order. It distinguishes written alternatives, matches duplicates one at a time and checks later results even if the first one stays the same. The panels show compact excerpts. When both grammars reject an input, compare the furthest position and expected tokens. A failed build or incomplete trace makes the preview inconclusive.

**Open copy** opens the selected grammar and input in a separate document. **Back to profile** or Escape restores your choices. **Share view** preserves the preview and input selection. Its [CLI command](#reproduce-a-view-in-the-cli) pins the inputs for comparison.

Exhaustive work can change when the new table splits a shared path. [Measure the generated parser](../RUNTIME.md#profile-a-generated-parser) for actual replay attempts and Rust action rejections. The [C study](../research/backtracking-profiler/README.md) shows why the two measures can disagree.

## Compare optimizations

Choose **Optimize**. Compare the final LR table at `none` with `balanced`, `speed` or `size`. The selected levels override `%optimize` for this comparison. **Inspect step** on either **All paths** track changes the main tree to that table and step.

### Replay the same input

Choose **Input replay** or enter `replay balanced` in the CLI. Each track walks its own table on the same input and start symbol with recovery and Rust actions off. **Play** advances both, **Feed** runs until either side shifts, backtracks or ends a branch, and the arrow buttons move one frame at a time. Scrub the slider or expand **Nearby frames**. **Inspect step** keeps recovery off when reopening a rejection in the main tree.

Select a highlighted category to visit its first difference. Use the arrows beside the frame number to jump between differences. You can step away and return with the frame button. If the two events occur at different frames, each track has its own button.

- **Actions** compares shift, reduce and fold labels and input positions on aligned frames. A hold means only one track advanced.
- **Search events** matches ordered forks, prunes and restores by input position, choice count, blocked position and checkpoint count. Local state numbers, restore step numbers and shift targets can change.
- **Outcomes** matches the ordered accept and reject events and their input positions. **First result** stops at the first acceptance. Matching events alone cannot establish equal trees, Rust values or execution speed.

Search events and outcomes are aligned independently, keeping matching events in order across insertions. Identical events can have several valid alignments. This comparison describes the recorded walks and does not identify corresponding branches across builds.

Use **Jump to event** to select a decision, fold or branch outcome in either column. Open **Compare token-by-token and batch decisions** to run the other input modes on demand. Each row lists the decisions in the selected optimized table. Choosing an event loads that mode's actual frame with both table columns. For example, `2pbcy` in [multiple.rustylr](../example/diagnostics/multiple.rustylr) reaches Restore at frame 9 with one token at a time and Prune at frame 4 with batch input. Frame numbers belong to their own mode. The viewer checks both operations, including held steps, when reopening a saved frame.

Try **Backtracking** with `aby`. Switch input modes and compare the left column. The summary counts the entire traversal, including failed branches. Choosing a mode restarts the comparison and leaves the main tree and Context unchanged.

| Input mode | CLI `--mode` | What happens at `b` |
| --- | --- | --- |
| All paths | `paths` (default) | Follow the table directly. Try `A`, reject `y` and restore the checkpoint to try `B`. |
| Token by token | `incremental` | Plan only the current token, like successive `feed()` calls. Both choices can shift `b`, so the checkpoint remains. |
| Batch lookahead | `batch` | Treat the input as one chunk, as in `parse_all()`. Seeing `y` rules out `A` before a checkpoint is needed. |
| First result | `first` | Use the same preview, then stop at the first successful path as in `parse()`. |

All three planning modes discard reductions that cannot lead to a shift of the current token or the final EOF. **Prune** explains a skipped action. The purple token shows what blocked it. This step leaves the stack and input position unchanged.

For batch input, the first live fork on a fresh token can inspect up to eight **following** tokens. The preview follows forced shifts, including compressed chains. A reduction, folded shift, nested conflict or the end of the supplied input stops the preview without ruling out that path. If every choice fails later, the original choices remain available for error reporting. Tokens replayed from a checkpoint get no new preview. Grammars using `error` disable future lookahead.

- **Hold** or a dash keeps one column at its previous step. Alignment pairs as many shifts as possible at matching token positions while preserving each traversal's order. Additional matches use the operation and input position. Reductions also need matching printed productions.
- **Chain** shows the offset of an individual shift in a compressed row. A fold attached to a **Shift** contributes to both the shift and fold counts. A separate **Fold** uses the item just reduced and consumes no input. Only separate Reduce operations count toward reductions.
- **Restore** returns to a saved stack and input position. A repeated shift after backtracking appears again. State and branch numbers belong to their own column.

The comparison models syntax decisions from each final LR table. [Result order](../RUNTIME.md#result-order) applies to a fixed parser under deterministic, independent actions. Equally ranked alternatives can change order across optimization levels. Different steps or different first matches alone do not establish a regression.

[Greedy and lazy quantifiers](../SYNTAX.md#greedy-and-lazy-quantifiers) apply where the generator can preserve the local choice. Try `%start Expr; Expr: 't' | '!' 't' | '!'? Expr '&' Expr;` on `!t&t`, then change `'!'?` to `'!'??`. The first reading changes while both trees remain available.

For `%merge`, the runtime can preview through some reductions and combine results. The Playground stops at reductions and keeps syntax paths separate. See [Scope](#scope) for other differences.

### List folding

Try **Guided → List folding** with `(a)(a)(a)`. After reducing `Item`, the parser can initialize `Item+` (**Fold Init**) or add the item to the current list (**Fold Append**). A fold leaves the same grammar symbols as the corresponding reduction. The generator marks eligible productions. The input driver and stack determine which ones can fold.

| Selected build for this example | Token by token or Batch lookahead | First result |
| --- | --- | --- |
| `none` | No folds | No folds |
| `balanced` or `speed` | One append at EOF | No folds |
| `size` | One initialization and two appends | One initialization and two appends |

In this example, the packed input driver uses ordinary reductions between items (`direct input`). At EOF, `parse_all()` and `accept_all()` use the planner, which can fold the last item. The short EOF path for `parse()` uses ordinary reductions (`direct EOF`). The `size` build omits the packed driver. An explicit location type can still allow list folds. For example, add `%location custom::Span;` to this grammar and run `(a)(a)` at `size` in batch mode. The two folds occur at positions 3 and 6. The Playground never evaluates the Rust type.

Replay assumes the default runtime without the `tree` feature and successful actions. **All paths** shows plain table reductions. Planning modes check the item and list transitions, separator width and saved list state. With conflicts, `%merge` or `error`, an eligible reduction is labeled `fold unknown` and counted as a reduction. The syntax trace cannot establish ownership of the runtime stack in those cases.

### Inspect the tables

Choose **Tables** or enter `optimization balanced` in the CLI. No input is required.

- **Competing actions** groups cells by lookahead label and ordered actions. Select a state number to inspect that table, or enter a level and state in the inspector. A dash means the group is absent in that table. State numbers are local to a build.
- **Changed productions** counts each printed production before and after optimization, including duplicates and generated rules. Labels include nonzero `%dprec` values and omit Rust actions.
- The summary counts explicit table entries, including internal start and end markers. A conflict cell has multiple actions on one lookahead, even if `%allow` suppresses its diagnostic. Shift chains can represent several tokens. A folded shift includes a reduction.

Try **Ambiguous arithmetic**. The optimizer can group `+` and `*` into one token class. This can turn several conflict cells into one while both groupings remain possible. Table counts alone cannot establish how many branches run or whether results are equivalent. Even with `none`, a generated parser can skip a path using later input.

## Inspect a certificate

Follow [Build and replay](../verification/README.md#build-and-replay) to generate `target/certificates/calculator.json` with `--emit-certificate`. In the browser, choose **Examples → Calculator**, then **Optimize → Inspect certificate → Open JSON**. In the [CLI](../rusty_lr_executable/README.md#debug-a-grammar-interactively), use `playground --inspect-certificate` on the same grammar. Both read one generator v4 document up to 4 MiB.

The inspector compares the final grammar snapshot, including action text, the LR table supplied to the encoder and the packing strategy. It checks record order and that consecutive table snapshots connect. Auto chooses `none` for an unoptimized certificate and `balanced` otherwise. Select `speed` or `size` explicitly for those builds. Different settings can produce identical snapshots. Use the same generator revision if a snapshot differs.

**Inspection does not invoke Lean.** Matching snapshots cannot establish source identity, validate pass evidence or packed bytes, or certify runtime execution. Use `rustylr --verify-certificate` to check the evidence and the generated file against a fresh build. Treat certificates like source files because they can include Rust code.

## Explore a parse

The badge above the tree summarizes the entire syntax search. **Syntax accepted** means at least one branch matched. **Recovered** means every successful path needed error recovery. The message below the tree describes the selected step. Only exact presets can show a separately recorded Rust result. Editing the grammar or input removes that recording.

In **Diagnostics → Multiple**, run `2pbcy` with the **none** table. Under **After 2pbc**, select **Branch 1** to see the rejection at step 8. The stack expects `x` and the input has `y`. **Branch 2** opens at step 12, just before shifting that same `y`. Choose **Show split** to go back to the choice at `b`. The input stays accepted throughout.

![Two stacks after 2pbc. Branch 1 rejects y and Branch 2 can shift it.](branches.png)

For two ordinary paths with a rejection, the cards compare the first rejected token at the same input position on both paths. They omit identical stack entries at the bottom and show the expected tokens after the dot. The badges give the final outcomes. Select **EOF** for the selected branch's result. A state with one LR item shows it below the tree during comparison. Open **Context** to see all items. Other branch lists open each branch's result directly.

The tree groups the items of a repetition under one node, regardless of the direction of the generated recursion. Hover or focus the list to see its array. Separators remain clickable in the tree. Select an item to jump to its own step. The timeline and **Context** retain the original reductions, including generated helpers. User-written recursive productions keep their original shape.

When the tree extends beyond the viewport, **Center** returns to the top of the stack. **Fit** shows the whole drawing. On large trees, use **−** and **+** on a nonterminal to hide or show its descendants. A collapsed node shows their count and the half-open input range. Bindings and recovery keep their own views. Tab into the tree once, then use ↑ and ↓ for parent and first child, ← and → for siblings, Home for the top of the stack, C to toggle a subtree and Enter to select a node.

**Next event** jumps from the current step to the next split, backtrack, recovery event, state breakpoint or branch result. Use **Next step** for a single action or **Play** for continuous playback.

Choose **Feed** to advance by one token. In **Ambiguous arithmetic**, choose **Go to start** and then press Feed to shift `2` onto the stack. Press it again to see `2 → Expr` before shifting `+`. A reduction highlights the affected stack entries and their input span, then draws edges up to the new parent. An empty reduction shows `ε`. The stack change stays visible when your system requests reduced motion.

Click an input token below the tree to play forward or backward to the step that shifted it. Click **EOF** for the current branch's result. With the keyboard, Tab to the tokens, use the arrow keys to pick one and press Enter. If the branch rejects before reaching the selected token, playback stops at the rejection. Selecting another token changes the destination immediately. Playback respects the speed and state breakpoints. Rewinding past a split keeps the branch selected for the next token click.

**Run parser** opens the first successful result if there is one. Feed, Play and Next step continue from the displayed step in search order. At EOF, Feed finishes the branch or moves to the next restored checkpoint. At the end of the trace, Play changes to **Replay from start**.

Select the step counter to open the **Trace navigator**. Jump to a step, replay from the start or go to the end of the current branch or the whole search. Filter the list by event or enter a state number to see its visits. Use ↑, ↓, Home and End inside the list and Enter to jump. Numbers below the slider count nearby marks. The navigator lists their individual steps.

For three or more ordinary branches, **Compare** shows two paths at their first different choice. Try `1+2+3+4+5+6` in **Ambiguous arithmetic**. Compare branches 1 and 42, then choose **Show these two**. The slider still covers all 42 branches. **Change pair → Show all branches** restores the list. The unpinned list compares each path with branch 1 and branch 1 with branch 2. Recovery has separate controls for saved stacks and results.

In **Ambiguous arithmetic**, select **Branch 2** to compare the other grouping. Choose **Show split** to try shifting or reducing at the star.

In **Ambiguous arithmetic**, open **Edit precedence**. Select `%left '+' '*';` to reduce first and get `(2+3)*4`, or `%right '+' '*';` to shift first and get `2+(3*4)`. Both operators share one level. Each button changes the declaration in the editor and runs the parser again. **Both trees** restores the original grammar. The comparison works with three single digits joined by `+` or `*` and hides when you customize the grammar.

To give multiplication higher [precedence](../SYNTAX.md#operator-precedence), put `%left '+';` and then `%left '*';` before the rules. Try `2*3+4` to see how this differs from putting both operators in one `%right` declaration.

## Compare paths in Context

**Context** stays pinned beside the tree while you step through the trace. On phones it appears below playback. **Expand** gives the stack and LR items more space, and **Pin to tree** returns to the live view. Close Context to see your grammar again. Context, Bindings and Recovery share the inspection area. Opening one closes the others.

Choose **Backtracking**, jump to the start and press **Feed** twice. Open **Context** below the tree, or enter `context` in the CLI. After `ab`, the first stack expects only `x`. Across paths the next token can be `x` or `y`. Select the second path to see the stack containing `B`. The stack label `B@N` means the parser entered state N on `B`.

- **Next on this stack** follows viable reductions from the selected step. A reduction may already depend on the next token.
- **All paths** combines the expectations at every shift that reached the same prefix, before acting on the next token. At the empty prefix it uses the start step. A shared prefix needs only one visit until paths split. EOF means the grammar can end here.
- **Restore** links jump to the next untried choice of each pending checkpoint, innermost first. An already explored path still contributes to **All paths** after its checkpoint is gone.

Below the paths, inspect LR items and transitions. **Next visit** jumps to the next occurrence of this state. **Pause here during playback** marks its visits on the timeline. Manage all breakpoints in the trace navigator. They survive reruns with different input and reset when you change the grammar or table.

## Read a railroad diagram

Expand **Grammar** and choose **Diagram → Railroad** to see the current rules before parsing. Underlined names open the referenced rule. **Go to source** selects the current rule in the editor. To preview another file, use **Open .rustylr** inside the diagram or drop it there. Choose **Use in parser** to import it, or close the preview to keep your current position.

To open a written rule from a tree, focus its node and press **D**. On touch screens, open **Bindings**, select the nonterminal and choose **Diagram**. This shortcut requires a source declaration. Generated helpers have no separate diagram. The back arrow beside **Rule** retraces your choices within the diagram. Closing it returns to the same tree step.

In **Analyze** and **Compare lookahead**, choose **Diagram** beside a competing action. A shift may serve several rules. Expand **Diagrams** to choose one. Closing the diagram returns to that action, while **Go to source** takes you to the grammar editor.

Follow a track from the left dot to the right. Each row is an alternative. Groups can contain nested choices. The return arrow shows repetition, including the separator for [lists](../SYNTAX.md#repetition-and-lists). The text below shows the patterns from the rule.

![The List rule has an empty path and a loop around a parenthesized recursive reference.](railroad.png)

Try **Balanced parentheses**. The upper track matches the empty string (`ε`). On the lower track, the inner `List` lets you nest a pair, as in `(())`. Take the return arrow to add another pair, as in `()()`. The loop represents the final `List` in the production printed below the diagram.

The diagram folds a two-alternative rule into a loop when one alternative starts or ends with a reference to itself and the other contains none. References at both ends, as in `Expr '+' Expr`, stay explicit. Compare **Ambiguous arithmetic** under `%left` and `%right`. The diagram shows the same written alternatives in both cases. The parse tree shows the grouping chosen for the current input and branch.

## Follow rule dependencies

Choose **Grammar → Diagram → Dependency graph**. Both diagrams share the **Rule** selector. Follow a node or a name in the side panel and switch to **Railroad** to read that rule. These views use the current editor text or the file being previewed. No sample ID, input or successful parse is required.

Try **Examples → JSON** and select `Value`. An arrow from A to B means that a production of A uses B. The array path goes from `Value` through `Array`, `Elements` and `Element` back to `Value`. This is indirect recursion. The opening bracket prevents left recursion. Select `Members` to see a direct self-reference as well.

![The JSON graph shows two paths back to Value, through an array and through an object.](dependencies.png)

| View | What it shows |
|---|---|
| **Selected path** | One shortest path from the start and all rules mutually reachable with the selection. For the start or a component with just one rule, this also includes its direct dependencies. |
| **Direct** | One step in both directions. Repeated references between a pair of rules share one arrow. |
| **All rules** | The entire source graph, including rules unreachable from this start. |
| **Group recursive rules** | Each strongly connected component (SCC) becomes a single node. Internal edges disappear. Select a group marked `+N` to expand it. |
| **Left recursion** | Calls possible before consuming a token, including calls after a prefix that can derive the empty string. Purple cycles indicate left recursion. LR grammars can use it. |

For multiple starts, **From** changes the graph's entry point without rerunning the parser. The side panel shows when a rule is unreachable. Use the zoom buttons and scroll to explore a large drawing. **Fit graph** restores the overview. A single drawing is limited to 500 nodes and 1,500 edges. For larger views, choose another rule or narrow the view. The limit applies after computing reachability and recursion.

Tab to the selected node. The arrow keys visit nodes in row order. **Home** and **End** move to the first and last nodes. **Enter** follows a reference or expands a group. On phones, change the view in the selector above the graph. The shortest path and direct references appear before the expandable alternatives and cycles.

In **Alternatives**, underlined names mark the exact calls possible before the first token. In `Expr: Expr '+' Expr | 'n';` only the first `Expr` on the right is underlined. A crossed-out name inside [zero repetitions](../SYNTAX.md#counted-repetition) remains navigable but contributes no edge. **Generated helpers** lists the internal patterns used by the selected rule. A helper may refer to itself to implement repetition without making the source rule directly recursive.

The graph describes the grammar before precedence, Rust actions or an input choose a branch. It cannot establish a conflict or ambiguity. Use [Analyze](#analyze-a-grammar) for diagnostics.

## Scope

**Syntax rejected** means the completed search found no matching path. **Grammar error** links to the reported line when available. **Input error** lets you select an unknown token name. **Trace limit reached** and **Analysis limit reached** leave the outcome unknown. Shorten the input or simplify the grammar and run again.

The Playground uses the same Rust syntax engine as the CLI through WebAssembly. The tree uses the selected LR table with precedence applied. Input replay also walks the selected optimized table. It never compiles or runs Rust supplied in the grammar. Token matchers, reduce actions and `%merge` actions are inactive. The unoptimized tree models [panic recovery](#follow-error-recovery). Context describes the syntax paths explored. Hitting a search limit stops the trace before reporting any prefix results. Semantic rejection, synthesized values and optimizations can change the behavior of a generated parser. Check the full grammar with `rustylr --analyze --optimize none example.rustylr` using the [RustyLR CLI](../rusty_lr_executable/README.md).

Full files use `%%` and `%tokentype`. A fragment without `%%`, `%tokentype` or `%token` defaults to `char`.

The file limit is 1 MiB with up to 64 nested token groups in the grammar body. The viewer builds the trace up front so you can revisit branches. Trace limits include 256 input tokens, 2,048 steps, 64 branches, 160 stack entries and 64 tree levels at `none`. The optimized trace permits up to 320 levels to retain folded items. The step and branch limits apply independently to each replay column. Generated Rust parsers [explore alternatives on demand](../README.md#lazy-backtracking).

Expected token searches stop after 200,000 stack visits per session. The browser runs each request in a fresh worker with a 15-second timeout and 256 MiB of WebAssembly memory. If analysis hits a limit, try a smaller grammar or input.

## Rebuild the browser engine

The [WASM adapter](wasm/src/lib.rs) compiles the [shared Rust module](../rusty_lr_executable/src/playground/mod.rs) for the browser. Build the compressed `engine.wasm.js` locally before opening `playground/index.html`, and rebuild it after changing parsing or grammar analysis. It is a generated file. No local server is required. From the repository root, run these commands with stable Rust, Python 3 and Node.js 22 or newer.

```sh
rustup target add wasm32-unknown-unknown
python3 playground/build_wasm.py
python3 playground/build_cli.py
cargo build -p rustylr
node --test playground/links.test.js playground/parser.test.js playground/parity.test.js playground/bindings.test.js playground/recovery.test.js playground/cases.test.js
```

The [CLI packager](build_cli.py) embeds the same UI and WASM into the executable package so `cargo install rustylr` works without Python, Node or the WebAssembly target. Regenerate the viewer and its name together after changing web assets or the shared engine. Use `python3 playground/build_cli.py --check` with the same WASM build to verify them. CI uses `--check-ui` to compare the frontend and bundle name across compiler versions. With Playwright and Chromium installed, run `node playground/check-links.cjs` to open the generated documents offline and round-trip a recovery position.

The WASM build refreshes the [sample catalog](../rusty_lr_executable/src/playground/samples.json) from [guided examples](guided.json) and `git ls-files "*.rustylr"`. New tracked grammars appear on rebuild. Add a suggested input in [build_samples.py](build_samples.py) and a start symbol if needed. For a native-only update, run `python3 playground/build_samples.py` before building the CLI. Use `--check` to detect stale sources. Opening a private file in the browser never adds it to the catalog.

The [Pages workflow](../.github/workflows/playground.yml) tests the CLI and browser together on relevant pull requests. Set **Settings → Pages → Source** to **GitHub Actions** once. On `main`, changes to the web assets, WASM engine, shared Rust sources, sample catalog or site build trigger a build and deployment. [CI](../CONTRIBUTING.md#check-a-change) skips the native tests after a verified PR merge. Use **Run workflow** on `main` to retry a deployment.

The parity test compares bundled sources, paired replays and optimization reports for all three target levels. It also checks all three planning modes on every bundled input at `balanced`. It checks analysis, diagrams and empty-input traces for every tracked grammar, plus complete sessions and generator state listings at all four levels on selected inputs. Set `RUSTYLR_CLI` to the binary path if you use a custom target directory.

## Verification

Run `node playground/check-profile.cjs` with Playwright for the profile dialog, input weights, shared examples, list navigation, edit scopes and independent copies at desktop and phone widths.

Run `node --test playground/cases.test.js` for grouping, order and input modes. Use `node playground/check-cases.cjs` with Playwright to check saved baselines, copies, cancellation and small screens.

Run `node playground/check-share.cjs` in Playwright for shared branch positions, local files and clipboard fallback. With Bash and the debug CLI available, run `node playground/check-commands.cjs` to exercise fixed command fixtures.

Run `node playground/check-diagrams.cjs` with Playwright to check graph navigation, source links, independent previews and focus restoration. Pass a screenshot directory to regenerate the diagram images.

Run `node playground/check-replay.cjs` with Playwright for differences, inspection with recovery off and mobile playback.

Run `node --test playground/links.test.js playground/parser.test.js playground/bindings.test.js playground/recovery.test.js` with Node.js 22 or newer from the repository root. With Playwright and Chromium available, run `node playground/check-bindings.cjs` for offline desktop and simulated touch checks. Supply a screenshot directory as an optional argument. Run `node playground/check-trace.cjs` for playback, breakpoints, branch pairs and keyboard navigation. Run `node playground/check-inspection.cjs` to verify live Context, inspection tools and responsive layout. Run `node playground/check-editor.cjs` for large files, source navigation, keyboard insertion and Reset. Run `node playground/check-discovery.cjs` to exercise search, same-name files and the guide. Run `node playground/check-diagnostics.cjs` for current-input links and `node playground/check-states.cjs` for transitions, table origins and navigation failures. Set `CHROME_PATH` to use a local Chrome executable. For UI changes, open the page at desktop and phone widths. Switch branches, try a split, select each arithmetic grouping, scrub through a restore and set a state breakpoint. Edit both fields and check keyboard navigation. Refresh [the preview](preview.png) from the initial desktop view if it changes.

Open the calculator above through both the picker and a drop. Inspect a state, follow a diagnostic to its rule and download an edited copy. Switch files and check that both edits and input survive. Check the [JSON grammar](../example/json/src/parser.rustylr) for nested groups, ranges and separated lists. Try a long name alongside a short alternative, scroll horizontally and reopen at the start. Drop an invalid file, then reopen a valid one. Verify that closing a preview leaves the editor intact.
