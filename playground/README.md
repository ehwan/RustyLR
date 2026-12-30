# RustyLR Playground

Open [index.html](index.html) from a local checkout in a modern browser. Keep the files in this directory together. The page works offline without a build, server or package install.

![The two parse trees for 2+3*4 are available as branches. The selected branch reduces the addition first.](preview.png)

Select **Branch 2** to compare the other grouping. Choose **Show split** to try shifting or reducing at the star.

In **Ambiguous arithmetic**, select `%left '+' '*';` to reduce first and get `(2+3)*4`, or `%right '+' '*';` to shift first and get `2+(3*4)`. Both operators share one level. Each button changes the declaration in the editor and runs the parser again. **Both trees** restores the original grammar. The comparison works with three single digits joined by `+` or `*` and hides when you customize the grammar.

To give multiplication higher [precedence](../SYNTAX.md#operator-precedence), put `%left '+';` and then `%left '*';` before the rules. Try `2*3+4` to see how this differs from putting both operators in one `%right` declaration.

In the **Backtracking** example, select the rejected branch and step forward to watch the stack and input position rewind.

## Read a railroad diagram

Expand **Grammar** and choose **Diagram** to see the current rules, even before running the parser. Start at the left dot and follow one track to the right. Quoted characters and ranges each match one character. Select an underlined nonterminal to open its rule or use the **Rule** menu. The diagram starts at `%start` each time you open it.

![The List rule has an empty path and a loop around a parenthesized recursive reference.](railroad.png)

Try **Balanced parentheses**. The upper track matches the empty string (`ε`). On the lower track, the inner `List` lets you nest a pair, as in `(())`. Take the return arrow to add another pair, as in `()()`. The loop represents the final `List` in the production printed below the diagram.

The diagram folds a two-alternative rule into a loop when one alternative starts or ends with a reference to itself and the other contains none. References at both ends, as in `Expr '+' Expr`, stay explicit. Compare **Ambiguous arithmetic** under `%left` and `%right`. The diagram shows the same written alternatives in both cases. The parse tree shows the grouping chosen for the current input and branch.

## Scope

The playground simulates canonical LR(1) parsing for a small character-based subset of [RustyLR syntax](../SYNTAX.md). See **Guide** in the page for accepted syntax, search order and limits. It never compiles or executes Rust. It builds the full bounded trace up front, so the timeline can explore both successful and failed paths. RustyLR itself [explores alternatives on demand](../README.md#lazy-backtracking).

To check a complete grammar with the [RustyLR CLI](../rusty_lr_executable/README.md), save it as `example.rustylr` and run `rustylr --analyze --optimize none example.rustylr`. Optimizations can eliminate branches in the generated parser.

## Verification

Run `node --test playground/parser.test.js` with Node.js 22 or newer from the repository root. For UI changes, open the page at both desktop and phone widths, switch branches, try a split, select each arithmetic grouping, return to **Both trees**, scrub through a restore and edit both fields. Check keyboard navigation and refresh [the preview](preview.png) from the initial desktop view if it changes.

In **Diagram**, follow a rule with the keyboard and check the **Balanced parentheses** loop in forced colors. Try a long name alongside a short alternative, scroll horizontally and reopen at the start. Introduce an undefined name and fix it. Reopen after each edit to check that the diagram follows the editor.
