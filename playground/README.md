# RustyLR Playground

Open [index.html](index.html) from a local checkout in a modern browser. Keep the files in this directory together. The page works offline without a build, server or package install.

![The two parse trees for 2+3*4 are available as branches. The selected branch reduces the addition first.](preview.png)

Select **Branch 2** to compare the other grouping. Choose **Show split** to try shifting or reducing at the star.

In **Ambiguous arithmetic**, select `%left '+' '*';` to reduce first and get `(2+3)*4`, or `%right '+' '*';` to shift first and get `2+(3*4)`. Both operators share one level. Each button changes the declaration in the editor and runs the parser again. **Both trees** restores the original grammar. The comparison works with three single digits joined by `+` or `*` and hides when you customize the grammar.

To give multiplication higher [precedence](../SYNTAX.md#operator-precedence), put `%left '+';` and then `%left '*';` before the rules. Try `2*3+4` to see how this differs from putting both operators in one `%right` declaration.

In the **Backtracking** example, select the rejected branch and step forward to watch the stack and input position rewind.

The playground simulates canonical LR(1) parsing for a small character-based subset of [RustyLR syntax](../SYNTAX.md). See **Guide** in the page for accepted syntax, search order and limits. It never compiles or executes Rust. It builds the full bounded trace up front, so the timeline can explore both successful and failed paths. RustyLR itself [explores alternatives on demand](../README.md#lazy-backtracking).

To check a complete grammar with the [RustyLR CLI](../rusty_lr_executable/README.md), save it as `example.rustylr` and run `rustylr --analyze --optimize none example.rustylr`. Optimizations can eliminate branches in the generated parser.

## Verification

Run `node --test playground/parser.test.js` with Node.js 22 or newer from the repository root. For UI changes, open the page at both desktop and phone widths, switch branches, try a split, select each arithmetic grouping, return to **Both trees**, scrub through a restore and edit both fields. Check keyboard navigation and refresh [the preview](preview.png) from the initial desktop view if it changes.
