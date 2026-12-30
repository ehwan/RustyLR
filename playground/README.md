# RustyLR Playground

Open [index.html](index.html) from a local checkout in a modern browser. Keep the files in this directory together. The page works offline without a build, server or package install.

![The two parse trees for 2+3*4 are available as branches. The selected branch reduces the addition first.](preview.png)

Select **Branch 2** to compare the other grouping. Choose **Show split** to try shifting or reducing at the star. In the **Backtracking** example, select the rejected branch and step forward to watch the stack and input position rewind.

The playground simulates canonical LR(1) parsing for a small character-based subset of [RustyLR syntax](../SYNTAX.md). See **Guide** in the page for accepted syntax, search order and limits. It never compiles or executes Rust. It builds the full bounded trace up front, so the timeline can explore both successful and failed paths. RustyLR itself [explores alternatives on demand](../README.md#lazy-backtracking).

To check a complete grammar with the [RustyLR CLI](../rusty_lr_executable/README.md), save it as `example.rustylr` and run `rustylr --analyze --optimize none example.rustylr`. Optimizations can eliminate branches in the generated parser.

## Verification

Run `node --test playground/parser.test.js` with Node.js 22 or newer from the repository root. For UI changes, open the page at both desktop and phone widths, switch branches, try a split, scrub through a restore and edit both fields. Check keyboard navigation and refresh [the preview](preview.png) from the initial desktop view if it changes.
