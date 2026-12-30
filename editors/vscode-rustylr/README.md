# RustyLR LSP

Edit [RustyLR](https://github.com/ehwan/RustyLR) grammars in VS Code. The extension runs `rustylr lsp` to check your grammar as you type.

## Getting started

1. Install [RustyLR LSP](https://marketplace.visualstudio.com/items?itemName=ehwan.rustylr-lsp) from the Marketplace, or enter `ext install ehwan.rustylr-lsp` in VS Code Quick Open.
2. Run `cargo install rustylr` in a terminal. Make sure VS Code can find `rustylr` on your `PATH`.
3. Open a `.rustylr` file or a file named `rustylr.rs`. The language server starts automatically.

Try hovering over a symbol to see its type and definition. Use **Go to Definition** to jump to a rule and **Find All References** to see where the grammar uses it. Press **F2** on a grammar symbol to [rename it in the current file](https://github.com/ehwan/RustyLR/blob/main/rusty_lr_executable/README.md#rename-symbol).

## Working with a grammar

- **Browse the grammar (unreleased CLI).** Expand a rule in **Outline** to jump to an alternative, or press **Ctrl+Shift+O** (**Cmd+Shift+O** on macOS) and type a name to [find a declaration](https://github.com/ehwan/RustyLR/blob/main/rusty_lr_executable/README.md#document-symbols).
- **Read a conflict.** Diagnostics show competing actions, examples and the order the parser tries them. [Check what the report means](https://github.com/ehwan/RustyLR/blob/main/example/diagnostics/README.md#reading-conflict-diagnostics) before using a quick fix to add `%allow`.
- **Resolve a numeric block.** On an [ambiguous repetition](https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#counted-repetition) warning, use **Quick Fix** to choose a numeric reduce action or an explicit repetition count.
- **Correct a substitution.** Use **Quick Fix** on a [misspelled substitution](https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#substitution-errors) to replace just the highlighted reference, such as `$Exrp` with `$Expr`.
- **Make an inferred type explicit.** Place the cursor on `_` in `Call(_)` and choose **Refactor** to [insert the inferred result type](https://github.com/ehwan/RustyLR/blob/main/rusty_lr_executable/README.md#make-an-inferred-result-type-explicit).
- **Write an action.** Completion suggests symbols, directives and bindings. Semantic highlighting distinguishes values, locations and substitutions. Inlay hints show inferred types and reduce actions.
- **Trace a nonterminal (unreleased CLI).** Run **Show Call Hierarchy** on its name to [explore incoming and outgoing calls](https://github.com/ehwan/RustyLR/blob/main/rusty_lr_executable/README.md#call-hierarchy).
- **Format the file.** Run **Format Document** to align directives, productions and action bodies.

## Extension settings

The default configuration uses automatic server discovery. To select a specific executable, set both the command and its arguments in `settings.json`.

```json
{
  "rustylr.server.command": "/path/to/rustylr",
  "rustylr.server.args": ["lsp"]
}
```

| Setting | Purpose |
| --- | --- |
| `rustylr.server.command` | Path to the server executable. Leave empty for automatic discovery. |
| `rustylr.server.args` | Arguments for a custom command. Use `["lsp"]` when pointing at `rustylr`. |
| `rustylr.server.cwd` | Working directory for the server process. |
| `rustylr.server.documentPatterns` | File globs for the server. Defaults to `**/*.rustylr` and `**/rustylr.rs`. |
| `rustylr.semanticTokens.enabled` | Enable semantic highlighting. Defaults to `true`. |

To include [FIRST, FOLLOW and nullability in nonterminal hovers](https://github.com/ehwan/RustyLR/blob/main/rusty_lr_executable/README.md#nonterminal-hover) with the unreleased CLI, set the custom command above and use `["lsp", "--grammar-sets"]` for its arguments. Run **RustyLR: Restart Language Server** after changing the settings.

## If the server does not start

Check `rustylr --version` in a terminal. Cargo normally installs binaries in `~/.cargo/bin` on Unix. If VS Code cannot find the executable, use the [custom path settings](#extension-settings) above.

RustyLR LSP 0.2.0 requires the `rustylr` 2.x CLI. The extension accepts minor and patch differences. If you still use `rustylr` 1.x, keep the extension at 0.1.4 until you upgrade the CLI.

Inside the RustyLR repository, automatic discovery checks `target/debug` and `target/release` before `PATH`. If none contains the executable, the extension starts the server through Cargo.
