# Changelog

All notable changes to the "RustyLR LSP" extension will be documented in this file.

## 0.1.0

- First public release of RustyLR LSP language support!
- Published as a preview extension while the language server continues to evolve.
- Fully integrated with the `rustylr lsp` language server:
  - **Syntax Highlighting (Semantic Tokens):** Distinct syntax coloring for terminals, non-terminals, directives, bindings, location bindings, and variables.
  - **Diagnostics:** Inline warning and error reporting directly in the editor.
  - **Code Actions:** Quick-fix actions to suppress warnings with `%allow` directives.
  - **Formatting:** Code formatting and indentation support for rule definitions and reduce actions.
  - **Go to Definition:** Jump directly to token declarations, production definitions, and precedence definitions.
  - **Find References:** Find all usages of terminals, non-terminals, and precedence symbols across the grammar document.
  - **Hover Tooltips:** Interactive documentation tooltips for keywords, patterns, and variables.
  - **Inlay Hints:** Inline type hints for grammar patterns and reduce actions.
  - **Auto-Completion:** Intelligent suggestions for symbols, directives, variables, and locations.

## 0.1.1

- Bug fixes: Check only the major number when checking for rustylr version compatibility.

## 0.1.3

- Security: Updated `brace-expansion` to 5.0.9 to address CVE-2026-14257.

## 0.1.4

- Security: Updated `vscode-languageclient` to 12.0.0 (`minimatch` 11.0.12, `brace-expansion` 5.1.4) to address CVE-2026-102276, CVE-2026-102277, CVE-2026-102278, CVE-2026-118764, and CVE-2026-140006.
- Updated minimum VS Code engine requirement to `^1.91.0` to match `vscode-languageclient` 12.0.0.

## 0.2.0

- RustyLR LSP now requires the `rustylr` 2.x CLI for RustyLR 5. Run `cargo install rustylr --version 2.0.0 --locked` to update the language server.
- Updated the bundled `semver` dependency to 7.8.6.
