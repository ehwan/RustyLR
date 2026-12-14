# RustyLR Repository Agent Instructions

This file is for AI agents modifying or contributing to the RustyLR repository.

## 1. Keep Documentation Synchronized

Whenever a change is made to the parser generator's specifications, APIs, or runtime behavior, update the corresponding documentation files immediately:
- `README.md`
- `SYNTAX.md`
- `GLR.md`
- `AGENTS.md` (when runtime, generator, or compatibility invariants change)

## 2. Document Syntax Changes

When new grammar productions, directives, pattern operators, or reduce action features are introduced:
- Add a detailed explanation with examples inside [SYNTAX.md](SYNTAX.md).
- Match the formatting, tone, and organization of the existing syntax reference.
- Preserve exact header anchor names referenced as diagnostic URLs in code, especially from [rusty_lr_parser/src/parser/parser.rustylr](rusty_lr_parser/src/parser/parser.rustylr).

## 3. Verify and Bootstrap

After implementation work or documentation refactoring, run:

```bash
./scripts/bootstrap_test.sh
```

This verifies that the parser compiles its own grammar correctly, checks generated output identity, compiles example crates, and runs workspace tests.

## 4. Comments and Tests

When modifying code:
- Add comments only where they explain purpose, design rationale, or non-obvious behavior.
- Add unit or integration tests for new functionality.

## 5. External Link Validity

When adding or modifying Markdown files, ensure external links referenced from `rusty_lr_parser/src/parser/parser.rustylr` and `rusty_lr_buildscript/src/lib.rs` remain valid and reachable.

## 6. Pull Requests

When asked to write a pull request:
- Write the PR title and description in clean, professional English.
- Output the content inside raw Markdown blocks so it can be pasted directly.

## 7. Implementation Plans

If an implementation plan artifact is created, also print the full plan directly in chat because some WSL displays may not render the artifact correctly.

## 8. Terminology Alignment

When modifying code, comments, or documentation, use formal terminology based on Programming Language Theory, Theory of Computation, and Type Theory for internal logic. Prefer terms such as `Symbol` and `Production` internally.

For user-facing Bison-inspired syntax, keep familiar Bison terminology such as `%token` and `%tokentype`.

## 9. Keep LSP Synchronized with Grammar Changes

Whenever changes are made to the grammar syntax, directives, patterns, or variables:
- Update the LSP implementation in `rusty_lr_executable/src/lsp` to fully support and recognize the updated grammar.
- Ensure that semantic tokens, hover information, completions, inlay hints, and diagnostic handling are kept aligned with the new grammar specifications.

## 10. Runtime, Generator, and Example Invariants

Keep the following design constraints and runtime behaviors consistent across code, tests, and documentation:

- **Rust Toolchain & Versioning:** RustyLR targets Rust 2024 (MSRV 1.85+). Generated parsers embed an internal generator version; `rusty_lr` accepts compatible major/minor versions (ignoring patch) and panics on mismatches during context creation. Keep CLI/runtime release compatibility guidance visible in examples. The VSCode LSP extension (`ehwan.rustylr-lsp`) runs `rustylr lsp` and treats matching major versions as compatible.
- **Examples & CLI Usage:** When writing parser examples, tests, or documentation in this repository, prefer RustyLR grammar files with the `rustylr` CLI and generated `<Start>Context` types over hand-written parser loops for non-trivial syntax.
- **Generated Contexts:** Downstream code uses `<Start>Context`. For `%glr;` grammars, RustyLR emits `<Start>Context` (alias of `<Start>DfsContext`, `rusty_lr::parser::nondeterministic::DfsContext`), `<Start>DfsContext`, and an optional `<Start>BfsContext` (`rusty_lr::parser::nondeterministic::BfsContext`), all sharing the same tables. The default `<Start>DfsContext` advances one active branch with lazy checkpointing (zero buffering/cloning on deterministic spans without checkpoints), `feed() -> Result<(), ParseError>`, `discard_branch() -> Option<UserData>`, single-result `accept()`, BFS-equivalent `ParseError`/`NoAction`/panic-mode semantics, per-`(state, term)` `ShiftReduceOrder` (`ShiftFirst` for greedy quantifiers `*`/`+`/`?`/`$sep(..., *)`/`$sep(..., +)` vs `ReduceFirst` default and lazy quantifiers `*?`/`+?`/`??`/`$sep(..., *?)`/`$sep(..., +?)`), and pure-CFG `&self` queries (`can_feed`, `can_accept`, `can_panic`, `expected_token`). `<Start>BfsContext` advances all branches in lockstep and provides `accept_all()`, `FeedSuccess::errors`, and multi-branch inspection APIs.
- **Error & Context Lifecycle Semantics:**
  - `NoAction` means the CFG cannot consume the lookahead terminal, leaves the stack unchanged, and is the only failure kind that can enter panic-mode recovery.
  - `ReduceAction` means the terminal was grammatically feedable but a reduce action returned `Err`; it is a semantic failure, never a panic-mode recovery trigger.
  - Deterministic `NoAction` leaves the context reusable; deterministic `ReduceAction` moves user data into the error and consumes the context (subsequent `feed()`/`accept()` returns `ParseError::ConsumedContext`).
  - `accept()`/`accept_all()` borrow mutably: `NoAction` can be retried after more input, while success consumes the context.
  - In GLR mode, `ParseError::branch_errors` stores per-branch `NoAction { state, userdata }` or `ReduceAction { state, source, userdata }`. If no branch survives, `NoAction` branches are restored for reuse and consumed branches are reported; subsequent calls return consumed-context errors only if no reusable branch remains. In BFS mode (`<Start>BfsContext`), a successful `feed()` may also return pruned sibling branch errors via `FeedSuccess::errors`.
- **Traits & Diagnostics Inspection:**
  - Generated contexts implement `Clone` when token types, semantic values, and user data implement `Clone` (also required for GLR branch-local user data).
  - Context `Debug` output reports parser stack state and user data with an implicit root parser state, grouped by active branch in GLR mode. Use explicit tree APIs (`to_tree_list()`/`to_tree_lists()`) when the `tree` feature is enabled.
- **Grammar Normalization & Debugging:**
  - In GLR grammars, safe unobserved auto-generated `P?` occurrences may be expanded to avoid zero-consuming reduce cycles; unexpandable nullable cycles must report generation errors with rewrite guidance.
  - `%nooptim;` disables grammar and parser-table optimization passes (including linear terminal-shift chain compression and deterministic auto-generated pure pattern reduce-state folding via `FoldAction`, which is also disabled in `%glr;` mode) for debugging while mandatory GLR correctness normalizations may still run.
  - Deterministic valueless repetitions (`P+`, `P*`, `$sep(..., +/*)`) desugar to left-recursive `PlusLeft` rules for O(1) LR stack depth and `InitEmpty`/`AppendEmptyLoop` folding; `%glr;` preserves right-recursive `PlusRight` desugaring for greedy/lazy `ShiftReduceOrder` boundaries.
  - Recovery rules using `error` may need `error` included in precedence declarations to resolve shift/reduce conflicts. Use `rustylr --state <grammar-file>` to inspect parser states.
