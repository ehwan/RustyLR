---
name: rustylr-invariants
description: >-
  RustyLR runtime, parser generator, GLR (DFS), error/context lifecycle,
  grammar normalization, conflict diagnostics, and example/versioning invariants. Use this skill
  whenever modifying parser runtime code, table/code generation, GLR/DFS
  contexts, error handling or panic-mode recovery, grammar normalization or
  optimizations, conflict analysis or reporting, CLI/LSP version compatibility, examples, or related
  documentation.
---

# RustyLR Runtime, Generator, and Example Invariants

Keep the following design constraints and runtime behaviors consistent across code, tests, and documentation.

## Rust Toolchain & Versioning

- RustyLR targets Rust 2024 (MSRV 1.85+).
- Generated parsers embed an internal generator version; `rusty_lr` accepts compatible major/minor versions (ignoring patch) and panics on mismatches during context creation.
- Keep CLI/runtime release compatibility guidance visible in examples.
- The VSCode LSP extension (`ehwan.rustylr-lsp`) runs `rustylr lsp` and treats matching major versions as compatible.

## Examples & CLI Usage

- When writing parser examples, tests, or documentation in this repository, prefer RustyLR grammar files with the `rustylr` CLI and generated `<Start>Context` types over hand-written parser loops for non-trivial syntax.

## Generated Contexts

- Downstream code uses `<Start>Context`.
- RustyLR generates `<Start>Context` as an alias of `<Start>DfsContext` for each start symbol.
- The default `<Start>DfsContext` advances one active branch with lazy checkpointing (zero buffering/cloning on deterministic spans without checkpoints), `feed() -> Result<(), ParseError>`, `discard_branch() -> Option<UserData>`, single-result `accept()`, consistent `ParseError`/`NoAction`/panic-mode semantics, per-`(state, term)` `ShiftReduceOrder` (`ShiftFirst` for greedy quantifiers `*`/`+`/`?`/`$sep(..., *)`/`$sep(..., +)` vs `ReduceFirst` default and lazy quantifiers `*?`/`+?`/`??`/`$sep(..., *?)`/`$sep(..., +?)`), and pure-CFG `&self` queries (`can_feed`, `can_accept`, `can_panic`, `expected_token`).
- `accept_all()` must find the first result eagerly, then lazily enumerate remaining successes in DFS order, including duplicates and conflicts at EOF. Dropping the iterator must skip unvisited branches.

## Error & Context Lifecycle Semantics

- `NoAction` means the CFG cannot consume the lookahead terminal, leaves the stack unchanged, and is the only failure kind that can enter panic-mode recovery.
- `ReduceAction` means the terminal was grammatically feedable but a reduce action returned `Err`; it is a semantic failure, never a panic-mode recovery trigger.
- `accept()`/`accept_all()` borrow mutably: `NoAction` can be retried after more input, while success consumes the context.
- In generated contexts, `ParseError::branch_errors` stores per-branch `NoAction { state, userdata }` or `ReduceAction { state, source, userdata }`. If no branch survives, `NoAction` branches are restored for reuse and consumed branches are reported; subsequent calls return consumed-context errors only if no reusable branch remains.
- Recovery rules using `error` may need `error` included in precedence declarations to resolve shift/reduce conflicts. Use `rustylr --analyze <grammar-file> --state 0` to inspect parser states.

## Traits & Diagnostics Inspection

- Parsing requires `Clone` for tokens, stored semantic values and user data.
- Context `Debug` output reports parser stack state and user data with an implicit root parser state, grouped by active branch. Use explicit tree APIs (`to_tree_list()`) when the `tree` feature is enabled.

## Conflict Diagnostics

- Report lookahead bounds only for a specific state, terminal and pair of actions. Cover all incoming stacks with shared histories and count the current terminal.
- Require a reachable shared entry, repeatable stack operations and accepting continuations on both sides before reporting unbounded common prefixes. Never infer unboundedness from an abstract cycle or a finite bound from partial saturation.
- For unknown results, report the prefix search stop reason only if no later proof resolves the pair.
- Keep representative counterexamples separate from proofs and skip example generation on normalization trial tables.
- Filter suppressed GLR cells before grouping. Key severity, coverage and examples by the full diagnostic group including its backtrace.
- Replay competing derivations on a common input with an accepting continuation before confirming ambiguity. Compare DFS order within each pair.
- Reduce actions can reject only their own branch. Keep pending shifts independent of reduction success and preserve greedy/lazy preferences when changing DFS checkpoint storage.
- Apply `%allow` before `%deny`. Reject visible unresolved GLR conflicts for `%deny conflicts;` and only confirmed ambiguities for `%deny ambiguity;`, even when conflict reporting is disabled.
- By default, report confirmed ambiguity as a warning, unknown or unbounded lookahead as a note and bounded examples as hints.
- Keep pair search budgets independent of the display cap. Preserve late ambiguities and flag incomplete coverage.
- Attribute a conflict to LALR merging only when every source state was conflict-free on that token. Preserve native conflicts in mixed groups. Keep intentional DFS ordering visible.
- Macros and build scripts default to one summary per grammar with the highest priority group and its suppression directive. Preserve per-group output on request.
- Keep CLI and LSP details, DFS order and suppression targets aligned using the grammar fixtures in `example/diagnostics`.

## Grammar Validation

- Validate productivity for every start before optimization, including under `%nooptim;`. Preserve unit productions on paths to zero-consuming cycles. Check for cyclic reductions on the same lookahead after precedence resolution, including cells with a single action. Keep optional expansion ahead of GLR cycle validation and recheck trial tables.
- Safe unobserved auto-generated `P?` occurrences may be expanded to avoid zero-consuming reduce cycles; unexpandable nullable cycles must report generation errors with rewrite guidance.

## Grammar Optimization

- `%nooptim;` disables grammar and parser-table optimization passes (including equivalent-state minimization, linear terminal-shift chain compression, and auto-generated pure pattern reduce-state folding via `FoldAction`) for debugging while mandatory GLR correctness normalizations may still run.
- GLR may rewrite generated, action-free, valueless repetitions of a single terminal or nonterminal with at most one terminal separator after checking the original and trial LR tables. Require a non-nullable nonterminal with no stored semantic value even for `Item!+`. Preserve the left-recursive base node during unit-state bypass so tree flattening retains the first item.
- Exclude helpers in conflicting states and participants in resolved conflicts. Revalidate remaining candidates after partial rollback.
- Preserve right recursion under `%nooptim;`, for custom location merges, and when a state inside the repetition can shift or reduce on `error`. Default locations and standard integer ranges allow regrouping.
- Only terminal shifts may carry folds in the tables. For nonterminal lists, fold adjacent forced reductions only after a successful item action. Record fold candidates in the forced plan and check stack ownership after the item succeeds. Fall back when the list or separator lies outside the exclusive node. Never clone a shared accumulator before the item action.
- Derive DFS list fold storage from the generated semantic value’s `HAS_LIST_FOLDS`. Terminal shift folds alone must leave the forced plan with zero fold slots.
- When deferring intermediate gotos, restore the simulated top before an empty reduction or a conflict. Commit the last successful goto before leaving a local run and report the state below the rejected RHS on failure.
- Keep direct shifts, planned shifts and DFS checkpoint simulation consistent across shared stack segments.
