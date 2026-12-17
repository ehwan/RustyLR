---
name: rustylr-invariants
description: >-
  RustyLR runtime, parser generator, GLR (DFS/BFS), error/context lifecycle,
  grammar normalization, conflict diagnostics, and example/versioning invariants. Use this skill
  whenever modifying parser runtime code, table/code generation, GLR/DFS/BFS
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
- For every start symbol, RustyLR emits `<Start>Context` (alias of `<Start>DfsContext`, `rusty_lr::parser::nondeterministic::DfsContext`), `<Start>DfsContext`, and `<Start>BfsContext` (`rusty_lr::parser::nondeterministic::BfsContext`), all sharing the same tables.
- The default `<Start>DfsContext` advances one active branch with lazy checkpointing (zero buffering/cloning on deterministic spans without checkpoints), `feed() -> Result<(), ParseError>`, `discard_branch() -> Option<UserData>`, single-result `accept()`, BFS-equivalent `ParseError`/`NoAction`/panic-mode semantics, per-`(state, term)` `ShiftReduceOrder` (`ShiftFirst` for greedy quantifiers `*`/`+`/`?`/`$sep(..., *)`/`$sep(..., +)` vs `ReduceFirst` default and lazy quantifiers `*?`/`+?`/`??`/`$sep(..., *?)`/`$sep(..., +?)`), and pure-CFG `&self` queries (`can_feed`, `can_accept`, `can_panic`, `expected_token`).
- `<Start>BfsContext` advances all branches together on each token and provides `accept_all()`, `FeedSuccess::errors`, and multi-branch inspection APIs.

## Error & Context Lifecycle Semantics

- `NoAction` means the CFG cannot consume the lookahead terminal, leaves the stack unchanged, and is the only failure kind that can enter panic-mode recovery.
- `ReduceAction` means the terminal was grammatically feedable but a reduce action returned `Err`; it is a semantic failure, never a panic-mode recovery trigger.
- Benchmark-only deterministic `NoAction` leaves the context reusable; deterministic `ReduceAction` moves user data into the error and consumes the context (subsequent `feed()`/`accept()` returns `ParseError::ConsumedContext`).
- `accept()`/`accept_all()` borrow mutably: `NoAction` can be retried after more input, while success consumes the context.
- In generated DFS and BFS contexts, `ParseError::branch_errors` stores per-branch `NoAction { state, userdata }` or `ReduceAction { state, source, userdata }`. If no branch survives, `NoAction` branches are restored for reuse and consumed branches are reported; subsequent calls return consumed-context errors only if no reusable branch remains.
- In BFS mode (`<Start>BfsContext`), a successful `feed()` may also return pruned sibling branch errors via `FeedSuccess::errors`.
- Recovery rules using `error` may need `error` included in precedence declarations to resolve shift/reduce conflicts. Use `rustylr --analyze <grammar-file> --state 0` to inspect parser states.

## Traits & Diagnostics Inspection

- Parsing requires `Clone` for tokens, stored semantic values and user data. The deterministic implementation is retained for benchmark comparisons.
- Context `Debug` output reports parser stack state and user data with an implicit root parser state, grouped by active branch. Use explicit tree APIs (`to_tree_list()`/`to_tree_lists()`) when the `tree` feature is enabled.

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
- Benchmark-only deterministic valueless repetitions (`P+`, `P*`, `$sep(..., +/*)`) desugar to left-recursive `PlusLeft` rules for O(1) LR stack depth and `InitEmpty`/`AppendEmptyLoop` folding.
- GLR may rewrite only generated, action-free, valueless single-terminal repetitions with at most one terminal separator after checking their LR states in both original and trial tables.
- Exclude helpers in conflicting states and participants in resolved conflicts. Revalidate remaining candidates after partial rollback.
- Preserve right recursion under `%nooptim;`, for custom location merges, and when a state inside the repetition can shift or reduce on `error`. Default locations and standard integer ranges allow regrouping.
- Restrict GLR folds to verified generated terminal helpers for discarded runs, vector construction and optional values. Account for the separator when appending across a shared prefix.
- Keep direct shifts, planned shifts and DFS checkpoint simulation consistent across shared stack segments.
