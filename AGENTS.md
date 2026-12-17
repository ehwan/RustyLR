# RustyLR Repository Agent Instructions

This file is for AI agents modifying or contributing to the RustyLR repository.

## 1. Keep Documentation Synchronized

Whenever a change is made to the parser generator's specifications, APIs, or runtime behavior, update the corresponding documentation files immediately:
- `README.md`
- `SYNTAX.md`
- `GLR.md`
- `AGENTS.md` and `.agents/skills/rustylr-invariants/SKILL.md` (when workflow rules or runtime, generator, or compatibility invariants change)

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

Before modifying parser runtime code, table/code generation, GLR/DFS/BFS contexts, error/panic-mode semantics, grammar normalization/optimizations, version compatibility, or examples, read the `rustylr-invariants` skill at [.agents/skills/rustylr-invariants/SKILL.md](.agents/skills/rustylr-invariants/SKILL.md).

Report lookahead bounds only for a specific state, terminal and pair of actions. Cover all incoming stacks with shared histories and count the current terminal. Require a reachable shared entry, repeatable stack operations and accepting continuations on both sides before reporting unbounded common prefixes. Never infer unboundedness from an abstract cycle or a finite bound from partial saturation. For unknown results, report the prefix search stop reason only if no later proof resolves the pair. Keep representative counterexamples separate from proofs and skip example generation on normalization trial tables. Filter suppressed GLR cells before grouping. Key severity, coverage and examples by the full diagnostic group including its backtrace. Replay competing derivations on a common input with an accepting continuation before confirming ambiguity. Compare DFS order within each pair. Report confirmed ambiguity as a warning, unknown or unbounded lookahead as a note and bounded examples as hints. Keep pair search budgets independent of the display cap. Preserve late ambiguities and flag incomplete coverage. Attribute a conflict to LALR merging only when every source state was conflict-free on that token. Preserve native conflicts in mixed groups. Keep intentional DFS ordering visible. Macros and build scripts default to one summary per grammar with the highest priority group and its suppression directive. Preserve per-group output on request. Keep CLI and LSP details, DFS order and suppression targets aligned using the grammar fixtures in `example/diagnostics`.

Validate productivity for every start before optimization, including under `%nooptim;`. Preserve unit productions on paths to zero-consuming cycles. Check for cyclic reductions on the same lookahead after precedence resolution, including cells with a single action. Keep optional expansion ahead of GLR cycle validation and recheck trial tables.

GLR may rewrite only generated, action-free, valueless single-terminal repetitions with at most one terminal separator after checking their LR states in both original and trial tables. Exclude helpers in conflicting states and participants in resolved conflicts. Revalidate remaining candidates after partial rollback. Preserve right recursion under `%nooptim;`, for custom location merges, and when a state inside the repetition can shift or reduce on `error`. Default locations and standard integer ranges allow regrouping. Restrict GLR folds to verified generated terminal helpers for discarded runs, vector construction and optional values. Account for the separator when appending across a shared prefix. Keep direct shifts, planned shifts and DFS checkpoint simulation consistent across shared stack segments.
