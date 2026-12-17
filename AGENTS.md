# RustyLR Repository Agent Instructions

## Task-specific skills

Read the relevant skill before working on its topics, including related tests and documentation.

- [rustylr-invariants](.agents/skills/rustylr-invariants/SKILL.md) covers the parser runtime, GLR backtracking, error recovery, grammar validation and optimization, conflict diagnostics, table and code generation, version compatibility and examples.
- [rustylr-benchmark](.agents/skills/rustylr-benchmark/SKILL.md) covers performance measurements, comparisons between revisions and benchmark maintenance.

## Documentation

Update the affected documentation alongside specification, API or behavior changes. Keep each detailed explanation in one place. Elsewhere, summarize what the reader needs and link to the details.

- [README](README.md) introduces RustyLR, highlights features and walks through a working first parser.
- [SYNTAX](SYNTAX.md) documents grammar files, directives, productions, patterns, reduce actions and error handling. Explain new syntax with examples matching the existing reference.
- [GLR](GLR.md) explains branch exploration, DFS result APIs, recovery across branches and conflict diagnostics. Keep reproducible commands and expected output in [diagnostic examples](example/diagnostics/README.md).
- Keep public API contracts in Rustdoc, shared workflow rules here and implementation constraints in the relevant skill.

Preserve heading anchors used by diagnostics. When editing Markdown, verify that links from [parser.rustylr](rusty_lr_parser/src/parser/parser.rustylr) and [the build script](rusty_lr_buildscript/src/lib.rs) remain reachable and point to the intended sections.

## Implementation and verification

- For grammar syntax, directive, pattern or variable changes, update [the language server](rusty_lr_executable/src/lsp), including semantic tokens, hover, completions, inlay hints and diagnostics.
- Use formal language and type theory terminology internally, such as `Symbol` and `Production`. Keep Bison terminology for user-facing syntax such as `%token` and `%tokentype`.
- Comment on purpose, design rationale and non-obvious behavior. Add unit or integration tests for new functionality.
- After implementation work or documentation refactoring, run `./scripts/bootstrap_test.sh` to check self-hosting, generated output, example grammars and workspace tests.

## Communication

- When asked to write a pull request, provide the title and description in professional English in raw Markdown blocks for copying.
- If you create an implementation plan artifact, also print the full plan in chat for WSL displays that cannot render it.
