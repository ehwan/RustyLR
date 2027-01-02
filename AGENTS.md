# RustyLR Repository Agent Instructions

## Task-specific skills

Read the relevant skill before working on its topics, including related tests and documentation.

- [rustylr-invariants](.agents/skills/rustylr-invariants/SKILL.md) covers the parser runtime, depth-first backtracking, error recovery, grammar validation and optimization, conflict diagnostics, table and code generation, version compatibility and examples.
- [rustylr-benchmark](.agents/skills/rustylr-benchmark/SKILL.md) covers performance measurements, comparisons between revisions and benchmark maintenance.

## Research

Before brainstorming, check the [research log](research/README.md) for earlier attempts. If you revisit an idea, explain what has changed. Record useful negative results and unresolved questions there when the investigation ends.

The [backtracking profiler study](research/backtracking-profiler/README.md) covers C examples, DFS preference suggestions and prototypes for the CLI and Playground.

## Documentation

Update the affected documentation alongside specification, API or behavior changes. Keep each detailed explanation in one place. Elsewhere, summarize what the reader needs and link to the details.

- Prefer `parse()` for complete input in examples and documentation. Use `parse_all()` for multiple results and reserve `feed()` and `feed_many()` for incremental input.
- [README](README.md) introduces RustyLR through a working parser and explains depth-first backtracking, result iteration, synthesized values and error recovery.
- [SYNTAX](SYNTAX.md) documents grammar files, directives, productions, patterns, reduce actions and error handling. Explain new syntax with examples matching the existing reference.
- [Conflict diagnostics](example/diagnostics/README.md) explains how to interpret reports and includes reproducible commands and expected output.
- Keep public API contracts in Rustdoc, shared workflow rules here and implementation constraints in the relevant skill.

Preserve heading anchors used by diagnostics. When editing Markdown, verify that links from [parser.rustylr](rusty_lr_parser/src/parser/parser.rustylr) and [the build script](rusty_lr_buildscript/src/lib.rs) remain reachable and point to the intended sections.

## Implementation and verification

- Read the [Lean style guide](verification/STYLE.md) before editing Lean in `verification/` or `research/`. Follow it for proofs, executable checks and fixtures, and run the [style and proof checks](verification/STYLE.md#checks) before submitting.
- For grammar syntax, directive, pattern or variable changes, update [the language server](rusty_lr_executable/src/lsp), including semantic tokens, hover, completions, inlay hints and diagnostics.
- Use formal language and type theory terminology internally, such as `Symbol` and `Production`. Keep Bison terminology for user-facing syntax such as `%token` and `%tokentype`.
- Comment on purpose, design rationale and non-obvious behavior. Add unit or integration tests for new functionality.
- Run focused tests and `cargo fmt --all -- --check` locally. Check affected examples, links and generated files as needed.
- Leave the full bootstrap suite to [PR CI](.github/workflows/bootstrap-test.yml). Follow [Check a change](CONTRIBUTING.md#check-a-change) for local exceptions. Avoid repeating successful checks on unchanged inputs.

## Communication

- Always use English for user-facing text in RustyLR, including CLI output, diagnostics, prompts, Playground labels, accessibility text and research prototypes. Preserve user-provided content.
- When asked to write a pull request, provide the title and description in professional English in raw Markdown blocks for copying.
- If you create an implementation plan artifact, also print the full plan in chat for WSL displays that cannot render it.
