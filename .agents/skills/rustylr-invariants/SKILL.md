---
name: rustylr-invariants
description: >-
  Preserve RustyLR runtime and generator semantics when changing depth-first backtracking,
  recovery, grammar analysis, optimizations, diagnostics, generated code,
  version compatibility, examples or their tests and documentation.
---

# RustyLR invariants

Keep cross-cutting contracts here. Explain implementation choices beside the code that depends on them.

## Parsing and recovery

- Preserve depth-first search order, including greedy and lazy preferences. Rejecting a reduction must leave competing shifts and reductions available with their original stack and user data.
- Without live checkpoints, avoid buffering input or cloning values for replay. Lookahead queries must never run semantic actions.
- Only `NoAction` can trigger panic recovery. Keep its stack intact for recovery. A semantic error consumes only the rejecting branch. A returned error invalidates the context until reset. Report branch-local user data, the location and logical token index without replaying actions.
- Successful acceptance consumes the context. `accept_all()` must find the same first result as `accept()`, then lazily yield every remaining success in order, including duplicates and EOF alternatives. Dropping it skips unvisited actions.

## Validation and optimization

- Check every start for productivity before optimization. Even under `%optimize none;`, apply mandatory normalization and reject reduction cycles on the same lookahead after precedence resolution.
- Preserve action order on surviving paths, locations, user-visible trees and recovery points. Impossible paths may be skipped. Relative drop order of semantic values is unspecified. Direct execution, planning and checkpoint replay must agree on grammar transitions.
- Keep checkpoint state intact when mutating a branch. Use ordinary execution whenever an optimization cannot preserve these guarantees.

## Conflict diagnostics

- A lookahead claim applies to one action pair in one table cell and counts the current token. A finite bound must cover all incoming stacks, with both actions starting from the same history. An unbounded result requires a reachable, repeatable witness with accepting continuations on both sides.
- Confirm ambiguity by replaying distinct accepting parses of the same input. Incomplete evidence stays inconclusive. Display limits must never affect search coverage or downgrade a confirmed ambiguity.
- Apply `%allow` before grouping. Enforce `%deny conflicts;` for every remaining unresolved cell and `%deny ambiguity;` only for confirmed ambiguities, even when reporting is disabled.
- Keep severity, exploration order and suppression targets consistent across macros, build scripts, CLI and LSP. Check the [diagnostic fixtures](../../../example/diagnostics/README.md).

## Compatibility

- Keep all packages, examples and benchmarks on Rust 2024 with a minimum Rust version of 1.101. See [Contributing](../../../README.md#contributing) for the MSRV checks.
- Generated parsers and the runtime must agree on the generator major and minor versions. The editor extension checks the CLI major version.
- Keep examples on the public generated `<Start>Context` API and show compatible CLI and runtime versions.
