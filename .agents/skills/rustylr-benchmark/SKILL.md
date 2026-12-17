---
name: rustylr-benchmark
description: >-
  Use when measuring RustyLR parser performance, comparing revisions or
  changing the rusty_lr_bench suite, inputs or measurement methodology.
---

# RustyLR benchmarks

See the [benchmark guide](../../../benchmark/README.md) for commands, cases and metrics. Use [compare_refs.sh](scripts/compare_refs.sh) to compare revisions or local changes (`WORKTREE`). Use `--mode dfs` for first results across older releases.

## Comparable measurements

- Run `cargo test -p rusty_lr_bench` before reporting results. Measure release builds only. Use at least the default warmups and iterations for PR results.
- Use each revision's own suite. Match inputs, token counts and result modes. Report missing baselines explicitly.
- Report overall and per-mode geometric mean speedups, state-count changes and available peak stack depths. Identify regressions that the averages hide.

## Suite changes

- Give both modes the same deterministic inputs, generated parser and tables. Verify first results and complete enumeration outside the timed loop.
- Exclude setup, input preparation and instrumentation from timing. Keep verification fast enough for workspace tests.
- After harness changes, run `./scripts/bootstrap_test.sh` and `cargo fmt --all -- --check`.
