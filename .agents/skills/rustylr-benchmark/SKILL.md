---
name: rustylr-benchmark
description: >-
  Use when measuring RustyLR parser performance, comparing revisions or
  changing the rusty_lr_bench suite, inputs or measurement methodology.
---

# RustyLR benchmarks

See the [benchmark guide](../../../benchmark/README.md) for commands, cases and metrics. Use [compare_refs.sh](scripts/compare_refs.sh) to compare revisions or local changes (`WORKTREE`). Use `--mode dfs` for first results across older releases.

## Comparable measurements

- Run `cargo test -p rusty_lr_bench` after harness changes or before reporting results. Measure release builds only. Use at least the default warmups and iterations for PR results.
- Use each revision's own suite. Match inputs, token counts and result modes. Report missing baselines explicitly.
- Report overall and per-mode geometric mean speedups, state-count changes and available peak stack depths. Identify regressions that the averages hide.

## Layout comparisons

- Use the default two layouts for PR comparisons. Retain the native result and the combined estimate. Use `--output-dir` with a new directory for the raw runs and summary.
- For suspicious changes, rerun with `--investigate --filter grammar/input` to compare four layouts and user instruction counts. Report unavailable counters and changes of direction across offsets. Repeat before attributing a change to the parser.
- Use `--single` for unsupported environments and label those results as single-layout. See [comparison methodology](../../../benchmark/README.md#reading-a-layout-comparison) for requirements, aggregation and caveats.

## Suite changes

- Give both modes the same deterministic inputs, generated parser and tables. Verify first results and complete enumeration outside the timed loop.
- Exclude setup, input preparation and instrumentation from timing. Keep verification fast enough for workspace tests.
- Test comparison changes with `python3 -B -m unittest discover -s benchmark/scripts` and exercise both comparison modes. Follow the [repository verification guidelines](../../../AGENTS.md#implementation-and-verification) and confirm the bootstrap workflow passes on the PR.
