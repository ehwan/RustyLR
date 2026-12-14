---
name: rustylr-benchmark
description: >-
  Run, save, compare, and extend RustyLR's multi-grammar parser benchmark suite
  (`rusty_lr_bench`) across Deterministic (`Context`), GLR DFS (`DfsContext`),
  and GLR BFS (`BfsContext`) modes. Use this skill when the user asks to
  benchmark parser performance, measure throughput/table-size/stack-depth
  impacts, or compare two branches, PRs, or commits before and after an
  optimization.
---

# RustyLR Parser Benchmark Skill

Use `benchmark/` (workspace package `rusty_lr_bench`) to measure table size (`states`, `rules`), deterministic peak stack depth (`peak_stk`), and release-mode parsing latency/throughput across 11 grammars (103 cases):

- `json` (`u8`, `det` / `glr-dfs` / `glr-bfs`): scannerless JSON, byte-string keywords, whitespace runs, `$sep`
- `calc_u8` (`u8`, `det` / `glr-dfs` / `glr-bfs`): scannerless arithmetic, precedence, deep nesting, `Digit+`
- `calc_range_loc` (`u8` + `Range<usize>`, `det` / `glr-dfs` / `glr-bfs`): non-ZST 16-byte location tracking
- `token_lang` (`LangToken`, `det` / `glr-dfs` / `glr-bfs`): multi-token keyword chains, valued `A+`/`A*`/`A?`/`$sep`
- `repetition_stress` (`RepToken`, `det` / `glr-dfs` / `glr-bfs`): targeted micro-benchmarks for `t+`, `t+!`, `t*!`, `NT+`, `$sep`, `A?`, and 6-token literal shift chains
- `ast_lang` (`AstToken`, `det` / `glr-dfs` / `glr-bfs`): non-`Copy` `String` tokens, real AST nodes, catch-all `[^rbracket]+`
- `large_dsl_sparse` (`DslToken`, `det` / `glr-dfs` / `glr-bfs`): 873/936-state SQL + systems DSL (`u16` `StateIndex`, `SparseFlatTables`)
- `error_recovery` (`ErrToken`, `det` / `glr-dfs` / `glr-bfs`): panic-mode `error` recovery under periodic and burst syntax errors
- `deep_reduce_chain` (`ChainToken`, `det` / `glr-dfs` / `glr-bfs`): explicit right-recursive chains and 6-layer precedence ladders
- `ambiguous_glr` (`GlrToken`, GLR-only `glr-dfs` / `glr-bfs`): ambiguous expressions and greedy/lazy quantifier backtracking
- `c_ambig_glr` (`CAmbigToken`, GLR-only `glr-dfs` / `glr-bfs`): non-`Copy` C-style `T * x;` ambiguity and typedef semantic branch pruning

For full CLI documentation, see [benchmark/README.md](../../../benchmark/README.md).

## Workflows

### 1. Run Benchmarks on the Current Checkout

Always build and run with `--release`:

```bash
# Quick check (warmup=1, iters=5)
cargo run --release -p rusty_lr_bench -- --quick

# Full benchmark (warmup=5, iters=30)
cargo run --release -p rusty_lr_bench

# Targeted subset
cargo run --release -p rusty_lr_bench -- --mode det --filter json
cargo run --release -p rusty_lr_bench -- --filter repetition_stress/valueless
```

If running in an offline environment, pass `--offline` (the suite has zero external crates.io dependencies).

### 2. Compare Two Git Refs (Branches, PRs, or Commits)

Use [compare_refs.sh](./scripts/compare_refs.sh) to benchmark `<base-ref>` against `<head-ref>` in temporary exported trees (`git archive`, never modifying `.git/` or your checkout) and print the side-by-side comparison table (`states`, `Δstates`, `base_med`, `curr_med`, `speedup`, `Δ%`, `Mtok/s`, `peak_stk`, plus overall and per-mode geometric-mean speedups):

```bash
# Compare main against a feature branch (quick pass)
./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main feat/linear-shift-chain --quick

# Full comparison restricted to deterministic mode
./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main feat/pattern-reduce-folding --mode det

# Compare main against uncommitted local changes in the current worktree
./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main WORKTREE --quick
```

`compare_refs.sh` automatically overlays `benchmark/` into the temporary exported tree if a target ref predates `benchmark/`, so historical commits and unmerged branches can be compared without rebasing or mutating `.git/`. Temporary directories are always removed on exit.

### 3. Manual Baseline Save & Compare

When comparing across manual checkouts or preserving a baseline file across sessions:

```bash
cargo run --release -p rusty_lr_bench -- --save /tmp/rustylr_base.tsv
# switch branch or apply edits
cargo run --release -p rusty_lr_bench -- --compare /tmp/rustylr_base.tsv
```

### 4. Extending the Benchmark Suite

When adding a new grammar or input:

1. Add the `.rustylr` grammar under `benchmark/grammars/` and compile both `det` and `glr` modules (or GLR-only for ambiguous grammars) in `benchmark/build.rs`.
2. Add deterministic input builders in `benchmark/src/inputs.rs` and wire verification + timing in `benchmark/src/harness.rs`.
3. Keep all inputs verified in the un-timed pass before the timed loop so timing stays zero-instrumentation and semantic regressions are caught immediately.
4. Keep `cargo test -p rusty_lr_bench` fast (under ~2 seconds) so `./scripts/bootstrap_test.sh` stays quick.

## Validation Checklist

Before reporting benchmark numbers or committing benchmark changes:

1. Verify correctness across all grammars and modes:
   `cargo test -p rusty_lr_bench`
2. Confirm release mode was used (`--release`); never report debug-build timings.
3. For PR comparisons, run at least default iterations (`warmup=5, iters=30`, without `--quick`) for final numbers and summarize overall + per-mode geometric-mean speedup alongside `Δstates` and `peak_stk`.
4. After modifying `benchmark/`, verify workspace compatibility with `./scripts/bootstrap_test.sh` and `cargo fmt --all -- --check`.
