# RustyLR Parser Benchmark Suite (`rusty_lr_bench`)

Zero-external-dependency parser benchmark suite for measuring parser table size (`states`, `rules`), deterministic stack depth (`peak_stk`), and runtime parsing throughput across diverse grammars, inputs, and parsing modes (`det`, `glr-dfs`, and `glr-bfs`).

## Grammars & Inputs

Each deterministic-capable grammar is compiled into both a deterministic (`det`) parser and a GLR (`glr`) parser in `build.rs`, so every input is verified and benchmarked across `det`, `glr-dfs`, and `glr-bfs`. `ambiguous_glr` is GLR-only and runs on `glr-dfs` and `glr-bfs`.

| Grammar | Token Type | Modes | Inputs | Focus |
| :--- | :--- | :--- | :--- | :--- |
| `json` | `u8` | `det`, `glr-dfs`, `glr-bfs` | `small_compact`, `medium_nested_api`, `large_array_50kb`, `whitespace_heavy`, `keyword_heavy` | Scannerless JSON, byte-string keywords (`true`/`false`/`null`), whitespace runs, `$sep` |
| `calc_u8` | `u8` | `det`, `glr-dfs`, `glr-bfs` | `flat_long_expr`, `deep_parens`, `many_digits` | Scannerless arithmetic, precedence, deep LR stacks, `Digit+` |
| `token_lang` | `LangToken` | `det`, `glr-dfs`, `glr-bfs` | `small_prog`, `large_prog`, `keyword_chain_heavy`, `optional_heavy` | Multi-token keyword chains (`CREATE OR REPLACE TABLE`, `DROP IF EXISTS VIEW`, `PUB ASYNC UNSAFE FN`), valued `A+`/`A*`/`A?`/`$sep`, nested blocks |
| `repetition_stress` | `RepToken` | `det`, `glr-dfs`, `glr-bfs` | `valued_t_plus_4k`, `valueless_t_plus_10k`, `valueless_t_star_10k`, `sep_list_4k`, `sep_nt_2k`, `nt_plus_2k`, `opt_entries_2k`, `literal_chains_2k` | Micro-benchmarks for `t+`, `t+!`, `t*!`, `NT+`, `$sep(t, ',', +)`, `$sep(NT, ',', *)`, `A?`, and 6-token literal shift chains |
| `ambiguous_glr` | `GlrToken` | `glr-dfs`, `glr-bfs` | `ambig_expr_small`, `ambig_expr_medium`, `backtrack_greedy_lazy` | Unresolved ambiguity (`E -> E + E \| E * E \| num`) and greedy/lazy quantifier DFS backtracking vs BFS lockstep |

## Running Benchmarks

Always run benchmarks with `--release`:

```bash
# Full benchmark run (default: warmup=5, iters=30)
cargo run --release -p rusty_lr_bench

# Quick smoke run (warmup=1, iters=5)
cargo run --release -p rusty_lr_bench -- --quick

# Filter by grammar, input, or mode
cargo run --release -p rusty_lr_bench -- --mode det --filter json
cargo run --release -p rusty_lr_bench -- --filter repetition_stress/valueless
```

## Comparing Two Branches / PRs

1. Save a baseline on `main`:

```bash
git checkout main
cargo run --release -p rusty_lr_bench -- --save /tmp/rustylr_main.tsv
```

2. Switch to the optimization branch and compare against the saved baseline:

```bash
git checkout <feature-branch>
cargo run --release -p rusty_lr_bench -- --compare /tmp/rustylr_main.tsv
```

The comparison output prints `states`, `Δstates`, `base_med`, `curr_med`, `speedup`, `Δ%`, `Mtok/s`, `peak_stk`, plus geometric mean speedup summaries overall and per mode.

You can also automate two-ref comparisons (including comparing branches or historical commits that do not yet contain `benchmark/`) via the bundled workspace skill helper:

```bash
./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh main <feature-branch> --quick
```

See [`.agents/skills/rustylr-benchmark/SKILL.md`](../.agents/skills/rustylr-benchmark/SKILL.md) for the agent skill workflow.

## CLI Flags

- `--iters <N>`: measured iterations per case (default: `30`)
- `--warmup <W>`: warmup iterations per case (default: `5`)
- `--quick`: shortcut for `--iters 5 --warmup 1`
- `--filter <SUBSTR>`: case-insensitive substring match against `<grammar>/<input>/<mode>`
- `--mode <all|det|dfs|bfs>`: restrict to a specific parser mode (default: `all`)
- `--save <PATH>`: write measurements to a self-contained TSV file
- `--compare <PATH>`: compare current measurements against a saved baseline TSV file
- `--list`: list all matching benchmark cases without running them
- `-h, --help`: print usage information

## Measurement Methodology

- Each benchmark case runs a separate **un-timed verification pass** before warmup and measurement. This pass verifies parse results across `det`, `glr-dfs`, and `glr-bfs` (and exact Catalan parse-tree counts for `ambiguous_glr`) and records deterministic `peak_stack` depth.
- The timed loop runs with **zero instrumentation overhead**, using `std::time::Instant` and `std::hint::black_box` over pre-built inputs with static parser tables already initialized.
