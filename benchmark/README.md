# RustyLR Parser Benchmark Suite (`rusty_lr_bench`)

Zero-external-dependency parser benchmark suite for measuring parser table size (`states`, `rules`), deterministic stack depth (`peak_stk`), and runtime parsing throughput across diverse grammars, inputs, and parsing modes (`det`, `glr-dfs`, and `glr-bfs`).

## Grammars & Inputs

Each deterministic-capable grammar is compiled into both a deterministic (`det`) parser and a GLR (`glr`) parser in `build.rs`, so every input is verified and benchmarked across `det`, `glr-dfs`, and `glr-bfs`. `ambiguous_glr` and `c_ambig_glr` are GLR-only and run on `glr-dfs` and `glr-bfs`.

| Grammar | Token Type | Modes | Inputs | Focus |
| :--- | :--- | :--- | :--- | :--- |
| `json` | `u8` | `det`, `glr-dfs`, `glr-bfs` | `small_compact`, `medium_nested_api`, `large_array_50kb`, `whitespace_heavy`, `keyword_heavy` | Scannerless JSON, byte-string keywords (`true`/`false`/`null`), whitespace runs, `$sep` |
| `calc_u8` | `u8` | `det`, `glr-dfs`, `glr-bfs` | `flat_long_expr`, `deep_parens`, `many_digits` | Scannerless arithmetic, precedence, deep LR stacks, `Digit+` |
| `calc_range_loc` | `u8` (`Range<usize>`) | `det`, `glr-dfs`, `glr-bfs` | `flat_long_expr`, `deep_parens` | Non-ZST 16-byte `Range<usize>` location tracking vs `DefaultLocation` |
| `token_lang` | `LangToken` | `det`, `glr-dfs`, `glr-bfs` | `small_prog`, `large_prog`, `keyword_chain_heavy`, `optional_heavy` | Multi-token keyword chains (`CREATE OR REPLACE TABLE`, `DROP IF EXISTS VIEW`, `PUB ASYNC UNSAFE FN`), valued `A+`/`A*`/`A?`/`$sep`, nested blocks |
| `repetition_stress` | `RepToken` | `det`, `glr-dfs`, `glr-bfs` | `valued_t_plus_4k`, `valueless_t_plus_10k`, `valueless_t_star_10k`, `sep_list_4k`, `sep_nt_2k`, `nt_plus_2k`, `opt_entries_2k`, `literal_chains_2k` | Micro-benchmarks for `t+`, `t+!`, `t*!`, `NT+`, `$sep(t, ',', +)`, `$sep(NT, ',', *)`, `A?`, and 6-token literal shift chains |
| `ast_lang` | `AstToken` (non-`Copy`) | `det`, `glr-dfs`, `glr-bfs` | `ast_program`, `ast_expr_heavy` | Non-`Copy` `String` tokens, boxed/unboxed AST construction, catch-all `[^rbracket]+` exposing per-transition `push` liveness |
| `large_dsl_sparse` | `DslToken` | `det`, `glr-dfs`, `glr-bfs` | `sql_queries`, `mixed_ddl_fn` | 873/936-state SQL + systems DSL (`u16` `StateIndex`, `SparseFlatTables`, large `reduce_action` I-cache) |
| `error_recovery` | `ErrToken` | `det`, `glr-dfs`, `glr-bfs` | `periodic_errors`, `burst_errors` | Panic-mode `error` stack unwinding, absorption, and resynchronization |
| `deep_reduce_chain` | `ChainToken` | `det`, `glr-dfs`, `glr-bfs` | `right_rec_500`, `right_rec_2000`, `layered_expr_2k` | Explicit right-recursive chains and 6-layer precedence ladders exposing DFS replanning and planner stack copies |
| `ambiguous_glr` | `GlrToken` | `glr-dfs`, `glr-bfs` | `ambig_expr_small`, `ambig_expr_medium`, `backtrack_greedy_lazy` | Unresolved ambiguity (`E -> E + E \| E * E \| num`) and greedy/lazy quantifier DFS backtracking vs BFS exploration |
| `c_ambig_glr` | `CAmbigToken` (non-`Copy`) | `glr-dfs`, `glr-bfs` | `ambig_decls_8`, `semantic_prune_160` | C-style `T * x;` type-vs-expr ambiguity with `String` payloads and typedef-based semantic branch pruning (`Err`) |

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
- For non-`Copy` token grammars (`ast_lang`, `c_ambig_glr`), `measure_loop_owned` clones the pre-built `Vec<Token>` before starting `Instant::now()` so each timed sample isolates parser execution (and token drops inside the parser) rather than input cloning overhead.
- On deep right-recursive stress cases (`repetition_stress/valueless_t_plus_10k`, `repetition_stress/valueless_t_star_10k`, and `deep_reduce_chain/right_rec_2000`), `TokenInput::glr_prefix_len` intentionally caps GLR runs to a stack-safe prefix while `det` parses the full input; throughput (`Mtok/s`) is always computed from the actual token count consumed by each mode. Use `deep_reduce_chain/right_rec_500` for an identical-input comparison across all three modes.
