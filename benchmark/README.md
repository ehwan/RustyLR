# RustyLR Parser Benchmark Suite (`rusty_lr_bench`)

Use this suite to compare RustyLR revisions on synthetic inputs.
The opt-in [C and Lua benchmarks](real/README.md) use pinned upstream lexers,
grammars and AST actions in a separate workspace. They can also measure
[stopping after the first few results](real/README.md#stopping-after-the-first-few-results).

See the [Bison comparison](bison/README.md) for published measurements. The opt-in
[LALRPOP experiment](lalrpop/README.md) checks two generated parsers on the
same pretokenized expressions and records paired samples locally.

Measure table size, active DFS stack depth and throughput for first-result parsing and complete enumeration across twelve grammars.

## Grammars & Inputs

Each grammar is compiled once. Both modes feed identical inputs to the same DFS context. `glr-dfs` calls `accept()` and `glr-dfs-all` exhausts `accept_all()`, including replay and semantic pruning.

| Grammar | Token Type | Modes | Inputs | Focus |
| :--- | :--- | :--- | :--- | :--- |
| `json` | `u8` | `glr-dfs`, `glr-dfs-all` | `small_compact`, `medium_nested_api`, `large_array_50kb`, `whitespace_heavy`, `keyword_heavy` | Scannerless JSON, byte-string keywords (`true`/`false`/`null`), whitespace runs, `$sep` |
| `calc_u8` | `u8` | `glr-dfs`, `glr-dfs-all` | `flat_long_expr`, `deep_parens`, `many_digits` | Scannerless arithmetic, precedence, deep LR stacks, `Digit+` |
| `calc_range_loc` | `u8` (`Range<usize>`) | `glr-dfs`, `glr-dfs-all` | `flat_long_expr`, `deep_parens` | Non-ZST 16-byte `Range<usize>` location tracking vs `DefaultLocation` |
| `token_lang` | `LangToken` | `glr-dfs`, `glr-dfs-all` | `small_prog`, `large_prog`, `keyword_chain_heavy`, `optional_heavy` | Multi-token keyword chains (`CREATE OR REPLACE TABLE`, `DROP IF EXISTS VIEW`, `PUB ASYNC UNSAFE FN`), valued `A+`/`A*`/`A?`/`$sep`, nested blocks |
| `repetition_stress` | `RepToken` | `glr-dfs`, `glr-dfs-all` | `valued_t_plus_4k`, `valueless_t_plus_10k`, `valueless_t_star_10k`, `sep_list_4k`, `sep_nt_2k`, `nt_plus_2k`, `valueless_nt_plus_20k`, `valueless_nt_star_20k`, `valueless_sep_nt_20k`, `valueless_nt_action_20k`, `opt_entries_2k`, `literal_chains_2k` | Micro-benchmarks for `t+`, `t+!`, `t*!`, `NT+`, `$sep(t, ',', +)`, `$sep(NT, ',', *)`, `A?`, and 6-token literal shift chains. Each valueless NT case repeats a three-token item 20,000 times. The action case counts completed items in user data |
| `ast_lang` | `AstToken` (non-`Copy`) | `glr-dfs`, `glr-dfs-all` | `ast_program`, `ast_expr_heavy` | Non-`Copy` `String` tokens, boxed/unboxed AST construction, catch-all `[^rbracket]+` exposing per-transition `push` liveness |
| `large_dsl_sparse` | `DslToken` | `glr-dfs`, `glr-dfs-all` | `sql_queries`, `mixed_ddl_fn` | SQL + systems DSL (`u16` `StateIndex`, `SparseFlatTables`, large `reduce_action` I-cache) |
| `error_recovery` | `ErrToken` | `glr-dfs`, `glr-dfs-all` | `periodic_errors`, `burst_errors` | Panic-mode `error` stack unwinding, absorption, and resynchronization |
| `deep_reduce_chain` | `ChainToken` | `glr-dfs`, `glr-dfs-all` | `right_rec_500`, `right_rec_2000`, `layered_expr_2k` | Explicit right-recursive chains and 6-layer precedence ladders exposing DFS replanning and planner stack copies |
| `dangling_else` | `u8` | `glr-dfs`, `glr-dfs-all` | `nested_64`, `nested_128` | A single `else` can match any of 64 or 128 nested `if` statements. `%merge` sums these attachments into one result, exercising checkpoint scans during merging. |
| `ambiguous_glr` | `GlrToken` | `glr-dfs`, `glr-dfs-all` | `ambig_expr_small`, `ambig_expr_medium`, `backtrack_greedy_lazy` | Unresolved ambiguity (`E -> E + E \| E * E \| num`) and greedy/lazy quantifier backtracking |
| `c_ambig_glr` | `CAmbigToken` (non-`Copy`) | `glr-dfs`, `glr-dfs-all` | `ambig_decls_8`, `semantic_prune_160` | C-style `T * x;` type-vs-expr ambiguity with `String` payloads and typedef-based semantic branch pruning (`Err`) |

## Running Benchmarks

Always run benchmarks with `--release`:

```bash
# Full benchmark run (default: warmup=5, iters=30)
cargo run --release -p rusty_lr_bench

# Quick smoke run (warmup=1, iters=5)
cargo run --release -p rusty_lr_bench -- --quick

# Filter by grammar, input, or mode
cargo run --release -p rusty_lr_bench -- --mode first --filter json
cargo run --release -p rusty_lr_bench -- --mode enumerate --filter ambig
cargo run --release -p rusty_lr_bench -- --filter repetition_stress/valueless
cargo run --release -p rusty_lr_bench -- --filter dangling_else
```

## Parser build costs

Use the opt-in [build cost driver](scripts/build_cost.py) to compare
[grammar optimization levels](../SYNTAX.md#optimization-levels) on Linux with
Python 3.9+, GNU time at `/usr/bin/time` and a native Rust toolchain. Run from
the repository root with the standard release profile and no custom compiler
flags. Choose a new output directory for each run.

```bash
# Smoke check all four levels on one grammar
python3 -B benchmark/scripts/build_cost.py --grammar calc_u8 --warmup 0 --iters 1 --output-dir target/cost-smoke

# Compare two levels across the suite
python3 -B benchmark/scripts/build_cost.py --level balanced --level size --output-dir target/cost
```

Repeat `--grammar` or `--level` to select a subset. The defaults cover all
twelve [suite grammars](grammars) and all four levels (`none`, `balanced`,
`speed`, `size`) with automatic table layout. For each grammar, the driver
rotates the level order across rounds. It discards one warmup round and
records four rounds by default. For an even rotation, use an `--iters` value
divisible by the number of selected levels. Each sample starts a new generator
and a new compiler. The full default run compiles 240 objects.

Cargo builds the generator dependencies and runtime separately in release
mode before sampling. The [generator helper](scripts/build_cost.rs) times
two successive operations on the same grammar. The driver then runs rustc
directly. These measurements do not run during normal builds or throughput
benchmarks.

| Column | What it measures |
| --- | --- |
| `analysis_ns` | Wall time for `Builder::analyze()`, including file input, validation, optimization, automaton construction and any diagnostics the builder emits. |
| `emission_ns` | Wall time for `emit_compiletime().to_string()` on the analyzed grammar. Writing the file is outside this timer. |
| `rustc_ns` | Wall time to compile one parser to an object with `rustc -O --crate-type=lib --emit=obj -Ccodegen-units=1`, including process and GNU time overhead. Excludes Cargo, dependencies and linking. |
| `generator_peak_kib`, `rustc_peak_kib` | GNU time maximum resident set size in KiB for each process. The generator peak covers analysis and emission together, including file output. RSS includes shared pages and allocator overhead. |
| `generated_bytes`, `object_bytes` | Unformatted generated Rust excluding the user preamble, and the entire relocatable object including symbols and relocations. Neither measures final executable size. |
| `states`, `rules`, `layout` | Final state count, builder production count and resolved table layout. |

The driver supports the suite's single `%start` and simple `%tokentype`
declarations. A small public function calls `parse()` on a `Vec` of tokens
with default user data so rustc instantiates the parser. Compilation includes
this function, the grammar's preamble and [shared token types](src/tokens.rs).
The benchmark never executes the resulting parser.

Inspect `samples.tsv` for individual runs and `summary.tsv` for per-grammar,
per-level medians. The driver rejects changes in sizes or grammar metadata
across measured rounds. Keep `environment.txt` and the saved `Cargo.lock`
with the revision and machine details. Compare runs on an idle machine with
the same toolchain and dependencies. Short runs are sensitive to scheduling,
file caches and process startup. Increase `--iters` and repeat before drawing
conclusions.

## Contiguous input

Run `cargo run --release -p rusty_lr_bench --example contiguous` to compare
`parse()` and `parse_all()` on borrowed input and equivalent iterators.
The [example](examples/contiguous.rs) parses 256 rows per input. It varies
mixed ASCII whitespace from 0 to 1,024 tokens and tests digit counts,
comma-separated digits, lines and quoted UTF-8 text with runs of 1 to 256 items.
The run length excludes delimiters. Token counts include them and count
Unicode scalar values for char parsers. Each pair shares one parser and its tables. The `u8` parser compares `&[u8]` with
`.bytes()`, and the `char` parser compares `&str` with `.chars()`.

The example verifies both result modes and measures peak stack depth outside
the timer. It alternates the order of the two inputs and reports median
nanoseconds for 30 samples after six warmups. Speedup is iterator time divided
by borrowed input time. This measures the whole batch path, including the
scalar scan and any SIMD acceleration. The regular suite still measures
incremental input.

## Replay buffer trimming with `%merge`

Run `cargo run --release -p rusty_lr_bench --example merge_buffer` to measure
[an incremental parser](examples/merge_buffer.rs) with a long-lived set of
checkpoints. Two reductions of the initial label merge into one value. The
greedy pattern `b'x'+! b'x'` then leaves several possible splits. Feeding one
token at a time keeps later input out of the parser's lookahead.

The first `y` forces the parser to give back one `x`. Earlier splits remain
available while the parser counts 8,192 `y` tokens. Each reduction gives the
parser another chance to trim the replay buffer. The example checks the
number of remaining checkpoints and the single merged result before timing.
It reports the median of 30 complete runs after five warmups for both
`accept()` and exhaustive `accept_all()`. To compare with an older revision,
copy the example into its `benchmark/examples/` directory.

## Recursive reduce/reduce conflicts

Run `cargo run --release -p rusty_lr_bench --example shared_reductions` to
measure [a right-recursive grammar](examples/shared_reductions.rs) with two
actions for `S → 'x' S`. Both alternatives pop the same symbols and reach the
same state on EOF. The planner can validate their common continuation once
while keeping separate actions and DFS checkpoints. Regenerate parsers to
enable this optimization.

For *n* tokens there are 2^(*n* − 1) results. The two actions append a zero
or one bit so the example can check the exact DFS order before timing.
It reports the median time for a complete `parse()` and for exhausting
`parse_all()` over 30 samples after five warmups. Enumeration still visits
every result. To compare with an older revision, copy just this example
into its `benchmark/examples/` directory and run the same command there.

## Comparing Two Branches / PRs

Use the [comparison helper](../.agents/skills/rustylr-benchmark/scripts/compare_refs.sh)
from a checkout that contains it. Each ref supplies its own benchmark suite.
`WORKTREE` includes local edits. Commit comparisons use temporary Git archives
and separate Cargo targets. Run on an otherwise idle machine.

```bash
compare=./.agents/skills/rustylr-benchmark/scripts/compare_refs.sh
"$compare" main WORKTREE
"$compare" main WORKTREE --investigate --filter calc_u8/deep_parens --output-dir /tmp/calc-trials
```

| Comparison | Code offsets in bytes | Pairs per offset | Instruction counts |
| --- | --- | --- | --- |
| Default | 0, 32 | 4 | No |
| `--investigate` | 0, 16, 32, 48 | 8 | Separate native runs |
| `--single` | Original Cargo builds | 1 | No |

The layout comparisons target Linux x86-64 with Python 3.9+, `cc`, `nm` with
Rust demangling, and rust-lld. Other platforms use the single comparison by
default. Use `--single` explicitly for incompatible linkers, stripped binaries
or older suites without identifiable parser functions. Use `--mode dfs` to
compare first results with older revisions. `--quick` is for smoke checks only.

### Reading a layout comparison

Linking unrelated code can move a parser's hot loop and change its elapsed time.
The helper relinks the benchmark binary with unused padding before the code and
checks the parser function addresses and sizes. Offset zero retains the native
layout. The two builds run consecutively on one allowed logical CPU and swap
order on the next round. Each run uses the benchmark's own warmup and sample
counts. To select a particular CPU, limit the helper's affinity with `taskset`.

- Each offset reports the head's time change relative to the base. Positive
  values mean slower. For each pair take the log of head median time divided
  by base median time. Take the median across rounds at each offset, average
  those log ratios across offsets and exponentiate. Speedup is the reciprocal.
  The spread for each build is its slowest layout median divided by its
  fastest, minus one. It includes run-to-run noise.
- The summary reports geometric mean speedups overall and per mode. Check the
  individual cases, state counts and peak stack depths too. Missing cases and
  token count mismatches are listed and excluded. A change in case metadata
  between runs of the same build invalidates the comparison.
- Keep the native result visible. If the direction reverses across offsets,
  rerun the case with `--investigate`. Compare a ref with itself to check
  run-to-run noise. Inspect each build's times across offsets for layout
  sensitivity. Repeated slowdowns across offsets merit profiling. The sweep
  moves code together and cannot cover arbitrary function reorderings.

Use `--output-dir NEW_DIR` to retain per-run TSVs, verified addresses,
`summary.tsv` and any raw counter samples. The `ratio_*` columns are head/base
time ratios. Spreads in the TSV are fractions. `--save PATH` keeps the first
unshifted head run in the original benchmark TSV format. Direct Cargo commands
still measure one layout.

```bash
cargo run --release -p rusty_lr_bench -- --save /tmp/rustylr_main.tsv
# On the revision to compare
cargo run --release -p rusty_lr_bench -- --compare /tmp/rustylr_main.tsv
```

### Investigating extra work

After timing, `--investigate` measures retired user-mode instructions on the
unshifted binaries. It uses Linux `perf_event_open` and requires permission to
count the child process. If counters are unavailable or multiplexed, the helper
warns and reports timing alone. Use a filter to keep investigations short.

For each matched case, the helper subtracts the total for 50 measured
iterations from the total for 350 and divides by 300. It reverses the order
on the second pass and reports the median estimate per iteration. This cancels
most startup, verification and warmup work. Loop overhead, statistics and
input cloning outside the timer can still contribute. More instructions can
indicate extra work. Similar counts can coexist with real slowdowns from
memory access or branch behavior. Neither metric alone proves a regression.

## CLI Flags

- `--iters <N>`: measured iterations per case (default: `30`)
- `--warmup <W>`: warmup iterations per case (default: `5`)
- `--quick`: shortcut for `--iters 5 --warmup 1`
- `--filter <SUBSTR>`: case-insensitive substring match against `<grammar>/<input>/<mode>`
- `--mode <all|first|enumerate>`: select `accept()` (`first`, alias `dfs`), `accept_all()` (`enumerate`) or both (`all`, the default)
- `--save <PATH>`: write measurements to a self-contained TSV file
- `--compare <PATH>`: compare current measurements against a saved baseline TSV file
- `--list`: list all matching benchmark cases without running them
- `-h, --help`: print usage information

## Measurement Methodology

- An untimed pass checks the first result against enumeration and verifies the expected parse counts for ambiguous inputs. For single-result cases, `peak_stk` records the maximum active DFS state stack depth observed between feeds. It excludes saved checkpoints and temporary reduction stacks.
- The timed loop runs with **zero instrumentation overhead**, using `std::time::Instant` and `std::hint::black_box` over pre-built inputs with static parser tables already initialized.
- For non-`Copy` token grammars (`ast_lang`, `c_ambig_glr`), `measure_loop_owned` clones the pre-built `Vec<Token>` before starting `Instant::now()` so each timed sample isolates parser execution (and token drops inside the parser) rather than input cloning overhead.
- Both modes process the full input. Comparisons skip speedups when token counts differ between revisions.
