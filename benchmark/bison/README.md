# Comparing generated RustyLR and Bison parsers

[54 measurements](results.md) · [CPU medians](medians.tsv) · [Rust driver](main.rs) · [C entry point](parse.h) · [Build settings](build.rs)

We generated both parsers ahead of time. Each timed call parses an existing token vector or byte string and returns a scalar, a checksum or all the requested values. Classification of scannerless bytes, semantic actions and error recovery run inside the timer. Generating input, cloning owned input, encoding C tokens, collecting peak depths, comparing outputs and compiling parsers happen outside it. The C driver crosses the FFI boundary once per parse.

## What is measured

| Mode | RustyLR entry points | Optimization level |
| --- | --- | --- |
| Stream | `feed` or `feed_location` per token, then finish | Balanced |
| Batch | `parse()`, `parse_with_locations()` or `parse_all()` | Balanced |
| Speed | Same batch API with [speed code generation](../../SYNTAX.md#optimization-levels) | Speed |

Each parse starts with a fresh context. After a parse finishes, eligible generated parsers can reuse one small, cleared stack per thread. The warmups include the initial allocation. Stream finishes with `accept()` or `accept_all()`. Batch and Speed pass borrowed byte slices directly to `parse()` for JSON and arithmetic. The location benchmark supplies token and span pairs to `parse_with_locations()`. Other grammars pass tokens from the prepared input. The two ambiguity grammars enumerate every result with `parse_all()` in both batch modes. Before timing, the driver checks the result count and compares sorted outputs including duplicates. The three truncated JSON cases must fail at EOF. Error messages and parse order are outside this comparison.

The implementations make different trade-offs.

- RustyLR explores alternatives depth first. Bison GLR combines alternatives in semantic actions. For example, the C declaration parser combines value sets while RustyLR replays branches to emit all 256 results. Equal outputs can require very different amounts of work.
- The program AST measurement includes construction, traversal for a checksum and destruction. Rust owns its strings while C borrows strings encoded before timing. The C-like grammar also borrows strings on the C side. Treat these as end-to-end workload comparisons. A matching checksum alone cannot establish identical tree structure.
- The C grammars are single-threaded comparison fixtures. They accept these input shapes and have bounded storage for ambiguity. Each C call receives the Rust output buffer capacity.

## Paired sources

[Shared inputs](../src/inputs.rs) and [token definitions](../src/tokens.rs) are part of the regular suite. Additional boundary inputs and cases with zero to eight ambiguous statements are defined in [main.rs](main.rs). The build script supplies token numbers, location tracking, the scanner and the C entry point around each Bison grammar.

| Workload | RustyLR | Bison C |
| --- | --- | --- |
| JSON bytes | [json](../grammars/json.rustylr) | [json.y](json.y) |
| Arithmetic | [calc_u8](../grammars/calc_u8.rustylr) | [calc_u8.y](calc_u8.y) |
| Arithmetic with locations | [calc_range_loc](../grammars/calc_range_loc.rustylr) | [calc_u8.y](calc_u8.y) with [locations](build.rs) |
| Token language | [token_lang](../grammars/token_lang.rustylr) | [token_lang.y](token_lang.y) |
| Repetition | [repetition_stress](../grammars/repetition_stress.rustylr) | [repetition_stress.y](repetition_stress.y) |
| Program AST | [ast_lang](../grammars/ast_lang.rustylr) | [ast_lang.y](ast_lang.y) and [tree code](ast.h) |
| SQL and DDL | [large_dsl_sparse](../grammars/large_dsl_sparse.rustylr) | [large_dsl_sparse.y](large_dsl_sparse.y) |
| Recovery | [error_recovery](../grammars/error_recovery.rustylr) | [error_recovery.y](error_recovery.y) |
| Deep reductions | [deep_reduce_chain](../grammars/deep_reduce_chain.rustylr) | [deep_reduce_chain.y](deep_reduce_chain.y) |
| Ambiguous arithmetic and backtracking | [ambiguous_glr](../grammars/ambiguous_glr.rustylr) | [ambiguous_glr.y](ambiguous_glr.y) and [trees](trees.h) |
| Declaration ambiguity | [c_ambig_glr](../grammars/c_ambig_glr.rustylr) | [c_ambig_glr.y](c_ambig_glr.y) and [values](alternatives.h) |

## Reading the results

[The complete table](results.md) reports microseconds per input, then summaries across 54 inputs and within three disjoint groups. Each input carries equal weight. The ±2% band labels close measurements without claiming statistical significance. The [README graph](../../README.md#parsing-benchmarks) shows the Bison and Speed columns for six selected inputs. Each bar starts at zero. Times are rounded to one decimal place after aggregation.

| Chart label | Grammar | Input |
| --- | --- | --- |
| JSON escapes | `json` | `edge_escapes` |
| Repetition | `repetition_stress` | `valueless_t_star_10k` |
| Arithmetic | `calc_u8` | `flat_long_expr` |
| SQL queries | `large_dsl_sparse` | `sql_queries` |
| Program AST | `ast_lang` | `ast_program` |
| 429 results | `ambiguous_glr` | `ambig_expr_medium` |

The last pair measures all 429 groupings of an arithmetic expression. In Speed mode RustyLR took 73.766 µs and Bison took 91.066 µs. The largest slowdown occurred on [`ambig_decls_8`](../src/inputs.rs). Each of eight statements like `T * x;` admits two readings, giving 256 results. RustyLR enumerates the paths with `parse_all()`. The [Bison grammar](c_ambig_glr.y) uses `%merge` and [combines the values](alternatives.h) at statement boundaries. The complete parse took 95.050 µs for RustyLR and 3.314 µs for Bison. This 28.7× ratio describes that workload and its semantic actions.

## Reproduce

Use Linux, Python 3.10 or later, taskset, Cargo, Bison, GCC and ar. The separate Cargo workspace keeps these tools optional for the regular benchmark. Run from this directory. Adjust the CPU IDs to match the host and use a new output directory.

```sh
cargo test --release
cargo test --release --features batch
cargo test --release --features speed
python3 run.py /tmp/rustylr-compare --cpus 4 10 --rounds 12
python3 chart.py /tmp/rustylr-compare/medians.tsv
```

To rebuild the published table and chart without timing, run `python3 report.py medians.tsv` and `python3 chart.py medians.tsv`. The run script writes all raw samples to the chosen output directory. The C helpers are single-threaded fixtures for these inputs, limited to 1,024 results and eight operands for ambiguous arithmetic.

The published run used Rust 1.100.1 release mode, GNU Bison 3.8.2 C LALR for deterministic grammars and GLR for the two conflict grammars, GCC 11.4 with `-O3`, the default glibc allocator and a Ryzen 5 7500F running Ubuntu 22.04 under WSL2. The host load was uncontrolled. Binaries ran serially, pinned to logical CPUs 4 and 10 in each round. Each configuration ran in 12 processes on each CPU. We rotated the mode order, reversed it on the second CPU and alternated Rust and C within each process. We also interleaved runs of the previous revision (`dc9852fd`) to check for regressions. The published comparison uses only the new revision and its paired C timings. Each input used six warmups and 30 timed samples per process. For inputs of at most two tokens, each sample averages 512 parses to reduce clock overhead. Longer inputs use one parse per sample.

[report.py](report.py) takes the median within each process and then across processes for each CPU, input and mode. For each input and CPU, the median of the three C medians provides a common denominator. We combine CPU times geometrically, divide Rust time by C time per input and summarize those ratios. The minimum, median and maximum describe variation across inputs.
