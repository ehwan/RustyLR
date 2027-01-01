# Comparing generated RustyLR and Bison parsers

[54 measurements](results.md) · [CPU and layout medians](medians.tsv) · [Rust driver](main.rs) · [C entry point](parse.h) · [Build settings](build.rs)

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

[The complete table](results.md) reports microseconds per input, then summaries across 54 inputs and within three disjoint groups. Each input carries equal weight. Times combine [four code layouts](#code-layouts) by geometric mean. The ±2% band labels close measurements without claiming statistical significance. The [README graph](../../README.md#parsing-benchmarks) shows the Bison and Speed columns for six selected inputs. Each bar starts at zero. Times are rounded to one decimal place after aggregation.

| Chart label | Grammar | Input |
| --- | --- | --- |
| JSON escapes | `json` | `edge_escapes` |
| Repetition | `repetition_stress` | `valueless_t_star_10k` |
| Arithmetic | `calc_u8` | `flat_long_expr` |
| SQL queries | `large_dsl_sparse` | `sql_queries` |
| Program AST | `ast_lang` | `ast_program` |
| 429 results | `ambiguous_glr` | `ambig_expr_medium` |

The last pair measures all 429 groupings of an arithmetic expression. In Speed mode RustyLR took 71.270 µs and Bison took 87.116 µs.

The largest slowdown occurred on [`ambig_decls_8`](../src/inputs.rs). Each of eight statements like `T * x;` admits two readings, giving 256 results. RustyLR enumerates the paths with `parse_all()`. The [Bison grammar](c_ambig_glr.y) uses `%merge` and [combines the values](alternatives.h) at statement boundaries. The complete parse took 111.067 µs for RustyLR in Speed mode and 3.148 µs for Bison. This 35.3× ratio describes that workload and its semantic actions.

## Code layouts

Changing a build path once [reversed the ranking of Batch and Speed](../../research/README.md#build-dependencies-and-parser-speed) on JSON escapes. To check how much the position of a loop matters, the [driver](run.py) measures each mode in the native layout and with 16, 32 and 48 bytes of [unused padding](../scripts/layouts.py) before the code. It checks the addresses and sizes of Rust and Bison symbols with `nm` before timing. Both parsers move together. This samples four alignments on one machine. Other placements and processors can give different results.

The [layout breakdown](results.md#individual-layouts) shows the suite summaries and JSON escape times at each offset. The [medians](medians.tsv) retain each input at every offset and CPU. Offset zero is the unmodified release build.

## Reproduce

Use Linux x86-64, Python 3.10 or later, taskset, Cargo, Bison, GCC, ar, GNU nm with Rust demangling and rust-lld. The separate Cargo workspace keeps these tools optional for the regular benchmark. Run from this directory. Adjust the CPU IDs to match the host and use a new output directory.

```sh
cargo test --release --locked
cargo test --release --locked --features batch
cargo test --release --locked --features speed
python3 run.py /tmp/rustylr-compare --cpus 4 10 --rounds 12
python3 chart.py /tmp/rustylr-compare/medians.tsv
```

The output directory contains raw samples under `offset-<bytes>/<cpu>/`, the checked addresses in `addresses.tsv`, CPU and layout medians, and the report. On systems without layout support, use `--single` for a native-only run. Its samples use the original `<cpu>/` directories. To regenerate the published table and chart without timing, run `python3 report.py medians.tsv` and `python3 chart.py medians.tsv`.

### Published run

On 2027-01-01 we measured the parsers from `15766c41` with Rust 1.101.0 in release mode, GNU Bison 3.8.2 and GCC 11.4 with `-O3`. Bison generated C LALR parsers for deterministic grammars and GLR parsers for the two conflict grammars. The C fixtures support up to 1,024 results and eight operands for ambiguous arithmetic. The host was a Ryzen 5 7500F running Ubuntu 22.04 under WSL2 with the default glibc allocator. Host load was uncontrolled.

Each of the 12 rounds ran all 12 combinations of mode and layout serially on logical CPU 4, then in reverse order on CPU 10. Each combination led once per CPU. Within each process we alternated which parser ran first. Each input used six warmups and 30 timed samples. For inputs of at most two tokens, each sample averages 512 parses to reduce clock overhead. Longer inputs use one parse per sample.

[report.py](report.py) takes the median within each process and then across processes for each CPU, layout, input and mode. For each CPU, layout and input, the median of the three C medians provides a common Bison time. We take the geometric mean across CPUs and then across layouts for each parser, divide Rust time by C time per input and summarize those ratios. The minimum, median and maximum describe variation across inputs.
