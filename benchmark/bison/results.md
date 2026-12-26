# Parsing times

Microseconds per complete parse. Lower is faster. The final column divides RustyLR time at the speed level by Bison time.

| Grammar / input | Tokens | Results | Bison | Stream | Batch | Speed | Relative |
|---|---:|---:|---:|---:|---:|---:|---:|
| json / small_compact | 169 | 1 | 2.059 | 2.060 | 1.537 | 1.569 | 76.19% |
| json / medium_nested_api | 4960 | 1 | 46.428 | 36.348 | 22.737 | 23.220 | 50.01% |
| json / large_array_50kb | 50468 | 1 | 483.101 | 371.455 | 245.597 | 246.566 | 51.04% |
| json / whitespace_heavy | 18226 | 1 | 164.304 | 85.569 | 12.578 | 12.728 | 7.75% |
| json / keyword_heavy | 16001 | 1 | 112.268 | 98.334 | 67.562 | 66.812 | 59.51% |
| calc_u8 / flat_long_expr | 8674 | 1 | 108.160 | 54.385 | 34.503 | 80.683 | 74.60% |
| calc_u8 / deep_parens | 4898 | 1 | 63.699 | 34.702 | 22.960 | 43.020 | 67.54% |
| calc_u8 / many_digits | 8932 | 1 | 80.816 | 52.314 | 21.071 | 62.276 | 77.06% |
| calc_range_loc / flat_long_expr | 8674 | 1 | 114.209 | 119.336 | 108.556 | 100.135 | 87.68% |
| calc_range_loc / deep_parens | 4898 | 1 | 68.650 | 66.735 | 59.831 | 54.498 | 79.39% |
| token_lang / small_prog | 113 | 1 | 0.867 | 1.369 | 1.230 | 1.139 | 131.31% |
| token_lang / large_prog | 11402 | 1 | 83.585 | 99.435 | 85.429 | 76.752 | 91.83% |
| token_lang / keyword_chain_heavy | 10120 | 1 | 61.228 | 77.544 | 66.962 | 62.478 | 102.04% |
| token_lang / optional_heavy | 6125 | 1 | 52.138 | 57.032 | 49.989 | 43.380 | 83.20% |
| repetition_stress / valued_t_plus_4k | 4001 | 1 | 31.817 | 36.328 | 35.189 | 11.004 | 34.59% |
| repetition_stress / valueless_t_plus_10k | 10001 | 1 | 77.409 | 29.067 | 17.268 | 18.763 | 24.24% |
| repetition_stress / valueless_t_star_10k | 10001 | 1 | 77.312 | 29.062 | 17.236 | 16.583 | 21.45% |
| repetition_stress / valueless_nt_plus_20k | 60001 | 1 | 410.255 | 469.630 | 398.107 | 209.107 | 50.97% |
| repetition_stress / valueless_nt_star_20k | 60001 | 1 | 410.245 | 470.357 | 398.873 | 209.724 | 51.12% |
| repetition_stress / valueless_sep_nt_20k | 80000 | 1 | 474.082 | 542.019 | 453.663 | 247.265 | 52.16% |
| repetition_stress / valueless_nt_action_20k | 60001 | 1 | 408.986 | 478.350 | 405.689 | 185.717 | 45.41% |
| repetition_stress / sep_list_4k | 4000 | 1 | 21.955 | 26.515 | 22.862 | 11.281 | 51.38% |
| repetition_stress / sep_nt_2k | 1950 | 1 | 13.151 | 14.872 | 12.795 | 7.816 | 59.43% |
| repetition_stress / nt_plus_2k | 2001 | 1 | 17.292 | 19.203 | 17.007 | 8.620 | 49.85% |
| repetition_stress / opt_entries_2k | 1835 | 1 | 26.337 | 26.764 | 23.785 | 11.571 | 43.93% |
| repetition_stress / literal_chains_2k | 2101 | 1 | 10.222 | 13.063 | 11.309 | 4.853 | 47.48% |
| ast_lang / ast_program | 2802 | 1 | 40.759 | 72.618 | 69.350 | 41.886 | 102.76% |
| ast_lang / ast_expr_heavy | 1989 | 1 | 30.483 | 49.945 | 46.881 | 27.086 | 88.86% |
| large_dsl_sparse / sql_queries | 5355 | 1 | 58.337 | 64.702 | 55.927 | 56.073 | 96.12% |
| large_dsl_sparse / mixed_ddl_fn | 7400 | 1 | 74.657 | 85.991 | 75.764 | 74.284 | 99.50% |
| error_recovery / periodic_errors | 1680 | 1 | 12.313 | 15.963 | 16.398 | 15.393 | 125.02% |
| error_recovery / burst_errors | 1600 | 1 | 9.204 | 15.559 | 15.574 | 18.143 | 197.13% |
| deep_reduce_chain / right_rec_500 | 501 | 1 | 4.718 | 3.854 | 3.438 | 2.235 | 47.37% |
| deep_reduce_chain / right_rec_2000 | 2001 | 1 | 18.837 | 13.833 | 12.322 | 7.273 | 38.61% |
| deep_reduce_chain / layered_expr_2k | 2000 | 1 | 30.675 | 26.268 | 22.676 | 9.945 | 32.42% |
| json / edge_empty_array | 2 | 1 | 0.030 | 0.156 | 0.156 | 0.152 | 507.44% |
| json / edge_nested_1024 | 2048 | 1 | 28.227 | 23.793 | 16.611 | 16.864 | 59.74% |
| json / edge_escapes | 6146 | 1 | 79.708 | 29.920 | 18.576 | 18.710 | 23.47% |
| json / edge_empty_input | 0 | 0 | 0.009 | 0.092 | 0.092 | 0.092 | 1027.76% |
| json / edge_missing_close | 2047 | 0 | 28.167 | 22.570 | 16.308 | 16.579 | 58.86% |
| json / edge_truncated_escape | 4101 | 0 | 41.337 | 20.028 | 4.777 | 4.788 | 11.58% |
| repetition_stress / edge_empty_star | 1 | 1 | 0.015 | 0.112 | 0.110 | 0.112 | 746.66% |
| repetition_stress / edge_empty_sep | 1 | 1 | 0.015 | 0.113 | 0.111 | 0.114 | 758.32% |
| ambiguous_glr / ambig_expr_small | 12 | 42 | 8.110 | 8.680 | 8.787 | 8.753 | 107.94% |
| ambiguous_glr / ambig_expr_medium | 16 | 429 | 87.537 | 82.928 | 83.598 | 83.847 | 95.78% |
| ambiguous_glr / backtrack_greedy_lazy | 521 | 1 | 19.075 | 78.719 | 31.272 | 31.487 | 165.07% |
| c_ambig_glr / ambig_decls_8 | 32 | 256 | 3.343 | 102.808 | 107.454 | 107.800 | 3224.66% |
| c_ambig_glr / semantic_prune_160 | 812 | 1 | 26.802 | 87.717 | 87.586 | 88.115 | 328.76% |
| c_ambig_glr / none | 640 | 1 | 17.070 | 18.383 | 18.425 | 18.763 | 109.92% |
| c_ambig_glr / one | 640 | 2 | 17.216 | 20.056 | 19.990 | 20.499 | 119.07% |
| c_ambig_glr / two | 640 | 4 | 17.458 | 20.902 | 21.019 | 21.060 | 120.63% |
| c_ambig_glr / four | 640 | 16 | 17.881 | 26.006 | 26.117 | 26.474 | 148.06% |
| c_ambig_glr / eight | 640 | 256 | 19.421 | 122.557 | 126.289 | 124.391 | 640.48% |
| c_ambig_glr / none_int | 320 | 1 | 10.937 | 10.364 | 10.350 | 10.339 | 94.53% |

## Time relative to Bison

| Mode | Minimum | Median | Geometric mean | Maximum | Faster / within 2% / slower |
|---|---:|---:|---:|---:|---:|
| stream | 37.54% | 112.07% | 127.96% | 3075.33% | 19 / 2 / 33 |
| batch | 7.66% | 97.26% | 101.34% | 3214.32% | 28 / 3 / 23 |
| speed | 7.75% | 78.22% | 87.64% | 3224.66% | 35 / 1 / 18 |

## Relative time by input group

Geometric mean of RustyLR time divided by Bison time. Each input has equal weight.

| Group | Inputs | Stream | Batch | Speed |
|---|---:|---:|---:|---:|
| Deterministic | 35 | 96.63% | 74.40% | 59.26% |
| Boundary and EOF | 8 | 209.10% | 150.64% | 151.83% |
| GLR | 11 | 218.80% | 203.03% | 204.10% |
