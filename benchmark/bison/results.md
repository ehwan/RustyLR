# Parsing times

Microseconds per complete parse. Lower is faster. The final column divides RustyLR time at the speed level by Bison time.

| Grammar / input | Tokens | Results | Bison | Stream | Batch | Speed | Relative |
|---|---:|---:|---:|---:|---:|---:|---:|
| json / small_compact | 169 | 1 | 2.077 | 1.431 | 1.144 | 1.104 | 53.13% |
| json / medium_nested_api | 4960 | 1 | 47.027 | 28.865 | 21.277 | 20.881 | 44.40% |
| json / large_array_50kb | 50468 | 1 | 489.348 | 302.048 | 228.062 | 224.230 | 45.82% |
| json / whitespace_heavy | 18226 | 1 | 165.624 | 68.457 | 12.078 | 11.974 | 7.23% |
| json / keyword_heavy | 16001 | 1 | 112.164 | 75.605 | 58.569 | 58.135 | 51.83% |
| calc_u8 / flat_long_expr | 8674 | 1 | 109.315 | 40.512 | 35.234 | 43.077 | 39.41% |
| calc_u8 / deep_parens | 4898 | 1 | 64.410 | 23.134 | 21.015 | 27.276 | 42.35% |
| calc_u8 / many_digits | 8932 | 1 | 80.414 | 40.809 | 21.308 | 22.000 | 27.36% |
| calc_range_loc / flat_long_expr | 8674 | 1 | 114.184 | 115.453 | 102.182 | 91.509 | 80.14% |
| calc_range_loc / deep_parens | 4898 | 1 | 67.771 | 64.016 | 55.983 | 48.423 | 71.45% |
| token_lang / small_prog | 113 | 1 | 0.865 | 0.752 | 0.606 | 0.620 | 71.65% |
| token_lang / large_prog | 11402 | 1 | 84.620 | 56.199 | 42.802 | 44.399 | 52.47% |
| token_lang / keyword_chain_heavy | 10120 | 1 | 63.742 | 44.152 | 31.596 | 31.583 | 49.55% |
| token_lang / optional_heavy | 6125 | 1 | 52.641 | 31.549 | 25.635 | 26.294 | 49.95% |
| repetition_stress / valued_t_plus_4k | 4001 | 1 | 31.516 | 12.673 | 8.647 | 8.612 | 27.33% |
| repetition_stress / valueless_t_plus_10k | 10001 | 1 | 79.421 | 22.991 | 4.714 | 4.711 | 5.93% |
| repetition_stress / valueless_t_star_10k | 10001 | 1 | 79.278 | 23.002 | 4.733 | 4.726 | 5.96% |
| repetition_stress / valueless_nt_plus_20k | 60001 | 1 | 415.150 | 239.476 | 189.305 | 176.925 | 42.62% |
| repetition_stress / valueless_nt_star_20k | 60001 | 1 | 414.729 | 239.782 | 189.558 | 176.787 | 42.63% |
| repetition_stress / valueless_sep_nt_20k | 80000 | 1 | 476.972 | 281.073 | 215.883 | 207.813 | 43.57% |
| repetition_stress / valueless_nt_action_20k | 60001 | 1 | 416.184 | 208.241 | 160.424 | 152.311 | 36.60% |
| repetition_stress / sep_list_4k | 4000 | 1 | 22.083 | 12.651 | 5.513 | 5.458 | 24.72% |
| repetition_stress / sep_nt_2k | 1950 | 1 | 13.286 | 8.469 | 7.771 | 7.819 | 58.85% |
| repetition_stress / nt_plus_2k | 2001 | 1 | 17.424 | 9.726 | 8.717 | 8.158 | 46.82% |
| repetition_stress / opt_entries_2k | 1835 | 1 | 26.764 | 12.157 | 11.248 | 11.315 | 42.28% |
| repetition_stress / literal_chains_2k | 2101 | 1 | 10.341 | 8.323 | 4.240 | 4.319 | 41.76% |
| ast_lang / ast_program | 2802 | 1 | 41.302 | 56.639 | 41.008 | 40.718 | 98.59% |
| ast_lang / ast_expr_heavy | 1989 | 1 | 30.726 | 39.711 | 27.744 | 27.775 | 90.40% |
| large_dsl_sparse / sql_queries | 5355 | 1 | 59.716 | 55.599 | 47.227 | 45.408 | 76.04% |
| large_dsl_sparse / mixed_ddl_fn | 7400 | 1 | 75.700 | 74.846 | 64.394 | 66.281 | 87.56% |
| error_recovery / periodic_errors | 1680 | 1 | 12.460 | 11.166 | 9.195 | 9.299 | 74.63% |
| error_recovery / burst_errors | 1600 | 1 | 9.088 | 8.733 | 7.445 | 7.570 | 83.29% |
| deep_reduce_chain / right_rec_500 | 501 | 1 | 4.800 | 2.381 | 1.850 | 1.793 | 37.34% |
| deep_reduce_chain / right_rec_2000 | 2001 | 1 | 19.203 | 8.568 | 6.417 | 6.213 | 32.35% |
| deep_reduce_chain / layered_expr_2k | 2000 | 1 | 30.946 | 10.752 | 9.386 | 9.374 | 30.29% |
| json / edge_empty_array | 2 | 1 | 0.030 | 0.068 | 0.068 | 0.067 | 224.99% |
| json / edge_nested_1024 | 2048 | 1 | 28.243 | 15.525 | 14.073 | 13.524 | 47.88% |
| json / edge_escapes | 6146 | 1 | 79.830 | 24.500 | 17.488 | 17.132 | 21.46% |
| json / edge_empty_input | 0 | 0 | 0.008 | 0.041 | 0.041 | 0.041 | 489.05% |
| json / edge_missing_close | 2047 | 0 | 28.261 | 15.570 | 14.063 | 13.512 | 47.81% |
| json / edge_truncated_escape | 4101 | 0 | 41.781 | 16.648 | 4.705 | 4.698 | 11.24% |
| repetition_stress / edge_empty_star | 1 | 1 | 0.016 | 0.065 | 0.063 | 0.064 | 400.00% |
| repetition_stress / edge_empty_sep | 1 | 1 | 0.015 | 0.065 | 0.064 | 0.063 | 422.49% |
| ambiguous_glr / ambig_expr_small | 12 | 42 | 8.171 | 7.980 | 8.008 | 7.916 | 96.88% |
| ambiguous_glr / ambig_expr_medium | 16 | 429 | 91.066 | 74.161 | 74.570 | 73.766 | 81.00% |
| ambiguous_glr / backtrack_greedy_lazy | 521 | 1 | 19.363 | 73.822 | 15.250 | 15.422 | 79.65% |
| c_ambig_glr / ambig_decls_8 | 32 | 256 | 3.314 | 96.628 | 95.514 | 95.050 | 2868.50% |
| c_ambig_glr / semantic_prune_160 | 812 | 1 | 27.024 | 84.091 | 25.131 | 25.118 | 92.95% |
| c_ambig_glr / none | 640 | 1 | 17.393 | 14.269 | 12.075 | 12.191 | 70.09% |
| c_ambig_glr / one | 640 | 2 | 17.349 | 15.807 | 13.585 | 13.735 | 79.17% |
| c_ambig_glr / two | 640 | 4 | 17.614 | 16.694 | 14.610 | 14.720 | 83.57% |
| c_ambig_glr / four | 640 | 16 | 18.027 | 21.375 | 19.290 | 19.437 | 107.82% |
| c_ambig_glr / eight | 640 | 256 | 19.799 | 110.699 | 107.418 | 106.992 | 540.40% |
| c_ambig_glr / none_int | 320 | 1 | 10.881 | 7.888 | 6.312 | 6.396 | 58.78% |

## Time relative to Bison

| Mode | Minimum | Median | Geometric mean | Maximum | Faster / within 2% / slower |
|---|---:|---:|---:|---:|---:|
| stream | 28.95% | 68.15% | 85.43% | 2916.11% | 41 / 2 / 11 |
| batch | 5.94% | 51.40% | 60.35% | 2882.49% | 45 / 2 / 7 |
| speed | 5.93% | 52.15% | 60.17% | 2868.50% | 46 / 1 / 7 |

## Relative time by input group

Geometric mean of RustyLR time divided by Bison time. Each input has equal weight.

| Group | Inputs | Stream | Batch | Speed |
|---|---:|---:|---:|---:|
| Deterministic | 35 | 60.96% | 41.67% | 41.55% |
| Boundary and EOF | 8 | 128.03% | 101.48% | 100.34% |
| GLR | 11 | 186.28% | 134.35% | 134.69% |
