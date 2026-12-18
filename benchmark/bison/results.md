# Parsing times

Microseconds per complete parse. Lower is faster. The final column divides RustyLR time at the speed level by Bison time.

| Grammar / input | Tokens | Results | Bison | Stream | Batch | Speed | Relative |
|---|---:|---:|---:|---:|---:|---:|---:|
| json / small_compact | 169 | 1 | 2.005 | 2.419 | 2.522 | 1.536 | 76.63% |
| json / medium_nested_api | 4960 | 1 | 46.573 | 54.403 | 49.499 | 23.813 | 51.13% |
| json / large_array_50kb | 50468 | 1 | 478.365 | 585.524 | 549.299 | 245.315 | 51.28% |
| json / whitespace_heavy | 18226 | 1 | 162.842 | 161.512 | 139.961 | 57.835 | 35.52% |
| json / keyword_heavy | 16001 | 1 | 108.934 | 154.192 | 137.179 | 64.487 | 59.20% |
| calc_u8 / flat_long_expr | 8674 | 1 | 106.512 | 85.779 | 81.922 | 71.291 | 66.93% |
| calc_u8 / deep_parens | 4898 | 1 | 62.749 | 54.181 | 48.596 | 39.708 | 63.28% |
| calc_u8 / many_digits | 8932 | 1 | 78.345 | 77.066 | 68.407 | 58.357 | 74.49% |
| calc_range_loc / flat_long_expr | 8674 | 1 | 111.620 | 118.995 | 107.292 | 102.823 | 92.12% |
| calc_range_loc / deep_parens | 4898 | 1 | 65.685 | 65.716 | 58.954 | 55.663 | 84.74% |
| token_lang / small_prog | 113 | 1 | 0.857 | 1.353 | 1.195 | 1.123 | 130.96% |
| token_lang / large_prog | 11402 | 1 | 82.918 | 97.917 | 83.499 | 74.666 | 90.05% |
| token_lang / keyword_chain_heavy | 10120 | 1 | 62.357 | 76.985 | 65.446 | 60.298 | 96.70% |
| token_lang / optional_heavy | 6125 | 1 | 51.366 | 56.892 | 48.889 | 42.041 | 81.84% |
| repetition_stress / valued_t_plus_4k | 4001 | 1 | 30.646 | 36.640 | 34.224 | 11.436 | 37.32% |
| repetition_stress / valueless_t_plus_10k | 10001 | 1 | 76.599 | 29.004 | 16.587 | 20.421 | 26.66% |
| repetition_stress / valueless_t_star_10k | 10001 | 1 | 76.690 | 29.131 | 16.556 | 20.389 | 26.59% |
| repetition_stress / valueless_nt_plus_20k | 60001 | 1 | 404.471 | 466.960 | 390.350 | 236.598 | 58.50% |
| repetition_stress / valueless_nt_star_20k | 60001 | 1 | 407.882 | 471.085 | 389.542 | 237.477 | 58.22% |
| repetition_stress / valueless_sep_nt_20k | 80000 | 1 | 469.752 | 537.520 | 442.458 | 294.346 | 62.66% |
| repetition_stress / valueless_nt_action_20k | 60001 | 1 | 404.454 | 471.378 | 400.676 | 220.468 | 54.51% |
| repetition_stress / sep_list_4k | 4000 | 1 | 21.502 | 25.702 | 20.903 | 11.886 | 55.28% |
| repetition_stress / sep_nt_2k | 1950 | 1 | 13.065 | 14.642 | 12.507 | 7.898 | 60.45% |
| repetition_stress / nt_plus_2k | 2001 | 1 | 16.747 | 18.958 | 16.546 | 8.686 | 51.87% |
| repetition_stress / opt_entries_2k | 1835 | 1 | 25.993 | 26.452 | 23.296 | 11.346 | 43.65% |
| repetition_stress / literal_chains_2k | 2101 | 1 | 10.091 | 12.879 | 10.507 | 4.677 | 46.35% |
| ast_lang / ast_program | 2802 | 1 | 40.155 | 72.607 | 67.205 | 40.697 | 101.35% |
| ast_lang / ast_expr_heavy | 1989 | 1 | 30.399 | 49.498 | 45.649 | 26.651 | 87.67% |
| large_dsl_sparse / sql_queries | 5355 | 1 | 58.124 | 62.632 | 56.297 | 55.042 | 94.70% |
| large_dsl_sparse / mixed_ddl_fn | 7400 | 1 | 73.931 | 85.413 | 76.043 | 75.648 | 102.32% |
| error_recovery / periodic_errors | 1680 | 1 | 12.221 | 15.806 | 16.276 | 15.918 | 130.25% |
| error_recovery / burst_errors | 1600 | 1 | 8.923 | 15.395 | 15.714 | 18.659 | 209.11% |
| deep_reduce_chain / right_rec_500 | 501 | 1 | 4.679 | 3.786 | 3.526 | 2.300 | 49.17% |
| deep_reduce_chain / right_rec_2000 | 2001 | 1 | 18.664 | 13.670 | 12.751 | 7.480 | 40.08% |
| deep_reduce_chain / layered_expr_2k | 2000 | 1 | 30.280 | 25.965 | 25.127 | 11.317 | 37.38% |
| json / edge_empty_array | 2 | 1 | 0.029 | 0.161 | 0.158 | 0.159 | 549.14% |
| json / edge_nested_1024 | 2048 | 1 | 27.750 | 44.151 | 43.107 | 16.326 | 58.83% |
| json / edge_escapes | 6146 | 1 | 78.303 | 35.178 | 30.376 | 18.174 | 23.21% |
| json / edge_empty_input | 0 | 0 | 0.008 | 0.089 | 0.089 | 0.091 | 1108.08% |
| json / edge_missing_close | 2047 | 0 | 27.559 | 43.701 | 42.923 | 16.025 | 58.15% |
| json / edge_truncated_escape | 4101 | 0 | 44.074 | 32.842 | 30.544 | 14.445 | 32.78% |
| repetition_stress / edge_empty_star | 1 | 1 | 0.015 | 0.109 | 0.111 | 0.110 | 721.34% |
| repetition_stress / edge_empty_sep | 1 | 1 | 0.015 | 0.110 | 0.110 | 0.112 | 744.91% |
| ambiguous_glr / ambig_expr_small | 12 | 42 | 8.391 | 8.724 | 8.722 | 8.725 | 103.98% |
| ambiguous_glr / ambig_expr_medium | 16 | 429 | 89.547 | 82.667 | 82.578 | 85.264 | 95.22% |
| ambiguous_glr / backtrack_greedy_lazy | 521 | 1 | 19.108 | 76.773 | 31.241 | 31.258 | 163.59% |
| c_ambig_glr / ambig_decls_8 | 32 | 256 | 3.324 | 104.828 | 103.899 | 105.113 | 3162.36% |
| c_ambig_glr / semantic_prune_160 | 812 | 1 | 26.729 | 86.849 | 87.290 | 87.854 | 328.69% |
| c_ambig_glr / none | 640 | 1 | 17.020 | 17.981 | 18.216 | 18.578 | 109.15% |
| c_ambig_glr / one | 640 | 2 | 17.048 | 19.689 | 19.933 | 20.211 | 118.56% |
| c_ambig_glr / two | 640 | 4 | 17.475 | 20.626 | 21.038 | 20.875 | 119.46% |
| c_ambig_glr / four | 640 | 16 | 17.972 | 25.985 | 26.036 | 26.256 | 146.10% |
| c_ambig_glr / eight | 640 | 256 | 19.607 | 130.427 | 123.965 | 123.434 | 629.54% |
| c_ambig_glr / none_int | 320 | 1 | 10.597 | 10.193 | 10.243 | 10.267 | 96.89% |

## Time relative to Bison

| Mode | Minimum | Median | Geometric mean | Maximum | Faster / within 2% / slower |
|---|---:|---:|---:|---:|---:|
| stream | 37.87% | 116.04% | 141.85% | 3153.79% | 11 / 4 / 39 |
| batch | 21.59% | 103.40% | 127.24% | 3125.86% | 23 / 3 / 28 |
| speed | 23.21% | 79.24% | 94.01% | 3162.36% | 36 / 1 / 17 |

## Relative time by input group

Geometric mean of RustyLR time divided by Bison time. Each input has equal weight.

| Group | Inputs | Stream | Batch | Speed |
|---|---:|---:|---:|---:|
| Deterministic | 35 | 107.17% | 93.66% | 64.17% |
| Boundary and EOF | 8 | 267.96% | 259.67% | 174.27% |
| GLR | 11 | 217.93% | 200.75% | 202.27% |
