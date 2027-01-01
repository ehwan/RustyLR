# Parsing times

Each time is the geometric mean across four code layouts. See [individual layouts](#individual-layouts).

Microseconds per complete parse. Lower is faster. The final column divides RustyLR time at the speed level by Bison time.

| Grammar / input | Tokens | Results | Bison | Stream | Batch | Speed | Relative |
|---|---:|---:|---:|---:|---:|---:|---:|
| json / small_compact | 169 | 1 | 1.985 | 1.302 | 1.073 | 1.096 | 55.21% |
| json / medium_nested_api | 4960 | 1 | 45.120 | 27.813 | 20.179 | 20.724 | 45.93% |
| json / large_array_50kb | 50468 | 1 | 464.065 | 283.904 | 222.319 | 222.302 | 47.90% |
| json / whitespace_heavy | 18226 | 1 | 158.071 | 56.511 | 11.694 | 11.788 | 7.46% |
| json / keyword_heavy | 16001 | 1 | 106.882 | 73.624 | 56.492 | 56.121 | 52.51% |
| calc_u8 / flat_long_expr | 8674 | 1 | 104.256 | 37.542 | 33.037 | 33.334 | 31.97% |
| calc_u8 / deep_parens | 4898 | 1 | 61.709 | 22.570 | 18.740 | 18.582 | 30.11% |
| calc_u8 / many_digits | 8932 | 1 | 77.472 | 27.062 | 18.944 | 18.935 | 24.44% |
| calc_range_loc / flat_long_expr | 8674 | 1 | 109.225 | 112.339 | 102.079 | 86.750 | 79.42% |
| calc_range_loc / deep_parens | 4898 | 1 | 65.343 | 70.039 | 63.268 | 56.705 | 86.78% |
| token_lang / small_prog | 113 | 1 | 0.832 | 0.723 | 0.577 | 0.604 | 72.55% |
| token_lang / large_prog | 11402 | 1 | 81.399 | 56.419 | 45.191 | 44.974 | 55.25% |
| token_lang / keyword_chain_heavy | 10120 | 1 | 60.875 | 45.140 | 31.429 | 31.572 | 51.86% |
| token_lang / optional_heavy | 6125 | 1 | 50.366 | 31.493 | 27.225 | 27.139 | 53.88% |
| repetition_stress / valued_t_plus_4k | 4001 | 1 | 30.465 | 12.880 | 9.396 | 9.397 | 30.84% |
| repetition_stress / valueless_t_plus_10k | 10001 | 1 | 75.721 | 11.756 | 2.287 | 2.284 | 3.02% |
| repetition_stress / valueless_t_star_10k | 10001 | 1 | 75.774 | 11.070 | 2.305 | 2.296 | 3.03% |
| repetition_stress / valueless_nt_plus_20k | 60001 | 1 | 395.619 | 228.859 | 175.771 | 181.368 | 45.84% |
| repetition_stress / valueless_nt_star_20k | 60001 | 1 | 396.059 | 228.180 | 175.407 | 181.361 | 45.79% |
| repetition_stress / valueless_sep_nt_20k | 80000 | 1 | 454.671 | 261.185 | 209.603 | 210.750 | 46.35% |
| repetition_stress / valueless_nt_action_20k | 60001 | 1 | 395.872 | 189.303 | 148.795 | 148.869 | 37.61% |
| repetition_stress / sep_list_4k | 4000 | 1 | 21.072 | 11.907 | 4.534 | 4.491 | 21.31% |
| repetition_stress / sep_nt_2k | 1950 | 1 | 12.665 | 8.149 | 6.995 | 7.018 | 55.41% |
| repetition_stress / nt_plus_2k | 2001 | 1 | 16.614 | 9.388 | 7.804 | 7.647 | 46.03% |
| repetition_stress / opt_entries_2k | 1835 | 1 | 25.564 | 11.471 | 11.927 | 11.956 | 46.77% |
| repetition_stress / literal_chains_2k | 2101 | 1 | 9.888 | 8.095 | 4.574 | 4.566 | 46.18% |
| ast_lang / ast_program | 2802 | 1 | 39.060 | 50.642 | 40.073 | 40.387 | 103.40% |
| ast_lang / ast_expr_heavy | 1989 | 1 | 28.561 | 35.316 | 27.082 | 27.115 | 94.94% |
| large_dsl_sparse / sql_queries | 5355 | 1 | 56.622 | 44.564 | 38.394 | 36.861 | 65.10% |
| large_dsl_sparse / mixed_ddl_fn | 7400 | 1 | 72.421 | 59.699 | 51.714 | 49.184 | 67.91% |
| error_recovery / periodic_errors | 1680 | 1 | 11.972 | 11.150 | 8.877 | 9.318 | 77.83% |
| error_recovery / burst_errors | 1600 | 1 | 8.763 | 8.865 | 6.982 | 7.303 | 83.34% |
| deep_reduce_chain / right_rec_500 | 501 | 1 | 4.586 | 2.051 | 1.607 | 1.612 | 35.14% |
| deep_reduce_chain / right_rec_2000 | 2001 | 1 | 18.318 | 6.918 | 5.189 | 5.163 | 28.18% |
| deep_reduce_chain / layered_expr_2k | 2000 | 1 | 29.618 | 11.277 | 9.267 | 9.414 | 31.79% |
| json / edge_empty_array | 2 | 1 | 0.029 | 0.076 | 0.079 | 0.079 | 271.91% |
| json / edge_nested_1024 | 2048 | 1 | 27.100 | 15.721 | 13.857 | 13.893 | 51.27% |
| json / edge_escapes | 6146 | 1 | 76.535 | 23.615 | 17.989 | 18.154 | 23.72% |
| json / edge_empty_input | 0 | 0 | 0.008 | 0.233 | 0.236 | 0.232 | 2818.76% |
| json / edge_missing_close | 2047 | 0 | 27.097 | 15.685 | 13.988 | 14.001 | 51.67% |
| json / edge_truncated_escape | 4101 | 0 | 40.788 | 16.449 | 0.491 | 0.491 | 1.20% |
| repetition_stress / edge_empty_star | 1 | 1 | 0.015 | 0.067 | 0.067 | 0.067 | 447.26% |
| repetition_stress / edge_empty_sep | 1 | 1 | 0.015 | 0.067 | 0.067 | 0.067 | 448.31% |
| ambiguous_glr / ambig_expr_small | 12 | 42 | 8.095 | 7.489 | 7.692 | 7.695 | 95.07% |
| ambiguous_glr / ambig_expr_medium | 16 | 429 | 87.116 | 70.163 | 70.504 | 71.270 | 81.81% |
| ambiguous_glr / backtrack_greedy_lazy | 521 | 1 | 18.532 | 79.980 | 12.995 | 12.977 | 70.03% |
| c_ambig_glr / ambig_decls_8 | 32 | 256 | 3.148 | 109.466 | 111.939 | 111.067 | 3527.81% |
| c_ambig_glr / semantic_prune_160 | 812 | 1 | 26.035 | 110.356 | 97.775 | 96.719 | 371.49% |
| c_ambig_glr / none | 640 | 1 | 16.303 | 16.484 | 17.047 | 17.017 | 104.38% |
| c_ambig_glr / one | 640 | 2 | 16.645 | 18.222 | 18.856 | 18.852 | 113.26% |
| c_ambig_glr / two | 640 | 4 | 16.858 | 19.282 | 19.906 | 19.938 | 118.27% |
| c_ambig_glr / four | 640 | 16 | 17.245 | 24.900 | 25.710 | 25.648 | 148.73% |
| c_ambig_glr / eight | 640 | 256 | 18.792 | 125.277 | 128.941 | 128.461 | 683.60% |
| c_ambig_glr / none_int | 320 | 1 | 10.315 | 8.026 | 8.333 | 8.331 | 80.77% |

## Time relative to Bison

| Mode | Minimum | Median | Geometric mean | Maximum | Faster / within 2% / slower |
|---|---:|---:|---:|---:|---:|
| stream | 14.61% | 69.10% | 87.98% | 3476.97% | 37 / 2 / 15 |
| batch | 1.20% | 54.06% | 62.58% | 3555.51% | 42 / 0 / 12 |
| speed | 1.20% | 54.55% | 62.42% | 3527.81% | 42 / 0 / 12 |

## Relative time by input group

Geometric mean of RustyLR time divided by Bison time. Each input has equal weight.

| Group | Inputs | Stream | Batch | Speed |
|---|---:|---:|---:|---:|
| Deterministic | 35 | 57.38% | 39.86% | 39.73% |
| Boundary and EOF | 8 | 167.33% | 102.01% | 101.89% |
| GLR | 11 | 214.81% | 184.28% | 184.02% |

## Individual layouts

Geometric mean of RustyLR time divided by Bison time across all 54 inputs at each code offset.

| Offset | Stream | Batch | Speed |
|---|---:|---:|---:|
| Native | 87.50% | 62.31% | 63.15% |
| +16 bytes | 88.71% | 62.49% | 62.37% |
| +32 bytes | 87.66% | 62.20% | 61.62% |
| +48 bytes | 88.08% | 63.33% | 62.53% |

### JSON escapes

Microseconds per parse of `json / edge_escapes` at each offset.

| Offset | Bison | Stream | Batch | Speed |
|---|---:|---:|---:|---:|
| Native | 76.529 | 23.581 | 17.975 | 18.651 |
| +16 bytes | 76.136 | 23.752 | 17.884 | 17.909 |
| +32 bytes | 76.855 | 23.555 | 17.869 | 18.161 |
| +48 bytes | 76.621 | 23.571 | 18.230 | 17.906 |
