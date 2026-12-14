//! Generated parser modules compiled from `benchmark/grammars/*.rustylr` via `build.rs`.
//!
//! Each deterministic-capable grammar is compiled twice (deterministic and GLR) so every
//! input can be benchmarked across `det`, `glr-dfs`, and `glr-bfs`.

macro_rules! include_parser_mod {
    ($mod_name:ident, $file:literal) => {
        #[allow(
            clippy::all,
            dead_code,
            unreachable_patterns,
            unused_imports,
            unused_parens,
            unused_variables
        )]
        pub mod $mod_name {
            include!(concat!(env!("OUT_DIR"), "/", $file));
        }
    };
}

include_parser_mod!(json_det, "json_det.rs");
include_parser_mod!(json_glr, "json_glr.rs");
include_parser_mod!(calc_u8_det, "calc_u8_det.rs");
include_parser_mod!(calc_u8_glr, "calc_u8_glr.rs");
include_parser_mod!(calc_range_loc_det, "calc_range_loc_det.rs");
include_parser_mod!(calc_range_loc_glr, "calc_range_loc_glr.rs");
include_parser_mod!(token_lang_det, "token_lang_det.rs");
include_parser_mod!(token_lang_glr, "token_lang_glr.rs");
include_parser_mod!(repetition_stress_det, "repetition_stress_det.rs");
include_parser_mod!(repetition_stress_glr, "repetition_stress_glr.rs");
include_parser_mod!(ast_lang_det, "ast_lang_det.rs");
include_parser_mod!(ast_lang_glr, "ast_lang_glr.rs");
include_parser_mod!(large_dsl_sparse_det, "large_dsl_sparse_det.rs");
include_parser_mod!(large_dsl_sparse_glr, "large_dsl_sparse_glr.rs");
include_parser_mod!(error_recovery_det, "error_recovery_det.rs");
include_parser_mod!(error_recovery_glr, "error_recovery_glr.rs");
include_parser_mod!(deep_reduce_chain_det, "deep_reduce_chain_det.rs");
include_parser_mod!(deep_reduce_chain_glr, "deep_reduce_chain_glr.rs");
include_parser_mod!(ambiguous_glr, "ambiguous_glr.rs");
include_parser_mod!(c_ambig_glr, "c_ambig_glr.rs");
