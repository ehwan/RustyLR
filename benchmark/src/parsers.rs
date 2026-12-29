//! Generated parser modules compiled from `benchmark/grammars/*.rustylr` via `build.rs`.
//!
//! Both result modes use the same generated context and tables.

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

include_parser_mod!(json, "json.rs");
include_parser_mod!(calc_u8, "calc_u8.rs");
include_parser_mod!(calc_range_loc, "calc_range_loc.rs");
include_parser_mod!(token_lang, "token_lang.rs");
include_parser_mod!(repetition_stress, "repetition_stress.rs");
include_parser_mod!(ast_lang, "ast_lang.rs");
include_parser_mod!(large_dsl_sparse, "large_dsl_sparse.rs");
include_parser_mod!(error_recovery, "error_recovery.rs");
include_parser_mod!(deep_reduce_chain, "deep_reduce_chain.rs");
// The Bison workspace shares this module but only builds paired grammars.
#[cfg(not(bison_comparison))]
include_parser_mod!(dangling_else, "dangling_else.rs");
include_parser_mod!(ambiguous_glr, "ambiguous_glr.rs");
include_parser_mod!(c_ambig_glr, "c_ambig_glr.rs");
