//! Generated parser modules compiled from `benchmark/grammars/*.rustylr` via `build.rs`.
//!
//! Each deterministic-capable grammar is compiled twice (deterministic and GLR) so every
//! input can be benchmarked across `det`, `glr-dfs`, and `glr-bfs`.

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod json_det {
    include!(concat!(env!("OUT_DIR"), "/json_det.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod json_glr {
    include!(concat!(env!("OUT_DIR"), "/json_glr.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod calc_u8_det {
    include!(concat!(env!("OUT_DIR"), "/calc_u8_det.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod calc_u8_glr {
    include!(concat!(env!("OUT_DIR"), "/calc_u8_glr.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod token_lang_det {
    include!(concat!(env!("OUT_DIR"), "/token_lang_det.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod token_lang_glr {
    include!(concat!(env!("OUT_DIR"), "/token_lang_glr.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod repetition_stress_det {
    include!(concat!(env!("OUT_DIR"), "/repetition_stress_det.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod repetition_stress_glr {
    include!(concat!(env!("OUT_DIR"), "/repetition_stress_glr.rs"));
}

#[allow(
    clippy::all,
    dead_code,
    unreachable_patterns,
    unused_imports,
    unused_parens,
    unused_variables
)]
pub mod ambiguous_glr {
    include!(concat!(env!("OUT_DIR"), "/ambiguous_glr.rs"));
}
