//! # rusty_lr
//! ***A Bison-like parser generator and compiler frontend for Rust. It generates optimized IELR(1) and LALR(1) parsing tables, supporting both deterministic LR and Lazy-Backtracking GLR parsing.***
//!
//! RustyLR is a parser generator that converts context-free grammars into optimized IELR(1)/LALR(1) tables with deterministic LR and Lazy-Backtracking GLR parsing. It supports custom reduce actions in Rust with rich, diagnostic-driven error reporting.
//! Highly inspired by tools like *Bison* and *Yacc*, it uses a familiar syntax while integrating seamlessly with Rust's ecosystem.
//! It constructs optimized state machines, ensuring efficient and reliable parsing.
//!
//! ## Features
//!  - **Custom Reduce Actions:** Define custom actions in Rust, allowing you to build into custom data structures easily.
//!  - **Automatic Optimization:** Reduces parser table size and improves performance by grouping terminals with identical behavior across parser states.
//!  - **Multiple Parsing Strategies:** Supports minimal-LR(1) (IELR-style) and LALR(1) tables with deterministic LR and Lazy-Backtracking GLR parsing.
//!  - **Lazy-Backtracking GLR:** Resolves shift/reduce and reduce/reduce conflicts at runtime using lazy checkpoints and buffered replay, incurring zero token buffering or stack cloning on deterministic spans.
//!  - **Detailed Diagnostics:** Detect grammar conflicts, verbose conflict resolving stages, and optimization stages.
//!  - **Location Tracking:** Track the location of every token in the parse tree, useful for error reporting and debugging.
//!
//! ## Rejecting ambiguous grammars
//!
//! With `%deny ambiguity;`, the macro fails when it finds two parses of the same input.
//! Here either repetition can consume the first `a`, even though the first repetition is lazy.
//!
//! ```compile_fail
//! rusty_lr::lr1! {
//!     %glr;
//!     %deny ambiguity;
//!     %tokentype char;
//!     %start S;
//!     S: 'a'*? 'a'*;
//! }
//! ```

// re-exports

pub use rusty_lr_core::*;
#[cfg(feature = "derive")]
pub use rusty_lr_derive::*;

/// tools for build.rs
#[cfg(feature = "build")]
pub mod build {
    pub use rusty_lr_buildscript::*;
}
