//! # RustyLR
//!
//! RustyLR generates Rust parsers with lazy, depth-first backtracking. Pass the
//! input to `parse()`. When more than one interpretation fits, later input or a
//! Rust action can rule out a branch. You can also keep every successful parse.
//!
//! ## Generate a parser
//!
//! Use the [`rustylr` command-line tool](https://github.com/ehwan/RustyLR/tree/main/rusty_lr_executable)
//! to check your grammar and generate a Rust module. Add `rusty_lr` to your
//! application for the runtime.
//!
//! ```sh
//! cargo install rustylr
//! cargo add rusty_lr
//! ```
//!
//! The [first parser tutorial](https://github.com/ehwan/RustyLR#your-first-parser)
//! walks through a complete project.
//!
//! For targets with `alloc` and a global allocator, disable the default `std`
//! feature. See the [`no_std` setup](https://github.com/ehwan/RustyLR#no_std-support).
//!
//! ## One input, two results
//!
//! For `7-3-1`, the two groupings `(7-3)-1` and `7-(3-1)` give `3` and `5`.
//! Here the ambiguity is intentional, so the grammar allows the conflict on `-`.
//!
//! Save this grammar as `src/grammar.rustylr`.
//!
//! ```text
//! %%
//! %tokentype char;
//! %start Expr;
//! %allow shift_reduce_conflict('-');
//!
//! Expr(i32)
//!     : left=Expr '-' right=Expr { left - right }
//!     | digit=['0'-'9'] { digit.to_digit(10).unwrap() as i32 }
//!     ;
//! ```
//!
//! Run `rustylr src/grammar.rustylr src/parser.rs`. Declare `mod parser;`
//! in `src/main.rs` and use the generated context inside `main`.
//!
// The doctests use the optional macro to stand in for the generated module.
#![cfg_attr(feature = "derive", doc = "```rust")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! # mod parser {
//! # rusty_lr::lr1! {
//! # %tokentype char;
//! # %start Expr;
//! # %allow shift_reduce_conflict('-');
//!
//! # Expr(i32)
//! #     : left=Expr '-' right=Expr { left - right }
//! #     | digit=['0'-'9'] { digit.to_digit(10).unwrap() as i32 }
//! #     ;
//! # }
//! # }
//! let mut context = parser::ExprContext::with_default_userdata();
//! let (first, _) = context.parse("7-3-1").unwrap();
//!
//! context.reset(());
//! let results = context.parse_all("7-3-1").unwrap();
//! let mut values: Vec<_> = results.map(|(n, _)| n).collect();
//! assert_eq!(values[0], first);
//! values.sort_unstable();
//! assert_eq!(values, [3, 5]);
//! ```
//!
//! Each `%start` generates a context, here `ExprContext`.
//! [`parse()`](parser::nondeterministic::Context::parse) reads through EOF and returns
//! the first successful `(value, userdata)` pair. Call `reset(userdata)` to reuse
//! the context for a new parse.
//! [`parse_all()`](parser::nondeterministic::Context::parse_all) finds that same
//! pair immediately and returns an iterator that searches for more results on
//! demand. Dropping it skips any unexplored branches.
//!
//! To choose left associativity, replace `%allow shift_reduce_conflict('-');`
//! with `%left '-';`. The parser then returns only `3`.
//!
//! ## Working with a partially parsed input
//!
//! When input arrives incrementally, call `feed()` for a token or `feed_many()`
//! for a chunk. Finish with `accept()` or `accept_all()` at EOF.
//!
//! The generated context exposes the methods of [`Context`](parser::nondeterministic::Context).
//! Its `can_feed`, `can_accept`, `can_panic` and `expected_token` queries consider
//! saved alternatives without running Rust actions. An action can still reject
//! a path that these queries consider possible. With the `tree` feature, call
//! `context.to_tree_list()` to inspect the active syntax tree.
//!
//! Use `userdata_mut()` to edit the active branch. Put updates that need to run
//! again during replay in a reduce action. To abandon the current branch, call
//! [`discard_branch()`](parser::nondeterministic::Context::discard_branch).
//! It returns the discarded user data. Check `!context.is_invalid()` to see if another
//! branch survived.
//!
//! ## Checking a grammar
//!
//! Run `rustylr --analyze src/grammar.rustylr` to check a grammar without writing code.
//! Use `%deny conflicts;` to reject all unresolved choices or `%deny ambiguity;`
//! to reject only confirmed ambiguities. In this grammar either repetition can
//! consume the first `a`, even though the first repetition is lazy.
//!
// A missing macro must not count as the expected ambiguity error.
#![cfg_attr(feature = "derive", doc = "```compile_fail")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! # rusty_lr::lr1! {
//! %deny ambiguity;
//! %tokentype char;
//! %start S;
//! S: 'a'*? 'a'*;
//! # }
//! ```
//!
//! See the [grammar reference](https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md)
//! for patterns, Rust actions, source locations and error recovery.

#![cfg_attr(not(feature = "std"), no_std)]

pub use rusty_lr_core::*;
#[cfg(feature = "derive")]
pub use rusty_lr_derive::*;

/// tools for build.rs
#[cfg(feature = "build")]
pub mod build {
    pub use rusty_lr_buildscript::*;
}
