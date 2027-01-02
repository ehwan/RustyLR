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
//! feature. See the [`no_std` setup](https://github.com/ehwan/RustyLR/blob/main/RUNTIME.md#no_std-support).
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
//! # fn main() -> Result<(), parser::ParseError> {
//! let mut context = parser::ExprContext::new();
//! let first = context.parse("7-3-1")?;
//!
//! context.reset();
//! let mut values = Vec::new();
//! for result in context.parse_all("7-3-1")? {
//!     let value = result?;
//!     values.push(value);
//! }
//! assert_eq!(values[0], first);
//! values.sort_unstable();
//! assert_eq!(values, [3, 5]);
//! # Ok(())
//! # }
//! ```
//!
//! Each `%start` generates a context, here `ExprContext`.
//! [`parse()`](parser::nondeterministic::Context::parse) reads through EOF and returns
//! the first successful start value. Call `reset()` to reuse
//! the context for a new parse.
//! [`parse_all()`](parser::nondeterministic::Context::parse_all) finds that same
//! value immediately and returns an iterator that searches for more results on
//! demand. Each item is a `Result` because backtracking can run out of storage.
//! After an allocation error the iterator ends. Dropping it skips any unexplored branches.
//!
//! To choose left associativity, replace `%allow shift_reduce_conflict('-');`
//! with `%left '-';`. The parser then returns only `3`.
//!
//! ## Choosing an allocator and handling failures
//!
//! `new` uses `Global`. Pass a handle to `new_in` to use a different allocator
//! for the parser and generated semantic values. Both return a context directly.
//! Each constructor has a `try_` variant, such as `try_new` or
//! `try_with_stack_capacity_in`, to handle allocation failures during construction.
//! A reference can serve as the handle. In a grammar, `$allocator` names its
//! type and `allocator` gives a reduce action the handle itself.
//!
//! The generated `ParseError<A>` is a [`Failure`](parser::Failure) in both
//! cases. Only `Failure::Syntax` carries an input position. The `?` operator
//! also converts [`AllocationError`](parser::AllocationError) from a `try_`
//! method or iterator item into `Failure::Allocation`. For example, use
//! `context.try_reset()?` to handle a failure to allocate fresh stacks.
//!
#![cfg_attr(feature = "derive", doc = "```rust")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! use rusty_lr::parser::Failure;
//! use std::alloc::System;
//!
//! mod parser {
//!     rusty_lr::lr1! {
//!         %tokentype char;
//!         %start Word;
//!         Word(Vec<char, $allocator>): letters=['a'-'z']+ { letters };
//!     }
//! }
//!
//! fn read(input: &str) -> Result<Vec<char>, parser::ParseError> {
//!     let mut context = parser::WordContext::try_new()?;
//!     let letters = context.parse(input)?;
//!     Ok(letters)
//! }
//!
//! match read("abc") {
//!     Ok(word) => assert_eq!(word, ['a', 'b', 'c']),
//!     Err(Failure::Syntax(e)) => eprintln!("Rejected token {}", e.input_index),
//!     Err(Failure::Allocation(e)) => eprintln!("{e}"),
//! }
//!
//! let mut context = parser::WordContext::new();
//! let error = context.parse("abc!")
//!     .unwrap_err().into_syntax().unwrap();
//! assert_eq!(error.input_index, 3);
//! assert!(error.expected_token_str().unwrap().any(|name| name == "eof"));
//!
//! let arena = System;
//! let mut context = parser::WordContext::new_in(&arena);
//! let word = context.parse("abc").unwrap();
//! drop(context);
//! let _: &Vec<char, &System> = &word;
//! assert!(std::ptr::eq(*word.allocator(), &arena));
//! ```
//!
//! On syntax failure, [`expected_tokens()`](parser::nondeterministic::ParseError::expected_tokens)
//! borrows the terminal classes computed from the failing branches.
//! Use `expected_token_str()` for their names.
//!
//! The allocator must outlive values that retain it. Ordinary Rust allocations
//! inside user code, such as `vec![]` and `String::new()` followed by `push`,
//! follow that code's own allocator and failure policy. See
//! [`AllocationError`](parser::AllocationError) for recovery after a failure.
//!
//! ## Reporting action errors
//!
//! The generated error implements [`core::error::Error`] when the token
//! and action error implement `Debug`. A custom token needs no `Display`
//! implementation to propagate failures with `?` to `Box<dyn std::error::Error>`.
//! To print action messages via `Display`, wrap the failure in a
//! [`Report`](parser::Report). You can also return a report from `main`.
#![cfg_attr(feature = "derive", doc = "```rust")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! use rusty_lr::parser::{ErrorKind, Report};
//!
//! mod parser {
//!     rusty_lr::lr1! {
//!         %tokentype char;
//!         %error &'static str;
//!         %start Value;
//!         Value(u8): digits=['0'-'9']+ {
//!             digits.into_iter().collect::<String>().parse().map_err(|_| "out of range")?
//!         };
//!     }
//! }
//!
//! fn read(input: &str) -> Result<u8, Report<parser::ParseError>> {
//!     let mut context = parser::ValueContext::try_new()?;
//!     let value = context.parse(input)?;
//!     Ok(value)
//! }
//!
//! let report = read("256").unwrap_err();
//! assert!(report.to_string().contains("out of range"));
//! let error = report.0;
//! assert_eq!(error.kind(), ErrorKind::Action);
//! assert_eq!(error.input_index(), Some(3));
//! assert!(error.term().unwrap().is_eof());
//! assert!(error.action_errors().copied().eq(["out of range"]));
//! ```
//!
//! To keep the span chosen by an action, use [`SpannedError`](parser::SpannedError).
//! Enable the `source` feature for underlined UTF-8 excerpts. See
//! [showing the source of an error](https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#showing-the-source-of-an-error).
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
//! `context.to_tree_list()` to inspect the active syntax tree. Use the
//! corresponding `try_` methods to handle allocation failures. A failed
//! query leaves the active search usable.
//!
//! To abandon the current branch, call
//! [`discard_branch()`](parser::nondeterministic::Context::discard_branch).
//! It returns `true` if there was a branch to discard. Use
//! [`try_discard_branch()`](parser::nondeterministic::Context::try_discard_branch)
//! to handle allocation failures during replay.
//! Check `!context.is_invalid()` to see if another branch survived.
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
//! Rust type checks a reduce action even if the generated parser can skip
//! computing its unused value. Here the action must produce an `i32`.
#![cfg_attr(feature = "derive", doc = "```compile_fail,E0308")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! # rusty_lr::lr1! {
//! %tokentype char;
//! %start Root;
//! Root: Item!;
//! Item(i32): 'x' { "wrong" };
//! # }
//! ```
//!
//! A specialized list still has to pass Rust's original method lookup.
//! Here a second trait makes `xs.into_iter()` ambiguous even if the
//! parser could otherwise fold the numbers as they arrive.
#![cfg_attr(feature = "derive", doc = "```compile_fail,E0034")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! trait AlsoIntoIter { fn into_iter(self); }
//! impl<A: std::alloc::Allocator> AlsoIntoIter for Vec<u16, A> {
//!     fn into_iter(self) {}
//! }
//! # rusty_lr::lr1! {
//! %tokentype char;
//! %start Sum;
//! Sum(u16): xs=Item+ { xs.into_iter().fold(0u16, |a, b| a.wrapping_add(b)) };
//! Item(u16): 'a' { 1u16 };
//! # }
//! ```
//!
//! A valueless action still reports a forgotten `?` under `deny(unused_must_use)`.
#![cfg_attr(feature = "derive", doc = "```compile_fail")]
#![cfg_attr(not(feature = "derive"), doc = "```ignore")]
//! #![deny(unused_must_use)]
//! # fn validate(_: char) -> Result<(), &'static str> { Err("invalid") }
//! # rusty_lr::lr1! {
//! %tokentype char;
//! %error &'static str;
//! %start Root;
//! Root: Check;
//! Check: ch='a' { validate(ch) };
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
