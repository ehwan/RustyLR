use super::*;
use quote::quote;

mod codegen_and_optim;
mod parsing;
mod type_and_diagnostics;
mod warnings;

pub(super) fn build_grammar_only(input: proc_macro2::TokenStream) -> Grammar {
    let args = Grammar::parse_args(input).expect("Failed to parse grammar args");
    Grammar::from_grammar_args(args).expect("Failed to build grammar")
}

pub(super) fn build_full(input: proc_macro2::TokenStream) -> Grammar {
    let mut grammar = build_grammar_only(input);
    grammar.optimize(100);
    grammar.builder = grammar.create_builder().expect("Failed to create builder");
    grammar.build_grammar();
    grammar
}
