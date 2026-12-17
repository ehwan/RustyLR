//! This crate provides a procedural macro to generate a parser from a grammar.
//!
//! This crate is private and not intended to be used directly.
//! Please use the [`rusty_lr`](https://crates.io/crates/rusty_lr) crate instead.

use proc_macro::TokenStream;
use quote::quote;

/// Build a parser table from a grammar definition.
///
/// This macro will generate a `Parser` and `Context` structs.
#[proc_macro]
pub fn lr1(input: TokenStream) -> TokenStream {
    expand(input, false)
}

/// Generate the same parser as `lr1!` and emit unsuppressed GLR conflict
/// diagnostics as deprecation warnings on stable Rust.
#[proc_macro]
pub fn lr1_with_diagnostics(input: TokenStream) -> TokenStream {
    expand(input, true)
}

fn expand(input: TokenStream, show_conflicts: bool) -> TokenStream {
    let input = input.into();
    use rusty_lr_parser::grammar::Grammar;
    let grammar_args = match Grammar::parse_args(input) {
        Ok(grammar_args) => grammar_args,
        Err((e, span_manager)) => return e.to_compile_error(&span_manager).into(),
    };

    let span_manager = grammar_args.span_manager.clone();
    match Grammar::arg_check_error(&grammar_args) {
        Ok(_) => {}
        Err(e) => return e.to_compile_error(&span_manager).into(),
    };

    // If there are any errors in the grammar arguments, emit compile errors.
    if !grammar_args.error_recovered.is_empty() {
        let mut output = proc_macro2::TokenStream::new();
        for error in &grammar_args.error_recovered {
            for span in span_manager.get_spans_in_location(&error.location) {
                let message = format!("{}\n >>> refer to: {}", error.message, error.link,);
                output.extend(quote::quote_spanned! {
                    span=>
                    compile_error!(#message);
                });
            }
        }
        return output.into();
    }

    let mut grammar = match Grammar::from_grammar_args(grammar_args) {
        Ok(grammar) => grammar,
        Err(e) => return e.to_compile_error(&span_manager).into(),
    };
    grammar.optimize(15);
    grammar.builder = match grammar.create_builder() {
        Ok(builder) => builder,
        Err(e) => return e.to_compile_error(&span_manager).into(),
    };
    let diags = grammar.build_grammar();
    if !grammar.glr {
        let conflict_errors = grammar.render_conflict_errors(&diags);
        if !conflict_errors.is_empty() {
            let mut output = proc_macro2::TokenStream::new();
            for rendered in conflict_errors {
                let message = rendered.format_plain(false);
                let primary_locs = rendered.primary_locations();
                if let Some(first_loc) = primary_locs.first() {
                    let span = span_manager.get_span_in_location(first_loc);
                    output.extend(quote::quote_spanned! {
                        span=>
                        compile_error!(#message);
                    });
                } else {
                    output.extend(quote! {
                        compile_error!(#message);
                    });
                }
            }
            return output.into();
        }
    }

    // Emit the generated parser code at compile-time.
    let mut output = grammar.emit_compiletime();
    // Append any grammar warnings to the output TokenStream, mapping them
    // to their respective locations in the source code.
    for warning in &grammar.warnings {
        output.extend(warning.to_compile_warning(&grammar, &span_manager));
    }
    if show_conflicts {
        for info in &grammar.infos {
            if !info.is_glr_conflict() || grammar.is_info_allowed(info) {
                continue;
            }
            let diagnostic = grammar.render_info(info);
            let message = format!(
                "{}\nTo suppress, add `{}`.",
                diagnostic.format_plain(false),
                info.suggestion(&grammar)
            );
            let span = diagnostic
                .primary_locations()
                .first()
                .map(|loc| span_manager.get_span_in_location(loc))
                .unwrap_or_else(proc_macro2::Span::call_site);
            output.extend(quote::quote_spanned! {
                span=>
                const _: () = {
                    #[deprecated(note = #message)]
                    struct GlrConflict;
                    let _ = GlrConflict;
                };
            });
        }
    }
    output.into()
}
