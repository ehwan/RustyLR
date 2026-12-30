//! Procedural macros for embedding RustyLR grammars in Rust.
//!
//! Enable the `derive` feature on [`rusty_lr`](https://docs.rs/rusty_lr) to use these macros.

use proc_macro::TokenStream;
use quote::quote;

/// Generate a Rust parser from a grammar with embedded Rust actions.
///
/// Reports the most severe unsuppressed conflict and counts all visible
/// groups. Use `lr1_with_diagnostics!` for individual reports.
#[proc_macro]
pub fn lr1(input: TokenStream) -> TokenStream {
    expand(input, false)
}

/// Generate the same parser as `lr1!` and report every visible conflict group.
/// Only confirmed ambiguities use Rust's `deprecated` lint.
#[proc_macro]
pub fn lr1_with_diagnostics(input: TokenStream) -> TokenStream {
    expand(input, true)
}

fn expand(input: TokenStream, per_group: bool) -> TokenStream {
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

    let mut grammar = match Grammar::from_grammar_args_with_diagnostics(grammar_args) {
        Ok(grammar) => grammar,
        Err((_, Some(report))) => {
            // Stable macros have one primary span. Include all alternatives
            // in the message instead of emitting one error per token.
            let span = span_manager.get_span_in_location(&report.primary_locations()[0]);
            let message = report.format_plain(false);
            return quote::quote_spanned! {span=> compile_error!(#message);}.into();
        }
        Err((e, None)) => return e.to_compile_error(&span_manager).into(),
    };
    grammar.optimize(15);
    grammar.builder = match grammar.create_builder() {
        Ok(builder) => builder,
        Err(e) => return e.to_compile_error(&span_manager).into(),
    };
    grammar.build_grammar();
    let conflict_errors = grammar.render_conflict_errors();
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

    let mut output = grammar.emit_compiletime();
    for warning in &grammar.warnings {
        if matches!(
            warning,
            rusty_lr_parser::error::Warning::SubstitutionTypo { .. }
                | rusty_lr_parser::error::Warning::ListAllocator { .. }
        ) {
            // Invalid Rust types can stop compilation before rustc runs deprecated
            // lints. Report the suggestion during expansion in both macros.
            if !grammar.is_warning_allowed(warning) {
                let span = grammar
                    .span_manager
                    .get_span_in_location(&warning.locations()[0])
                    .unwrap();
                eprintln!(
                    "warning[{}]: {}:{}:{}: {}",
                    warning.name(),
                    span.file(),
                    span.line(),
                    span.column(),
                    grammar.render_warning(warning).format_build_conflict(" | ")
                );
            }
        } else {
            output.extend(warning.to_compile_warning(&grammar, &span_manager));
        }
    }
    // Cost notes remain visible even when every conflict is suppressed.
    for info in &grammar.infos {
        if matches!(info, rusty_lr_parser::error::Info::RecursiveMerge { .. })
            && !grammar.is_info_allowed(info)
        {
            eprintln!(
                "note: {}",
                grammar
                    .render_build_info(info)
                    .format_build_conflict("\n  ")
            );
        }
    }
    for diagnostic in grammar.render_build_conflicts(per_group) {
        use rusty_lr_parser::grammar::DiagnosticLevel;
        let mut message = diagnostic.format_build_conflict("\n  ");
        if !diagnostic.notes.is_empty() {
            message.push_str("\n  see all groups with `lr1_with_diagnostics!`");
        }
        // Stable proc macros have no note or hint lint. Keep these out of
        // deny(warnings) builds while still reporting them during expansion.
        match diagnostic.level {
            DiagnosticLevel::Help => eprintln!("hint: {message}"),
            DiagnosticLevel::Note => eprintln!("note: {message}"),
            DiagnosticLevel::Warning => {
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
            DiagnosticLevel::Error => unreachable!(),
        }
    }
    output.into()
}
