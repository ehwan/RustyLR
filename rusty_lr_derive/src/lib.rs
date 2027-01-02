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
    expand(input, Expansion::Summary)
}

/// Generate the same parser as `lr1!` and report every visible conflict group.
/// Only confirmed ambiguities use Rust's `deprecated` lint.
#[proc_macro]
pub fn lr1_with_diagnostics(input: TokenStream) -> TokenStream {
    expand(input, Expansion::All)
}

/// Generate the same parser as [`lr1!`] and check this expansion when
/// `rustylr-verify` is available. A missing verifier produces a warning.
/// An invalid certificate or verifier failure is a compilation error.
/// Enable the `derive` and `verification` features on `rusty_lr`.
#[cfg(feature = "verification")]
#[proc_macro]
pub fn lr1_with_verification(input: TokenStream) -> TokenStream {
    expand(input, Expansion::Verify)
}

#[derive(PartialEq)]
enum Expansion {
    Summary,
    All,
    #[cfg(feature = "verification")]
    Verify,
}

fn expand(input: TokenStream, mode: Expansion) -> TokenStream {
    let per_group = mode == Expansion::All;
    let input = input.into();
    use rusty_lr_parser::grammar::Grammar;
    #[cfg(feature = "verification")]
    let required = matches!(option_env!("RUSTYLR_REQUIRE_MACRO_VERIFICATION"), Some("1"));
    #[cfg(feature = "verification")]
    let verify = required || mode == Expansion::Verify;
    #[cfg(not(feature = "verification"))]
    let verify = false;
    let parsed = match rusty_lr_parser::grammar::ParsedGrammar::parse(input, verify) {
        Ok(parsed) => parsed,
        Err((e, span_manager)) => return e.to_compile_error(&span_manager).into(),
    };

    let grammar_args = &parsed.args;
    let span_manager = grammar_args.span_manager.clone();
    match Grammar::arg_check_error(grammar_args) {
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

    let mut grammar = match parsed.lower() {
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
    // Cargo can unify the host-side generator features with a build script.
    // Require an explicit invocation or a dedicated verification build of
    // the test suite. Cargo tracks option_env! when reusing the proc macro.
    #[cfg(feature = "verification")]
    if verify {
        match grammar.prepare_verification(required) {
            Ok(Some(warning)) => eprintln!("warning: {warning}"),
            Ok(None) => {}
            Err(err) => return quote! { compile_error!(#err); }.into(),
        }
    }
    grammar.optimize(15);
    grammar.builder = match grammar.create_builder() {
        Ok(builder) => builder,
        Err(e) => return e.to_compile_error(&span_manager).into(),
    };
    grammar.build_grammar();
    let conflict_errors = grammar.render_conflict_errors();
    // Report expansion-time warnings even on a denied conflict. Only a
    // successful expansion needs the tokens that trigger compiler lints.
    let mut warning_tokens = proc_macro2::TokenStream::new();
    for warning in &grammar.warnings {
        if matches!(
            warning,
            rusty_lr_parser::error::Warning::DeprecatedDirective { .. }
                | rusty_lr_parser::error::Warning::SubstitutionTypo { .. }
                | rusty_lr_parser::error::Warning::ListAllocator { .. }
                | rusty_lr_parser::error::Warning::ValuelessReference { .. }
        ) {
            // An obsolete directive should remain a warning under deny(warnings).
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
        } else if conflict_errors.is_empty() {
            warning_tokens.extend(warning.to_compile_warning(&grammar, &span_manager));
        }
    }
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
    #[cfg(feature = "verification")]
    if verify && let Err(err) = grammar.verify_parsed_emission(None, Default::default()) {
        let message = format!("Generator verification failed: {err}");
        return quote! { compile_error!(#message); }.into();
    }
    output.extend(warning_tokens);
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
