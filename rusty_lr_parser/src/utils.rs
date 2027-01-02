// constants and utility functions for macro-generation

use crate::parser::location::Location;
use proc_macro2::Ident;

pub static AUGMENTED_NAME: &str = "Augmented";
pub static EOF_NAME: &str = "eof";
pub static ERROR_NAME: &str = "error";
pub static TERMINAL_STACK_NAME: &str = "__rustylr_generated_terminal_stack";
pub static OTHERS_TERMINAL_NAME: &str = "__rustylr_other_terminals";

/// Match quote's handling of an Ident embedded in a longer generated name.
pub(crate) fn ident_fragment(name: &str) -> &str {
    name.strip_prefix("r#").unwrap_or(name)
}

/// Parentheses and invisible delimiters inserted around an interpolated
/// Rust expression both preserve its value. Attributes can change it.
pub(crate) fn ungroup(mut expr: &syn::Expr) -> &syn::Expr {
    loop {
        expr = match expr {
            syn::Expr::Paren(p) if p.attrs.is_empty() => &p.expr,
            syn::Expr::Group(g) if g.attrs.is_empty() => &g.expr,
            _ => return expr,
        };
    }
}

pub(crate) fn value_ident(expr: &syn::Expr) -> Option<&Ident> {
    let syn::Expr::Path(p) = ungroup(expr) else {
        return None;
    };
    if p.attrs.is_empty() && p.qself.is_none() {
        p.path.get_ident()
    } else {
        None
    }
}

pub(crate) fn location_variable_name(varname: &str) -> String {
    format!("__rustylr_location_{}", ident_fragment(varname))
}

/// Build an Ident from a string and Location using the SpanManager.
pub(crate) fn ident_from_located(
    name: &str,
    location: &Location,
    span_manager: &crate::parser::location::SpanManager,
) -> Ident {
    let span = span_manager.get_span_in_location(location);
    Ident::new(name, span)
}
