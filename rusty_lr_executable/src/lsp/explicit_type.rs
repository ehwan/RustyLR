//! Make one inferred result explicit without changing the grammar's types.

use super::analysis::Types;
use super::documents::Document;
use super::grammar;
use super::position::Source;
use lsp_types::{CodeAction, CodeActionKind, Range, TextEdit};
use proc_macro2::TokenTree;
use rusty_lr_parser::GrammarArgs;
use rusty_lr_parser::grammar::Grammar;
use std::sync::OnceLock;

pub(super) struct Placeholder {
    rule: usize,
    offset: usize,
    // Only probe the edited grammar when the user targets this declaration.
    // Failed probes are just as stable for the lifetime of this revision.
    replacement: OnceLock<Option<String>>,
}

impl Placeholder {
    pub fn collect(args: &GrammarArgs, content: &str) -> Vec<Self> {
        if !args.error_recovered.is_empty() {
            return Vec::new();
        }
        args.rules
            .iter()
            .enumerate()
            .filter_map(|(rule, def)| {
                let mut tokens = def.typename.clone()?.into_iter().peekable();
                if matches!(tokens.peek(), Some(TokenTree::Ident(id)) if id == "box") {
                    tokens.next();
                }
                let TokenTree::Ident(id) = tokens.next()? else {
                    return None;
                };
                if id != "_" || tokens.next().is_some() {
                    return None;
                }
                let span = id.span().byte_range();
                (content.get(span.clone()) == Some("_")).then(|| Self {
                    rule,
                    offset: span.start,
                    replacement: OnceLock::new(),
                })
            })
            .collect()
    }
}

pub(super) fn action(doc: &Document, selection: Range) -> Option<CodeAction> {
    let source = &doc.source;
    let (name, edit) = edit(source, selection)?;
    Some(CodeAction {
        title: format!("Make the result type of `{name}` explicit"),
        kind: Some(CodeActionKind::REFACTOR_REWRITE),
        edit: Some(super::workspace_edit(
            source.uri.clone()?,
            Some(doc.version),
            vec![edit],
        )),
        ..Default::default()
    })
}

fn edit(source: &Source, selection: Range) -> Option<(&str, TextEdit)> {
    let start = source.offset(selection.start);
    let end = source.offset(selection.end);
    if start > end || source.range(start..end) != selection {
        return None;
    }
    // A cursor may touch either edge. Avoid starting an analysis for ordinary
    // cursor movement elsewhere in the document.
    let bytes = source.text().as_bytes();
    let selected = if start == end {
        start.saturating_sub(1)..(end + 1).min(bytes.len())
    } else {
        start..end
    };
    if !bytes[selected.clone()].contains(&b'_') {
        return None;
    }
    let analysis = source.analysis()?;
    let types = analysis.types.as_ref()?;
    let mut targets = analysis
        .placeholders
        .iter()
        .filter(|p| selected.contains(&p.offset));
    let target = targets.next()?;
    if targets.next().is_some() {
        return None;
    }
    let name = &analysis.rules[target.rule].declaration.name;
    let span = target.offset..target.offset + 1;
    let replacement = target
        .replacement
        .get_or_init(|| checked_replacement(source.text(), span.clone(), types, name))
        .as_ref()?;
    Some((name, TextEdit::new(source.range(span), replacement.clone())))
}

fn checked_replacement(
    content: &str,
    span: std::ops::Range<usize>,
    types: &Types,
    name: &str,
) -> Option<String> {
    let (ty, _) = types.nonterminal_type(name)?;
    let text = spelling(&syn::parse_str(ty?).ok()?)?;
    let mut edited = content.to_owned();
    edited.replace_range(span, &text);

    // Only (_) permits implicit tuple actions. Also, making a type known
    // earlier can change which alternative seeds another rule's inference.
    let args = grammar::parse_args(&edited).ok()?;
    if !args.error_recovered.is_empty() || Grammar::arg_check_error(&args).is_err() {
        return None;
    }
    // Expanding $Name in a Rust fragment could put the new type in a
    // different scope, including inside a macro or a locally shadowed path.
    let mut referenced = false;
    grammar::visit_substitutions(&args, |_, ident, _| referenced |= ident == name);
    if referenced {
        return None;
    }
    let grammar = grammar::resolve_grammar(&args)?;
    for rule in &args.rules {
        let name = rule.name.value();
        let (old, boxed) = types.nonterminal_type(name)?;
        let (new, new_boxed) = grammar.nonterminal_type(name)?;
        if boxed != new_boxed || !same_type(old, new) {
            return None;
        }
    }
    Some(text)
}

// Adjacent punctuation in the edit (e.g. >> or >,) can change token
// spacing. Require identical Rust syntax in that case, including path roots.
fn same_type(old: Option<&str>, new: Option<&proc_macro2::TokenStream>) -> bool {
    match (old, new) {
        (None, None) => true,
        (Some(old), Some(new)) => {
            old == new.to_string()
                || matches!((syn::parse_str::<syn::Type>(old), syn::parse2::<syn::Type>(new.clone())),
                (Ok(a), Ok(b)) if a == b)
        }
        _ => false,
    }
}

// Use the generator's resolved spelling, never hover abbreviations. Preserve
// qualification, tuple punctuation and user names containing "Allocator".
// Decline opaque syntax such as type macros, const expressions and inner holes.
fn spelling(ty: &syn::Type) -> Option<String> {
    use syn::{GenericArgument, PathArguments, Type};
    match ty {
        Type::Path(p) if p.qself.is_none() => {
            if p.path.is_ident("__RustyLRAllocator") {
                return Some("$allocator".into());
            }
            let mut text = String::new();
            for segment in &p.path.segments {
                if !text.is_empty() || p.path.leading_colon.is_some() {
                    text.push_str("::");
                }
                let name = segment.ident.to_string();
                if name.starts_with("__rustylr_")
                    || matches!(name.as_str(), "Self" | "__RustyLRAllocator")
                {
                    return None;
                }
                text.push_str(&name);
                match &segment.arguments {
                    PathArguments::None => {}
                    PathArguments::AngleBracketed(args) => {
                        if args.colon2_token.is_some() {
                            text.push_str("::");
                        }
                        text.push('<');
                        for (i, arg) in args.args.iter().enumerate() {
                            if i > 0 {
                                text.push_str(", ");
                            }
                            match arg {
                                GenericArgument::Type(ty) => text.push_str(&spelling(ty)?),
                                GenericArgument::Lifetime(lt) if lt.ident == "static" => {
                                    text.push_str("'static")
                                }
                                _ => return None,
                            }
                        }
                        if args.args.trailing_punct() {
                            text.push(',');
                        }
                        text.push('>');
                    }
                    _ => return None,
                }
            }
            Some(text)
        }
        Type::Tuple(t) => {
            let items = t.elems.iter().map(spelling).collect::<Option<Vec<_>>>()?;
            let comma = if t.elems.trailing_punct() { "," } else { "" };
            Some(format!("({}{comma})", items.join(", ")))
        }
        Type::Paren(p) => Some(format!("({})", spelling(&p.elem)?)),
        Type::Reference(r) if r.lifetime.as_ref()?.ident == "static" => {
            let mutable = if r.mutability.is_some() { "mut " } else { "" };
            Some(format!("&'static {mutable}{}", spelling(&r.elem)?))
        }
        Type::Slice(s) => Some(format!("[{}]", spelling(&s.elem)?)),
        Type::Array(a) => {
            let syn::Expr::Lit(n) = &a.len else {
                return None;
            };
            let syn::Lit::Int(n) = &n.lit else {
                return None;
            };
            Some(format!("[{}; {n}]", spelling(&a.elem)?))
        }
        _ => None,
    }
}

#[cfg(test)]
mod tests;
