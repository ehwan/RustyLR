//! Analyze the rewritten action once, before grammar optimization. Binding
//! liveness and permission to skip evaluation are separate questions.

use std::collections::BTreeSet;

use proc_macro2::{Ident, TokenStream, TokenTree};
use syn::visit::{self, Visit};
use syn::{Expr, Pat, Stmt};

use crate::utils;

#[derive(Debug, Clone)]
pub struct CustomReduceAction {
    pub body: TokenStream,
    reads: BTreeSet<String>,
    value_only: bool,
    /// Follow this source expression through unit inlining and liveness.
    pub(crate) check_id: Option<usize>,
    /// A discarded result still determines the expected type of a retained action.
    pub(crate) discarded_type: Option<TokenStream>,
}

impl CustomReduceAction {
    pub fn new(body: TokenStream) -> Self {
        let mut scan = Scan::default();
        match syn::parse2::<Expr>(body.clone()) {
            Ok(expr) => scan.visit_expr(&expr),
            // New Rust syntax must still reach rustc. Keep the original
            // token-based approximation when syn cannot parse it.
            Err(_) => scan.visit_token_stream(&body),
        }
        let value_only = !scan.opaque
            && ![
                utils::USER_DATA_PARAMETER_NAME,
                "__rustylr_location0",
                "allocator",
            ]
            .iter()
            .any(|&name| scan.reads.contains(name));
        Self {
            body,
            reads: scan.reads,
            value_only,
            check_id: None,
            discarded_type: None,
        }
    }

    pub(crate) fn contains_ident(&self, name: &str) -> bool {
        self.reads.contains(utils::ident_fragment(name))
    }

    pub(crate) fn can_skip_if_unused(&self) -> bool {
        self.value_only
    }
}

#[derive(Default)]
struct Scan {
    reads: BTreeSet<String>,
    shadowed: Vec<String>,
    opaque: bool,
}

impl Scan {
    fn read(&mut self, ident: &Ident) {
        let name = ident.to_string();
        let name = utils::ident_fragment(&name);
        if !self.shadowed.iter().any(|s| s == name) {
            self.reads.insert(name.to_owned());
        }
    }

    fn bind(&mut self, pat: &Pat) {
        if let Pat::Ident(p) = pat
            && p.attrs.is_empty()
            && p.subpat.is_none()
        {
            self.shadowed
                .push(utils::ident_fragment(&p.ident.to_string()).to_owned());
        } else {
            self.opaque = true;
        }
    }

    // A macro can take a format string through another macro. Look inside
    // every string argument, including raw strings and escaped braces. Keep
    // possible width and precision arguments as well as the formatted value.
    fn captures(&mut self, text: &str) {
        if !text.contains('{') {
            return;
        }
        // Do not assume a closing brace ends a field. It can also be
        // the fill character in "{x:}>width$}". Rust format separators
        // are ASCII. Keep non-ASCII characters in candidate names.
        let separator = |c: char| c.is_ascii() && !c.is_ascii_alphanumeric() && c != '_';
        let mut rest = text;
        while let Some((_, field)) = rest.split_once('{') {
            // A spurious alias could move a non-Copy positional argument.
            if let Some(after_escape) = field.strip_prefix('{') {
                rest = after_escape;
                continue;
            }
            let name = field.split(separator).next().unwrap();
            if !name.is_empty() {
                self.reads.insert(name.to_owned());
            }
            rest = field;
        }
        for (offset, _) in text.match_indices('$') {
            let part = text[..offset].rsplit(separator).next().unwrap();
            let name = part.trim_start_matches(|c: char| c.is_ascii_digit());
            if !name.is_empty() {
                self.reads.insert(name.to_owned());
            }
        }
    }
}

impl<'ast> Visit<'ast> for Scan {
    fn visit_expr(&mut self, expr: &'ast Expr) {
        // Whitelist expressions that only assemble values. Even an apparently
        // simple call or operator could invoke user Rust. In particular, a
        // return or ? inside a nested expression can reject the reduction.
        self.opaque |= !matches!(
            expr,
            Expr::Lit(_)
                | Expr::Path(_)
                | Expr::Tuple(_)
                | Expr::Array(_)
                | Expr::Struct(_)
                | Expr::Paren(_)
                | Expr::Group(_)
                | Expr::Block(_)
                | Expr::Cast(_)
        );
        visit::visit_expr(self, expr);
    }

    fn visit_expr_path(&mut self, path: &'ast syn::ExprPath) {
        if let Some(ident) = path.path.get_ident() {
            self.read(ident);
        }
        visit::visit_expr_path(self, path);
    }

    fn visit_block(&mut self, block: &'ast syn::Block) {
        let base = self.shadowed.len();
        for stmt in &block.stmts {
            self.visit_stmt(stmt);
            match stmt {
                // An initializer can still read the previous binding. A
                // conditional binding might disappear under cfg.
                Stmt::Local(local) if local.attrs.is_empty() => self.bind(&local.pat),
                Stmt::Expr(..) => {}
                _ => self.opaque = true,
            }
        }
        self.shadowed.truncate(base);
    }

    fn visit_attribute(&mut self, attr: &'ast syn::Attribute) {
        self.visit_token_stream(&quote::quote!(#attr));
    }

    fn visit_token_stream(&mut self, tokens: &'ast TokenStream) {
        // Macros and verbatim syntax are opaque, even if the tokens happen
        // to look like ordinary Rust expressions.
        self.opaque = true;
        for token in tokens.clone() {
            match token {
                TokenTree::Group(g) => self.visit_token_stream(&g.stream()),
                TokenTree::Ident(ident) => {
                    self.reads
                        .insert(utils::ident_fragment(&ident.to_string()).to_owned());
                }
                TokenTree::Literal(lit) => {
                    if let Ok(s) = syn::parse2::<syn::LitStr>(TokenTree::Literal(lit).into()) {
                        self.captures(&s.value());
                    }
                }
                TokenTree::Punct(_) => {}
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::CustomReduceAction;
    use quote::quote;

    #[test]
    fn dependencies_are_free_value_paths() {
        let a = CustomReduceAction::new(quote! {{
            let hidden = 1;
            let source = source;
            { let outer = hidden; outer }
            #[cfg(any())] let conditional = 2;
            Item { field: source.field, shorthand, other: module::other(outer, conditional, r#x) }
        }});
        for name in ["source", "shorthand", "outer", "conditional", "x", "r#x"] {
            assert!(a.contains_ident(name), "{name}");
        }
        for name in ["hidden", "Item", "field", "other", "module"] {
            assert!(!a.contains_ident(name), "{name}");
        }
    }

    #[test]
    fn opaque_tokens_keep_captures_and_forbid_elision() {
        for tokens in [
            quote! {{ log!(r#id, format!(r"{x:}>width$.precision$}")) }},
            quote! {{ log!(id, "\x7bx:0width$.precision$}") }},
            quote! { not valid Rust (id, "{x:width$.precision$}") },
        ] {
            let a = CustomReduceAction::new(tokens);
            for name in ["id", "x", "width", "precision"] {
                assert!(a.contains_ident(name), "{name} in {}", a.body);
            }
            assert!(!a.can_skip_if_unused());
        }
        let a = CustomReduceAction::new(quote! {{ format!("{{escaped}} {{{captured}}}") }});
        assert!(!a.contains_ident("escaped"));
        assert!(a.contains_ident("captured"));
    }

    #[test]
    fn only_known_value_construction_is_skippable() {
        for expr in [
            quote!(1),
            quote!((x, y as u32)),
            quote!(Node { x, data: [y, z] }),
            quote!({
                let data = x;
                data
            }),
        ] {
            assert!(
                CustomReduceAction::new(quote! {{ #expr }}).can_skip_if_unused(),
                "{expr}"
            );
        }
        for expr in [
            quote!(return Err("invalid")),
            quote!(result?),
            quote!(data),
            quote!(*data += 1),
            quote!(__rustylr_location0),
            quote!(allocator),
            quote!(check(value)),
            quote!(value.method()),
            quote!(value + 1),
            quote!(value[0]),
            quote!(reject!()),
            quote!(panic!()),
            quote!(
                #[cfg(test)]
                value
            ),
        ] {
            let a = CustomReduceAction::new(quote! {{ (1, { #expr }, 2) }});
            assert!(!a.can_skip_if_unused(), "{expr}");
        }
    }
}
