//! Analyze the rewritten action once, before grammar optimization. Binding
//! liveness and permission to skip evaluation are separate questions.

use std::collections::BTreeMap;
use std::rc::Rc;

use proc_macro2::{Ident, Span, TokenStream, TokenTree};
use syn::visit::{self, Visit};
use syn::{Expr, Pat, Stmt};

use crate::utils;

#[derive(Debug, Clone)]
pub struct CustomReduceAction {
    pub body: TokenStream,
    // Inlining can copy an action many times. Keep one parsed expression
    // and one set of facts about the original, rewritten source.
    analysis: Rc<Analysis>,
    /// Follow this source expression through unit inlining and liveness.
    pub(crate) check_id: Option<usize>,
    /// A discarded result still determines the expected type of a retained action.
    pub(crate) discarded_type: Option<TokenStream>,
}

#[derive(Debug)]
struct Analysis {
    expr: Option<Expr>,
    source: Option<Span>,
    // Opaque tokens can require a binding without identifying a definite
    // value path suitable for a diagnostic.
    reads: BTreeMap<String, Option<Span>>,
    locals: Vec<Span>,
    uncertain_scope: bool,
    value_only: bool,
}

impl CustomReduceAction {
    pub fn new(body: TokenStream) -> Self {
        let mut expr = syn::parse2::<Expr>(body.clone()).ok();
        let source = match body.clone().into_iter().next() {
            Some(TokenTree::Group(g)) => Some(g.span()),
            _ => None,
        };
        let mut scan = Scan {
            source,
            ..Default::default()
        };
        if let Some(parsed) = &expr {
            scan.visit_expr(parsed);
            if scan.too_deep {
                // Discard partial scope facts. Other recursive visitors
                // (including the list optimizer) must also skip this tree.
                expr = None;
                scan = Scan::default();
            }
        }
        if expr.is_none() {
            // New or unusually deep Rust syntax must still reach rustc.
            scan.visit_token_stream(&body);
        }
        let value_only = !scan.opaque
            && !["__rustylr_location0", "allocator"]
                .iter()
                .any(|&name| scan.reads.contains_key(name));
        Self {
            body,
            analysis: Rc::new(Analysis {
                expr,
                source,
                reads: scan.reads,
                locals: scan.locals,
                uncertain_scope: scan.uncertain_scope,
                value_only,
            }),
            check_id: None,
            discarded_type: None,
        }
    }

    pub(crate) fn expr(&self) -> Option<&Expr> {
        self.analysis.expr.as_ref()
    }

    pub(crate) fn block(&self) -> Option<&syn::Block> {
        match self.expr()? {
            Expr::Block(b) if b.attrs.is_empty() && b.label.is_none() => Some(&b.block),
            _ => None,
        }
    }

    pub(crate) fn contains_ident(&self, name: &str) -> bool {
        self.analysis
            .reads
            .contains_key(utils::ident_fragment(name))
    }

    pub(crate) fn read_span(&self, name: &str) -> Option<Span> {
        // Attributes, mixed macro input and local items make a warning
        // uncertain, even when the binding must stay live.
        if self.analysis.uncertain_scope {
            return None;
        }
        self.analysis
            .reads
            .get(utils::ident_fragment(name))
            .copied()
            .flatten()
    }

    pub(crate) fn local_spans(&self) -> &[Span] {
        &self.analysis.locals
    }

    pub(crate) fn in_source(&self, id: &Ident) -> bool {
        in_source(self.analysis.source, id)
    }

    pub(crate) fn can_skip_if_unused(&self) -> bool {
        self.analysis.value_only
    }
}

// Stable proc_macro does not expose equality of syntax contexts. Veto
// shadowing across a visible expansion boundary. In particular a macro's
// parameter can have the same spelling as a path written in its definition.
fn in_source(source: Option<Span>, id: &Ident) -> bool {
    source.is_none_or(|block| {
        let span = id.span();
        block.start() <= span.start() && span.end() <= block.end() && block.file() == span.file()
    })
}

#[derive(Default)]
struct Scan {
    source: Option<Span>,
    reads: BTreeMap<String, Option<Span>>,
    shadowed: Vec<(String, bool)>,
    locals: Vec<Span>,
    uncertain_scope: bool,
    opaque: bool,
    depth: usize,
    too_deep: bool,
}

fn lint_attribute(attr: &syn::Attribute) -> bool {
    ["allow", "warn", "deny", "forbid", "expect"]
        .iter()
        .any(|name| attr.path().is_ident(name))
}

fn binding_names<'a>(pat: &'a Pat, out: &mut Vec<&'a Ident>) {
    // Conditional subpatterns may disappear before name resolution.
    match pat {
        Pat::Ident(p) if p.attrs.is_empty() => {
            out.push(&p.ident);
            if let Some((_, sub)) = &p.subpat {
                binding_names(sub, out);
            }
        }
        Pat::Type(p) if p.attrs.is_empty() => binding_names(&p.pat, out),
        Pat::Paren(p) if p.attrs.is_empty() => binding_names(&p.pat, out),
        Pat::Reference(p) if p.attrs.is_empty() => binding_names(&p.pat, out),
        Pat::Tuple(p) if p.attrs.is_empty() => {
            for sub in &p.elems {
                binding_names(sub, out);
            }
        }
        Pat::TupleStruct(p) if p.attrs.is_empty() => {
            for sub in &p.elems {
                binding_names(sub, out);
            }
        }
        Pat::Slice(p) if p.attrs.is_empty() => {
            for sub in &p.elems {
                binding_names(sub, out);
            }
        }
        Pat::Struct(p) if p.attrs.is_empty() => {
            for field in &p.fields {
                if field.attrs.is_empty() {
                    binding_names(&field.pat, out);
                }
            }
        }
        Pat::Or(p) if p.attrs.is_empty() => {
            let mut cases = p.cases.iter();
            let Some(first) = cases.next() else { return };
            let mut common = Vec::new();
            binding_names(first, &mut common);
            for case in cases {
                let mut names = Vec::new();
                binding_names(case, &mut names);
                common.retain(|a| {
                    names.iter().any(|b| {
                        utils::ident_fragment(&a.to_string())
                            == utils::ident_fragment(&b.to_string())
                    })
                });
            }
            out.extend(common);
        }
        _ => {}
    }
}

impl Scan {
    fn read(&mut self, ident: &Ident) {
        let name = ident.to_string();
        let name = utils::ident_fragment(&name);
        if self
            .shadowed
            .iter()
            .rev()
            .any(|(s, inside)| s == name && *inside == in_source(self.source, ident))
        {
            self.locals.push(ident.span());
        } else {
            self.reads
                .entry(name.to_owned())
                .or_default()
                .get_or_insert(ident.span());
        }
    }

    fn bind(&mut self, pat: &Pat) {
        let mut names = Vec::new();
        binding_names(pat, &mut names);
        for id in names {
            let inside = in_source(self.source, id);
            self.uncertain_scope |= !inside;
            // A whole let statement can have been interpolated together,
            // including both the declaration and all uses of its local.
            if inside || matches!(pat, Pat::Ident(_)) {
                self.shadowed
                    .push((utils::ident_fragment(&id.to_string()).to_owned(), inside));
            }
        }
    }

    fn scoped(&mut self, visit: impl FnOnce(&mut Self)) {
        let base = self.shadowed.len();
        visit(self);
        self.shadowed.truncate(base);
    }

    fn condition(&mut self, expr: &Expr) {
        // In a let chain, each pattern is visible to the following
        // conditions and the successful arm, never to its own initializer.
        match expr {
            Expr::Binary(b) if b.attrs.is_empty() && matches!(b.op, syn::BinOp::And(_)) => {
                self.descend(|s| {
                    s.condition(&b.left);
                    s.condition(&b.right);
                });
            }
            Expr::Let(l) if l.attrs.is_empty() => {
                self.visit_expr(expr);
                self.bind(&l.pat);
            }
            _ => self.visit_expr(expr),
        }
    }

    // syn parses long postfix and operator chains iteratively. Bound the
    // recursive visitor independently of the parser and of type inference.
    fn descend(&mut self, visit: impl FnOnce(&mut Self)) {
        if self.depth >= 160 {
            self.too_deep = true;
            return;
        }
        self.depth += 1;
        visit(self);
        self.depth -= 1;
    }

    fn attributes(&mut self, attrs: &[syn::Attribute]) {
        for attr in attrs {
            self.visit_attribute(attr);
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
                self.reads.entry(name.to_owned()).or_default();
            }
            rest = field;
        }
        for (offset, _) in text.match_indices('$') {
            let part = text[..offset].rsplit(separator).next().unwrap();
            let name = part.trim_start_matches(|c: char| c.is_ascii_digit());
            if !name.is_empty() {
                self.reads.entry(name.to_owned()).or_default();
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
        self.descend(|s| visit::visit_expr(s, expr));
    }

    fn visit_expr_path(&mut self, path: &'ast syn::ExprPath) {
        if let Some(ident) = path.path.get_ident() {
            self.read(ident);
        }
        visit::visit_expr_path(self, path);
    }

    fn visit_pat_ident(&mut self, p: &'ast syn::PatIdent) {
        self.locals.push(p.ident.span());
        visit::visit_pat_ident(self, p);
    }

    fn visit_expr_closure(&mut self, c: &'ast syn::ExprClosure) {
        self.attributes(&c.attrs);
        if let Some(b) = &c.lifetimes {
            self.visit_bound_lifetimes(b);
        }
        for p in &c.inputs {
            self.visit_pat(p);
        }
        self.visit_return_type(&c.output);
        self.scoped(|s| {
            for p in &c.inputs {
                s.bind(p);
            }
            s.visit_expr(&c.body);
        });
    }

    fn visit_arm(&mut self, a: &'ast syn::Arm) {
        self.attributes(&a.attrs);
        self.scoped(|s| {
            if let Pat::Guard(g) = &a.pat
                && g.attrs.is_empty()
            {
                s.visit_pat(&g.pat);
                s.bind(&g.pat);
                s.condition(&g.guard);
            } else {
                s.visit_pat(&a.pat);
                s.bind(&a.pat);
            }
            s.visit_expr(&a.body);
        });
    }

    fn visit_expr_for_loop(&mut self, e: &'ast syn::ExprForLoop) {
        self.attributes(&e.attrs);
        self.visit_pat(&e.pat);
        self.visit_expr(&e.expr);
        self.scoped(|s| {
            s.bind(&e.pat);
            s.visit_block(&e.body);
        });
    }

    fn visit_expr_while(&mut self, e: &'ast syn::ExprWhile) {
        self.attributes(&e.attrs);
        self.scoped(|s| {
            s.condition(&e.cond);
            s.visit_block(&e.body);
        });
    }

    fn visit_expr_if(&mut self, e: &'ast syn::ExprIf) {
        self.attributes(&e.attrs);
        self.scoped(|s| {
            s.condition(&e.cond);
            s.visit_block(&e.then_branch);
        });
        if let Some((_, other)) = &e.else_branch {
            self.visit_expr(other);
        }
    }

    fn visit_block(&mut self, block: &'ast syn::Block) {
        self.scoped(|s| {
            for stmt in &block.stmts {
                s.visit_stmt(stmt);
                match stmt {
                    // Both the initializer and the diverging else block
                    // can still see the previous binding.
                    Stmt::Local(local) if local.attrs.iter().all(lint_attribute) => {
                        // Better name resolution does not imply that new
                        // forms of destructuring can skip evaluation.
                        s.opaque |= !matches!(&local.pat, Pat::Ident(p)
                            if p.attrs.is_empty() && p.subpat.is_none());
                        s.bind(&local.pat);
                    }
                    Stmt::Expr(..) => {}
                    _ => s.opaque = true,
                }
            }
        });
    }

    fn visit_item(&mut self, item: &'ast syn::Item) {
        self.uncertain_scope = true;
        if let syn::Item::Fn(f) = item {
            // Function items cannot capture the enclosing action's locals.
            // Keep the spans for editors without importing the function's reads.
            let mut inner = Scan::default();
            for input in &f.sig.inputs {
                if let syn::FnArg::Typed(arg) = input {
                    inner.bind(&arg.pat);
                }
            }
            inner.visit_item_fn(f);
            self.locals.extend(inner.locals);
        } else {
            visit::visit_item(self, item);
        }
    }

    fn visit_attribute(&mut self, attr: &'ast syn::Attribute) {
        self.uncertain_scope |= !lint_attribute(attr);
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
                        .entry(utils::ident_fragment(&ident.to_string()).to_owned())
                        .or_default();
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
    fn only_pattern_uses_in_their_own_scope_shadow_the_binding() {
        for expr in [
            quote! { (|r#x: String| x)(input) },
            quote! { match input { Some(x) if pred(x) => x, _ => other } },
            quote! { match input { Ok(x) | Err(r#x) => x } },
            quote! { match input { ref p if let Some(x) = p && pred(x) => x, _ => other } },
            quote! { for (x, _) in input { f(x) } },
            quote! { if let Some(x) = input && pred(x) { f(x) } },
            quote! { while let [x] = input && pred(x) { f(x) } },
            quote! { let Item { field: x } = input; x },
            quote! { let (x,): (String,) = input; x },
            quote! { let &(x, _) = input; x },
            quote! { let Some(x) = input else { return Err(()) }; x },
        ] {
            let a = CustomReduceAction::new(quote! {{ #expr }});
            assert!(a.contains_ident("input"), "{expr}");
            assert!(!a.contains_ident("x"), "{expr}");
            assert!(!a.can_skip_if_unused(), "{expr}");
        }
    }

    #[test]
    fn scopes_do_not_hide_earlier_later_or_opaque_reads() {
        for expr in [
            quote! { (|x| x)(x) },
            quote! { for x in x { f(x) } },
            quote! { if let Some(x) = y && pred(x) { x } else { x } },
            quote! { if pred(x) && let Some(x) = y { f(x) } },
            quote! { while let Some(x) = x.next() { f(x) } },
            quote! { match y { Some(x) => x, None => x } },
            quote! { match y { Some(y) if pred(x) => y, _ => other } },
            quote! { let Some(x) = y else { return Err(x) }; x },
            quote! { let (r#x,) = (x,); x },
            quote! { let _ = |x| x; x },
            quote! { let _ = |x| capture!(x); y },
            quote! { let _ = |x| format!("{x}"); y },
            quote! { #[cfg(any())] let (x,) = input; x },
            quote! { let (#[cfg(any())] x, _) = input; x },
        ] {
            let a = CustomReduceAction::new(quote! {{ #expr }});
            assert!(a.contains_ident("x"), "{expr}");
        }
    }

    #[test]
    fn conditional_patterns_retain_the_outer_value_without_diagnosing_it() {
        for expr in [
            quote! { let Item { #[cfg(any())] x, .. } = input; x },
            quote! { (|#[cfg(any())] x: char, y: char| x)(input) },
        ] {
            let a = CustomReduceAction::new(quote! {{ #expr }});
            assert!(a.expr().is_some(), "{expr}");
            assert!(a.contains_ident("x"), "{expr}");
            assert!(a.read_span("x").is_none());
        }
    }

    #[test]
    fn deep_chains_fall_back_to_all_possible_reads() {
        let chain = ".next()".repeat(512);
        for body in [
            format!("{{ left{chain} + right }}"),
            format!(
                "{{ if left {} && right {{ 1 }} else {{ 0 }} }}",
                "&& ok".repeat(512)
            ),
        ] {
            let a = CustomReduceAction::new(body.parse().unwrap());
            assert!(a.expr().is_none());
            for name in ["left", "right"] {
                assert!(a.contains_ident(name));
                assert!(a.read_span(name).is_none());
            }
            assert!(!a.can_skip_if_unused());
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
            quote!(data),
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
