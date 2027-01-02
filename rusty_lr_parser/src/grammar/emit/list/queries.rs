//! Keep the consuming Rust exactly where it was. A count has the same two
//! observations as a vector provided every receiver is borrowed by Rust.

use super::{CustomReduceAction, Grammar};
use crate::utils;
use proc_macro2::{Ident, TokenStream};
use quote::quote;
use syn::ext::IdentExt;
use syn::visit::{self, Visit};
use syn::{Block, Expr, ExprMethodCall, Type};

#[derive(Clone, Default)]
pub(super) struct Queries {
    len: Option<Query>,
    empty: Option<Query>,
}

#[derive(Clone)]
struct Query {
    method: Ident,
    result: Option<TokenStream>,
}

impl Queries {
    pub fn key(&self, item: &Type) -> (String, bool, bool) {
        (
            quote!(#item).to_string(),
            self.len.is_some(),
            self.empty.is_some(),
        )
    }

    pub fn in_block(block: &Block, id: &Ident) -> Option<Self> {
        Self::find(id, None, |uses| uses.visit_block(block))
    }

    pub fn in_map(expr: &Expr, arg: &Ident, outer: &Ident) -> Option<Self> {
        // Inspect both bindings in one pass. A second use of the Option
        // would expose its new payload type, unless the parameter hides it.
        let outer = (arg.unraw() != outer.unraw()).then_some(outer);
        Self::find(arg, outer, |uses| uses.visit_expr(expr))
    }

    fn find(id: &Ident, outer: Option<&Ident>, visit: impl FnOnce(&mut Uses<'_>)) -> Option<Self> {
        let mut uses = Uses {
            id,
            outer,
            queries: Self::default(),
            blocked: false,
            nested: false,
        };
        visit(&mut uses);
        let q = uses.queries;
        (!uses.blocked && (q.len.is_some() || q.empty.is_some())).then_some(q)
    }

    // Expected types on direct results also disambiguate generic trait
    // methods. Keep arbitrary user code out of the const expression. An
    // action can instantiate this same parser, whose layout needs the guard.
    pub fn context(
        &mut self,
        g: &Grammar,
        action: &CustomReduceAction,
        id: &Ident,
        optional: bool,
    ) {
        if self.len.is_none() && self.empty.is_none() {
            return;
        }
        let Some(result) = action
            .check_id
            .and_then(|i| g.action_checks[i].result.as_ref())
        else {
            return;
        };
        let Some(syn::Stmt::Expr(tail, None)) = action.block().and_then(|b| b.stmts.last()) else {
            return;
        };
        if let Ok(ty) = syn::parse2(result.clone()) {
            self.expected(tail, &ty, id, optional);
        }
    }

    fn expected(&mut self, expr: &Expr, ty: &Type, id: &Ident, optional: bool) {
        match (utils::ungroup(expr), ty) {
            (_, Type::Paren(p)) => self.expected(expr, &p.elem, id, optional),
            (_, Type::Group(t)) => self.expected(expr, &t.elem, id, optional),
            (Expr::Block(b), _) => {
                if let Some(syn::Stmt::Expr(tail, None)) = b.block.stmts.last() {
                    self.expected(tail, ty, id, optional);
                }
            }
            (Expr::Tuple(t), Type::Tuple(fields)) if t.elems.len() == fields.elems.len() => {
                for (e, field) in t.elems.iter().zip(&fields.elems) {
                    self.expected(e, field, id, optional);
                }
            }
            (Expr::MethodCall(m), _)
                if utils::value_ident(&m.receiver).is_some_and(|i| i.unraw() == id.unraw()) =>
            {
                if optional
                    && m.method == "map_or"
                    && let Some(Expr::Closure(map)) = m.args.last()
                    && let Some(syn::Pat::Ident(arg)) = map.inputs.first()
                {
                    self.expected(&map.body, ty, &arg.ident, false);
                } else if !optional {
                    for q in self.len.iter_mut().chain(&mut self.empty) {
                        if q.method == m.method {
                            q.result = Some(quote!(#ty));
                        }
                    }
                }
            }
            _ => {}
        }
    }

    pub fn merge(&mut self, other: &Self) {
        for (old, new) in [(&mut self.len, &other.len), (&mut self.empty, &other.empty)] {
            if new.is_some() && old.as_ref().is_none_or(|q| q.result.is_none()) {
                *old = new.clone();
            }
        }
    }

    // Resolve methods for a generic allocator with exactly the bounds of
    // the action. Looking up a method on Vec<T, Global> directly would also
    // select trait implementations specific to the global allocator.
    pub fn guard(&self, prefix: &TokenStream, item: &Type, name: &Ident) -> TokenStream {
        let count = quote!(#prefix::parser::semantic_value::count);
        let methods = self.len.iter().chain(&self.empty).map(|q| {
            let method = &q.method;
            if let Some(ty) = &q.result {
                return quote!(|| -> #ty { __xs.#method() });
            }
            let hint = if method == "len" {
                quote!(0usize)
            } else {
                quote!(false)
            };
            quote!(|| #count::QueryResult(__xs.#method(), #hint).__rustylr_hint())
        });
        // Infer the capture type of each closure separately. The impossible
        // branch keeps the borrow from escaping. No action is evaluated.
        quote! {
            const #name: ::core::primitive::bool = {
                #[allow(unused_imports)]
                use #count::{Fallback as _, InferOutput as _};
                const fn __rustylr_borrows<__RustyLRAllocator: #prefix::__prelude::Allocator + Copy>() -> ::core::primitive::bool {
                    true #(&& #count::borrows::<#prefix::__prelude::Vec<#item,__RustyLRAllocator>,_>(
                        |__xs, __go, __never| {
                            let mut __out = ::core::option::Option::None;
                            if __go {
                                __out = ::core::option::Option::Some(#methods);
                                let _ = &__out;
                                match __never {}
                            }
                            __out
                        }
                    ))*
                }
                #count::Probe::<#item>::IS_COPY && __rustylr_borrows::<#prefix::__prelude::Global>()
            };
        }
    }
}

struct Uses<'a> {
    id: &'a Ident,
    outer: Option<&'a Ident>,
    queries: Queries,
    blocked: bool,
    nested: bool,
}

impl<'ast> Visit<'ast> for Uses<'_> {
    fn visit_local_init(&mut self, init: &'ast syn::LocalInit) {
        // A let-else failure block has its own scope. Its imports cannot
        // change lookup in the successful continuation. A common example
        // is destructuring a token with `else { unreachable!() }`. Keep
        // that block in place, including its independent empty macro call.
        if let Some((_, other)) = &init.diverge
            && super::independent(quote!(#other), self.id)
            && self
                .outer
                .is_none_or(|id| super::independent(quote!(#other), id))
        {
            self.visit_expr(&init.expr);
            return;
        }
        visit::visit_local_init(self, init);
    }

    fn visit_expr_method_call(&mut self, call: &'ast ExprMethodCall) {
        if !self.nested
            && call.attrs.is_empty()
            && call.args.is_empty()
            && call.turbofish.is_none()
            && utils::value_ident(&call.receiver).is_some_and(|i| i.unraw() == self.id.unraw())
        {
            if call.method == "len" {
                self.queries.len = Some(Query {
                    method: call.method.clone(),
                    result: None,
                });
                return;
            }
            if call.method == "is_empty" {
                self.queries.empty = Some(Query {
                    method: call.method.clone(),
                    result: None,
                });
                return;
            }
        }
        visit::visit_expr_method_call(self, call);
    }

    // A second use can observe capacity, borrow the list, mutate it, or
    // introduce a new binding with the same spelling. Reject all of them.
    fn visit_ident(&mut self, id: &'ast Ident) {
        self.blocked |= id.unraw() == self.id.unraw()
            || self.outer.is_some_and(|outer| id.unraw() == outer.unraw());
    }

    // Opaque tokens may capture a name implicitly. Local imports can
    // change method resolution, and captures can move the entire list.
    fn visit_token_stream(&mut self, _: &'ast TokenStream) {
        self.blocked = true;
    }
    fn visit_macro(&mut self, _: &'ast syn::Macro) {
        self.blocked = true;
    }
    fn visit_attribute(&mut self, _: &'ast syn::Attribute) {
        self.blocked = true;
    }
    fn visit_item(&mut self, _: &'ast syn::Item) {
        self.blocked = true;
    }
    fn visit_expr(&mut self, expr: &'ast Expr) {
        if self.blocked {
            return;
        }
        // A closure (for example an independent integer fold) is fine
        // only if it never mentions this list, even through a query.
        let nested = self.nested;
        self.nested |= matches!(
            expr,
            Expr::Closure(_) | Expr::Async(_) | Expr::Const(_) | Expr::Unsafe(_)
        );
        visit::visit_expr(self, expr);
        self.nested = nested;
    }
}
