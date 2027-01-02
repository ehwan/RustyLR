//! Structural results of Rust expressions. This is independent of whether
//! evaluating the expression is optional. Even a cast can reject via its operand.

use super::{Grammar, Limit, ResultType, Rule};
use crate::nonterminal_info::CustomReduceAction;
use crate::utils;
use proc_macro2::{Ident, Literal, TokenStream};
use quote::{format_ident, quote};
use rusty_lr_core::Symbol;
use rusty_lr_core::parser::nonterminal::NonTerminalType;
use syn::visit::{self, Visit};
use syn::{BinOp, Expr, Lit, Pat, Stmt, Type};

pub(super) fn infer(
    grammar: &Grammar,
    rule: &Rule,
    action: &CustomReduceAction,
    remaining: &mut Limit,
    value: impl FnMut(usize) -> Option<TokenStream>,
) -> Option<ResultType> {
    Inference {
        grammar,
        rule,
        action,
        value,
        remaining,
    }
    .expr(action.expr()?, &[], 0)
}

struct Inference<'a, F> {
    grammar: &'a Grammar,
    rule: &'a Rule,
    action: &'a CustomReduceAction,
    value: F,
    remaining: &'a mut Limit,
}

#[derive(Clone, Copy)]
struct Binding<'a> {
    id: &'a Ident,
    init: Option<&'a Expr>,
    annotation: Option<&'a Type>,
    // All names in one tuple pattern see the same pre-let scope.
    before: usize,
    field: Option<usize>,
}

// A constructor pattern tells us which locals it may shadow, even if we
// know nothing about the fields of the user's enum. A macro pattern can
// introduce arbitrary bindings, so it cannot supply even this information.
#[derive(Default)]
struct PatternNames<'a> {
    ids: Vec<&'a Ident>,
    opaque: bool,
}

impl<'a> Visit<'a> for PatternNames<'a> {
    fn visit_pat_ident(&mut self, pat: &'a syn::PatIdent) {
        self.ids.push(&pat.ident);
        visit::visit_pat_ident(self, pat);
    }

    fn visit_attribute(&mut self, _: &'a syn::Attribute) {
        self.opaque = true;
    }

    fn visit_token_stream(&mut self, _: &'a TokenStream) {
        self.opaque = true;
    }
}

fn shadow<'a>(pat: &'a Pat, scope: &mut Vec<Binding<'a>>) -> Option<()> {
    let mut names = PatternNames::default();
    names.visit_pat(pat);
    if names.opaque {
        return None;
    }
    let before = scope.len();
    scope.extend(names.ids.into_iter().map(|id| Binding {
        id,
        init: None,
        annotation: None,
        before,
        field: None,
    }));
    Some(())
}

fn same_name(a: &Ident, name: &str) -> bool {
    utils::ident_fragment(&a.to_string()) == utils::ident_fragment(name)
}

// Imports, local functions and bindings can all shadow the prelude.
fn option_variant(expr: &Expr, variant: &str) -> bool {
    let Expr::Path(p) = expr else { return false };
    p.attrs.is_empty()
        && p.qself.is_none()
        && p.path.leading_colon.is_some()
        && p.path.segments.len() == 4
        && p.path
            .segments
            .iter()
            .zip(["core", "option", "Option", variant])
            .all(|(s, name)| s.ident == name && s.arguments.is_none())
}

fn number(name: &str) -> bool {
    matches!(
        name,
        "u8" | "u16"
            | "u32"
            | "u64"
            | "u128"
            | "usize"
            | "i8"
            | "i16"
            | "i32"
            | "i64"
            | "i128"
            | "isize"
            | "f32"
            | "f64"
    )
}

// The spelling in a cast or annotation is resolved in the user's module.
// Recognize only bare names and the absolute paths emitted for literals.
// Printed token spacing differs between procedural macros and build scripts.
fn primitive_name(path: &syn::Path) -> Option<(&Ident, bool)> {
    let (id, absolute) = if let Some(id) = path.get_ident() {
        (id, false)
    } else if path.leading_colon.is_some()
        && path.segments.len() == 3
        && path.segments[0].ident == "core"
        && path.segments[1].ident == "primitive"
        && path.segments.iter().all(|s| s.arguments.is_none())
    {
        (&path.segments[2].ident, true)
    } else {
        return None;
    };
    (number(&id.to_string()) || id == "bool" || id == "char").then_some((id, absolute))
}

fn primitive(mut ty: &Type) -> Option<TokenStream> {
    loop {
        ty = match ty {
            Type::Paren(p) => &p.elem,
            Type::Group(g) => &g.elem,
            _ => break,
        };
    }
    let Type::Path(p) = ty else { return None };
    if p.qself.is_some() {
        return None;
    }
    primitive_name(&p.path)?;
    Some(quote!(#ty))
}

fn simple_path(ty: &TokenStream) -> Option<syn::Path> {
    // Even ::core::primitive::usize has only nine tokens. Do not ask the
    // recursive Rust type parser to inspect arbitrary nested generics.
    if ty.clone().into_iter().nth(9).is_some() {
        return None;
    }
    syn::parse2(ty.clone()).ok()
}

pub(super) fn agree(a: &TokenStream, b: &TokenStream) -> Option<TokenStream> {
    if Grammar::ruletype_key(a, false) == Grammar::ruletype_key(b, false) {
        return Some(a.clone());
    }
    // Use the absolute name for a mixed primitive result. Rust checks the
    // bare uses against it. Keep other path and tuple differences visible.
    let left = simple_path(a)?;
    let right = simple_path(b)?;
    let (l, absolute) = primitive_name(&left)?;
    let (r, _) = primitive_name(&right)?;
    (l == r).then(|| if absolute { a.clone() } else { b.clone() })
}

fn literal(lit: &Lit) -> Option<ResultType> {
    let value = |ty| Some(ResultType::Value(ty, false));
    let suffix = match lit {
        Lit::Byte(_) => return value(quote!(::core::primitive::u8)),
        Lit::Char(_) => return value(quote!(::core::primitive::char)),
        Lit::Bool(_) => return value(quote!(::core::primitive::bool)),
        Lit::Str(_) => return value(quote!(&'static ::core::primitive::str)),
        Lit::ByteStr(s) => {
            let n = Literal::usize_unsuffixed(s.value().len());
            return value(quote!(&'static [::core::primitive::u8; #n]));
        }
        Lit::CStr(_) => return value(quote!(&'static ::core::ffi::CStr)),
        Lit::Int(n) if n.suffix().is_empty() => {
            return Some(ResultType::Literal(LiteralKind::Integer));
        }
        Lit::Float(n) if n.suffix().is_empty() => {
            return Some(ResultType::Literal(LiteralKind::Float));
        }
        Lit::Int(n) => n.suffix(),
        Lit::Float(n) => n.suffix(),
        _ => return None,
    };
    if !number(suffix) {
        return None;
    }
    let id = format_ident!("{}", suffix);
    value(quote!(::core::primitive::#id))
}

fn tuple_field(ty: TokenStream, i: usize) -> Option<TokenStream> {
    let Type::Tuple(tuple) = syn::parse2(ty).ok()? else {
        return None;
    };
    let field = tuple.elems.iter().nth(i)?;
    Some(quote!(#field))
}

#[derive(PartialEq, Eq)]
enum Number {
    Signed,
    Unsigned,
    Float,
}

fn kind(ty: &TokenStream) -> Option<Number> {
    let path = simple_path(ty)?;
    let name = primitive_name(&path)?.0.to_string();
    match name.as_bytes()[0] {
        b'i' => Some(Number::Signed),
        b'u' => Some(Number::Unsigned),
        b'f' => Some(Number::Float),
        _ => None,
    }
}

fn is_primitive(ty: &TokenStream, wanted: &str) -> bool {
    simple_path(ty)
        .is_some_and(|path| primitive_name(&path).is_some_and(|(name, _)| name == wanted))
}

fn usize_literal(expr: &Expr) -> Option<&syn::LitInt> {
    let Expr::Lit(l) = utils::ungroup(expr) else {
        return None;
    };
    let Lit::Int(n) = &l.lit else { return None };
    (l.attrs.is_empty() && matches!(n.suffix(), "" | "usize")).then_some(n)
}

fn array_element(ty: TokenStream) -> Option<TokenStream> {
    let ty = syn::parse2::<Type>(ty).ok()?;
    let base = if let Type::Reference(r) = &ty {
        &*r.elem
    } else {
        &ty
    };
    let elem = match base {
        Type::Array(a) => &a.elem,
        Type::Slice(s) => &s.elem,
        _ => return None,
    };
    Some(quote!(#elem))
}

fn optional_element(ty: TokenStream) -> Option<TokenStream> {
    let Type::Path(p) = syn::parse2::<Type>(ty).ok()? else {
        return None;
    };
    let seg = p.path.segments.last()?;
    if p.qself.is_some() || seg.ident != "Option" {
        return None;
    }
    let syn::PathArguments::AngleBracketed(args) = &seg.arguments else {
        return None;
    };
    let syn::GenericArgument::Type(item) = args.args.first()? else {
        return None;
    };
    Some(quote!(#item))
}

fn integer(ty: &TokenStream) -> bool {
    matches!(kind(ty), Some(Number::Signed | Number::Unsigned))
}

#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum LiteralKind {
    Integer,
    SignedInteger,
    Float,
}

impl LiteralKind {
    pub(super) fn intersect(self, other: Self) -> Option<Self> {
        match (self, other) {
            (Self::Integer, Self::SignedInteger) | (Self::SignedInteger, Self::Integer) => {
                Some(Self::SignedInteger)
            }
            _ if self == other => Some(self),
            _ => None,
        }
    }

    pub(super) fn accepts(self, ty: &TokenStream) -> bool {
        match self {
            Self::Integer => integer(ty),
            Self::SignedInteger => kind(ty) == Some(Number::Signed),
            Self::Float => kind(ty) == Some(Number::Float),
        }
    }
}

fn may_bind(expr: &Expr) -> bool {
    match expr {
        Expr::Let(_) | Expr::Macro(_) | Expr::Verbatim(_) => true,
        Expr::Binary(b) if matches!(b.op, BinOp::And(_)) => may_bind(&b.left) || may_bind(&b.right),
        Expr::Group(g) => may_bind(&g.expr),
        Expr::Paren(p) => may_bind(&p.expr),
        _ => false,
    }
}

impl<F: FnMut(usize) -> Option<TokenStream>> Inference<'_, F> {
    fn slot(&self, name: &str) -> Option<usize> {
        if let Some(pos) = name.strip_prefix("__rustylr_data_") {
            return pos
                .parse()
                .ok()
                .filter(|i: &usize| *i < self.rule.tokens.len());
        }
        self.rule.tokens.iter().position(|t| {
            t.mapto
                .as_ref()
                .is_some_and(|m| utils::ident_fragment(m.value()) == name)
        })
    }

    fn path<'a>(&mut self, id: &Ident, locals: &[Binding<'a>], depth: usize) -> Option<ResultType> {
        let spelling = id.to_string();
        let name = utils::ident_fragment(&spelling);
        if let Some(i) = locals.iter().rposition(|l| same_name(l.id, name)) {
            // Only a local used by the result introduces a dependency.
            // Its initializer sees exactly the bindings preceding that let.
            if !self.action.in_source(id) {
                return None;
            }
            let binding = locals[i];
            if let Some(ty) = binding.annotation {
                return Some(ResultType::Value(primitive(ty)?, false));
            }
            let init = self.expr(binding.init?, &locals[..binding.before], depth)?;
            return if let Some(index) = binding.field {
                Some(ResultType::Value(tuple_field(init.known()?, index)?, false))
            } else {
                Some(init)
            };
        }
        let ty = if let Some(suffix) = name.strip_prefix("__rustylr_location_") {
            // All child locations are owned, even when the child has no
            // semantic value. The borrowed parent location uses a different name.
            if !suffix
                .parse::<usize>()
                .is_ok_and(|i| i < self.rule.tokens.len())
                && !self.rule.tokens.iter().any(|t| {
                    t.mapto
                        .as_ref()
                        .is_some_and(|m| utils::ident_fragment(m.value()) == suffix)
                })
            {
                return None;
            }
            self.grammar.location_typename.clone()
        } else {
            let i = self.slot(name)?;
            (self.value)(i)?
        };
        Some(ResultType::Value(ty, false))
    }

    fn local<'a>(&self, local: &'a syn::Local, scope: &mut Vec<Binding<'a>>) -> Option<()> {
        let before = scope.len();
        let mut bind = |pat: &'a Pat, init, annotation, field| {
            if matches!(pat, Pat::Wild(_)) {
                return Some(());
            }
            let Pat::Ident(p) = pat else { return None };
            if !p.attrs.is_empty()
                || p.by_ref.is_some()
                || p.subpat.is_some()
                || !self.action.in_source(&p.ident)
            {
                return None;
            }
            scope.push(Binding {
                id: &p.ident,
                init,
                annotation,
                before,
                field,
            });
            Some(())
        };
        let init = local.init.as_ref().map(|i| &*i.expr);
        match &local.pat {
            Pat::Type(t) if t.attrs.is_empty() => bind(&t.pat, init, Some(&*t.ty), None),
            Pat::Tuple(p) if p.attrs.is_empty() => {
                // Tuple syntax lets us follow just the selected component,
                // even if evaluating a sibling needs arbitrary Rust.
                if let Some(Expr::Tuple(t)) = init
                    && t.attrs.is_empty()
                    && p.elems.len() == t.elems.len()
                {
                    for (pat, element) in p.elems.iter().zip(&t.elems) {
                        bind(pat, Some(element), None, None)?;
                    }
                } else {
                    for (index, pat) in p.elems.iter().enumerate() {
                        bind(pat, init, None, Some(index))?;
                    }
                }
                Some(())
            }
            pat => bind(pat, init, None, None),
        }
    }

    fn block<'a>(
        &mut self,
        block: &'a syn::Block,
        locals: &[Binding<'a>],
        depth: usize,
    ) -> Option<ResultType> {
        let (Stmt::Expr(tail, semi), before) = block.stmts.split_last()? else {
            return None;
        };
        if semi.is_some() && !matches!(tail, Expr::Return(_)) {
            return None;
        }
        if before.is_empty() {
            return self.expr(tail, locals, depth);
        }
        let mut scope = locals.to_vec();
        for stmt in before {
            match stmt {
                Stmt::Local(l) if l.attrs.is_empty() => {
                    let start = scope.len();
                    if self.local(l, &mut scope).is_none() {
                        scope.truncate(start);
                        shadow(&l.pat, &mut scope)?;
                    }
                }
                // Items and statement macros can introduce names throughout
                // this block. An opaque initializer only hides its own name.
                Stmt::Expr(Expr::Macro(_) | Expr::Verbatim(_), _) => return None,
                Stmt::Expr(..) => {}
                _ => return None,
            }
        }
        self.expr(tail, &scope, depth)
    }

    fn generated(&self, receiver: &Expr, locals: &[Binding<'_>]) -> Option<NonTerminalType> {
        let name = utils::value_ident(receiver)?.to_string();
        if locals.iter().any(|l| same_name(l.id, &name)) {
            return None;
        }
        let i = self.slot(utils::ident_fragment(&name))?;
        let Symbol::NonTerminal(n) = self.rule.tokens[i].symbol else {
            return None;
        };
        let nt = &self.grammar.nonterminals[n];
        if !nt.is_auto_generated() || nt.ruletype.is_none() {
            return None;
        }
        nt.nonterm_type
    }

    fn method<'a>(
        &mut self,
        call: &'a syn::ExprMethodCall,
        locals: &[Binding<'a>],
        depth: usize,
    ) -> Option<ResultType> {
        use NonTerminalType::{Optional, Plus, PlusLeft, PlusRight, Star};
        if !call.attrs.is_empty() || call.turbofish.is_some() {
            return None;
        }
        let name = call.method.to_string();
        let args = &call.args;
        let receiver = &*call.receiver;
        match (name.as_str(), args.len()) {
            ("len" | "is_empty", 0)
                if matches!(
                    self.generated(receiver, locals),
                    Some(Plus | PlusLeft | PlusRight | Star)
                ) =>
            {
                let ty = if name == "len" {
                    quote!(::core::primitive::usize)
                } else {
                    quote!(::core::primitive::bool)
                };
                Some(ResultType::Value(ty, false))
            }
            ("is_some" | "is_none", 0) if self.generated(receiver, locals) == Some(Optional) => {
                Some(ResultType::Value(quote!(::core::primitive::bool), false))
            }
            ("map_or", 2) if self.generated(receiver, locals) == Some(Optional) => {
                self.expr(&args[0], locals, depth)
            }
            ("unwrap" | "unwrap_or_default", 0)
            | ("expect" | "unwrap_or" | "unwrap_or_else", 1)
                if self.generated(receiver, locals) == Some(Optional) =>
            {
                let ty = self.expr(receiver, locals, depth)?.known()?;
                Some(ResultType::Value(optional_element(ty)?, false))
            }
            ("fold", 2) => {
                // Iterator::fold returns its seed type even when the closure
                // has effects and therefore cannot move into the repetition.
                let Expr::MethodCall(iter) = receiver else {
                    return None;
                };
                if iter.method != "into_iter"
                    || !iter.attrs.is_empty()
                    || iter.turbofish.is_some()
                    || !iter.args.is_empty()
                    || !matches!(
                        self.generated(&iter.receiver, locals),
                        Some(Plus | PlusLeft | PlusRight | Star)
                    )
                {
                    return None;
                }
                self.expr(&args[0], locals, depth)
            }
            (
                "wrapping_add" | "wrapping_sub" | "wrapping_mul" | "saturating_add"
                | "saturating_sub" | "saturating_mul",
                1,
            ) => {
                let ty = self.expr(receiver, locals, depth)?.known()?;
                integer(&ty).then_some(ResultType::Value(ty, false))
            }
            _ => None,
        }
    }

    // Two unsuffixed literals can constrain a later branch but cannot
    // choose a width. This says nothing about overflow or rejection.
    fn arithmetic<'a>(
        &mut self,
        b: &'a syn::ExprBinary,
        locals: &[Binding<'a>],
        depth: usize,
    ) -> Option<ResultType> {
        if !matches!(
            b.op,
            BinOp::Add(_)
                | BinOp::Sub(_)
                | BinOp::Mul(_)
                | BinOp::Div(_)
                | BinOp::Rem(_)
                | BinOp::BitAnd(_)
                | BinOp::BitOr(_)
                | BinOp::BitXor(_)
                | BinOp::Shl(_)
                | BinOp::Shr(_)
        ) {
            return None;
        }
        let bitwise = matches!(b.op, BinOp::BitAnd(_) | BinOp::BitOr(_) | BinOp::BitXor(_));
        let left = self.expr(&b.left, locals, depth)?;
        let right = self.expr(&b.right, locals, depth)?;
        // Shifts take their result from the left operand. The right
        // operand may use a different integer type.
        if matches!(b.op, BinOp::Shl(_) | BinOp::Shr(_)) {
            let integral = |v: &ResultType| match v {
                ResultType::Value(t, _) => integer(t),
                ResultType::Literal(k) => *k != LiteralKind::Float,
                _ => false,
            };
            return (integral(&left) && integral(&right)).then_some(left);
        }
        let result = ResultType::common([Some(left), Some(right)].into_iter())?;
        let compatible = match &result {
            ResultType::Literal(k) => !bitwise || *k != LiteralKind::Float,
            ResultType::Value(ty, _) if bitwise => integer(ty) || is_primitive(ty, "bool"),
            ResultType::Value(ty, _) => kind(ty).is_some(),
            _ => false,
        };
        compatible.then_some(result)
    }

    fn expr<'a>(
        &mut self,
        expr: &'a Expr,
        locals: &[Binding<'a>],
        depth: usize,
    ) -> Option<ResultType> {
        // An alias can duplicate a whole expression at every use. Long
        // chains of operators can also exhaust the stack without aliases.
        self.remaining.step(depth)?;
        let depth = depth + 1;
        let expr = utils::ungroup(expr);
        let ty = match expr {
            Expr::Block(b) if b.attrs.is_empty() && b.label.is_none() => {
                return self.block(&b.block, locals, depth);
            }
            Expr::Path(_) if option_variant(expr, "None") => return Some(ResultType::None),
            Expr::Path(p) if p.attrs.is_empty() && p.qself.is_none() => {
                return self.path(p.path.get_ident()?, locals, depth);
            }
            Expr::Lit(l) if l.attrs.is_empty() => return literal(&l.lit),
            Expr::Return(r) if r.attrs.is_empty() => return Some(ResultType::Never),
            Expr::Unary(u) if u.attrs.is_empty() && matches!(u.op, syn::UnOp::Neg(_)) => {
                let inner = self.expr(&u.expr, locals, depth)?;
                if let ResultType::Literal(k) = inner {
                    return Some(ResultType::Literal(if k == LiteralKind::Float {
                        k
                    } else {
                        LiteralKind::SignedInteger
                    }));
                }
                let ty = inner.known()?;
                if !matches!(kind(&ty), Some(Number::Signed | Number::Float)) {
                    return None;
                }
                ty
            }
            Expr::Unary(u) if u.attrs.is_empty() && matches!(u.op, syn::UnOp::Not(_)) => {
                let ty = self.expr(&u.expr, locals, depth)?.known()?;
                if !integer(&ty) && !is_primitive(&ty, "bool") {
                    return None;
                }
                ty
            }
            Expr::Cast(c) if c.attrs.is_empty() => primitive(&c.ty)?,
            Expr::Binary(b)
                if b.attrs.is_empty()
                    && matches!(
                        b.op,
                        BinOp::Eq(_)
                            | BinOp::Ne(_)
                            | BinOp::Gt(_)
                            | BinOp::Ge(_)
                            | BinOp::Lt(_)
                            | BinOp::Le(_)
                            | BinOp::And(_)
                            | BinOp::Or(_)
                    ) =>
            {
                quote!(::core::primitive::bool)
            }
            Expr::Binary(b) if b.attrs.is_empty() => return self.arithmetic(b, locals, depth),
            Expr::Tuple(t) if t.attrs.is_empty() => {
                let types = t
                    .elems
                    .iter()
                    .map(|e| self.expr(e, locals, depth)?.known())
                    .collect::<Option<Vec<_>>>()?;
                quote!((#(#types,)*))
            }
            Expr::Field(f) if f.attrs.is_empty() => {
                let syn::Member::Unnamed(i) = &f.member else {
                    return None;
                };
                tuple_field(
                    self.expr(&f.base, locals, depth)?.known()?,
                    i.index as usize,
                )?
            }
            Expr::Array(a) if a.attrs.is_empty() => {
                let item = ResultType::common(a.elems.iter().map(|e| self.expr(e, locals, depth)))?
                    .known()?;
                let n = Literal::usize_unsuffixed(a.elems.len());
                quote!([#item; #n])
            }
            Expr::Repeat(r) if r.attrs.is_empty() => {
                let n = usize_literal(&r.len)?;
                let item = self.expr(&r.expr, locals, depth)?.known()?;
                quote!([#item; #n])
            }
            Expr::Index(i) if i.attrs.is_empty() => {
                // A range produces a slice. A user-defined index can
                // even choose an unrelated associated output type.
                if usize_literal(&i.index).is_none() {
                    let index = self.expr(&i.index, locals, depth)?.known()?;
                    if !is_primitive(&index, "usize") {
                        return None;
                    }
                }
                array_element(self.expr(&i.expr, locals, depth)?.known()?)?
            }
            Expr::Call(c)
                if c.attrs.is_empty() && option_variant(&c.func, "Some") && c.args.len() == 1 =>
            {
                let inner = self.expr(&c.args[0], locals, depth)?.known()?;
                return Some(ResultType::Value(
                    quote!(::core::option::Option<#inner>),
                    true,
                ));
            }
            Expr::If(i) if i.attrs.is_empty() && !may_bind(&i.cond) => {
                let (_, other) = i.else_branch.as_ref()?;
                let first = self.block(&i.then_branch, locals, depth)?;
                return ResultType::common(
                    [Some(first), self.expr(other, locals, depth)].into_iter(),
                );
            }
            Expr::Match(m) if m.attrs.is_empty() => {
                return ResultType::common(m.arms.iter().map(|a| {
                    if !a.attrs.is_empty() || matches!(a.pat, Pat::Guard(_)) {
                        return None;
                    }
                    let mut arm = locals.to_vec();
                    shadow(&a.pat, &mut arm)?;
                    self.expr(&a.body, &arm, depth)
                }));
            }
            Expr::MethodCall(c) => return self.method(c, locals, depth),
            _ => return None,
        };
        Some(ResultType::Value(ty, false))
    }
}
