mod diagnostics;

use proc_macro2::TokenStream;
use quote::quote;
use rusty_lr_core::Symbol;
use rusty_lr_core::hash::{HashMap, HashSet};
use syn::{Expr, Stmt};

use super::Grammar;
use crate::error::Warning;
use crate::nonterminal_info::{ReduceAction, Rule};
use crate::parser::location::Location;
use crate::pattern::{Pattern, PatternInternal, PatternToToken};

// A resolved type of None means the nonterminal carries no semantic value.
enum TypeInference {
    Pending,
    Resolved(Option<TokenStream>),
}

impl Grammar {
    pub(super) fn resolve_placeholder_types(
        &mut self,
    ) -> Result<(), Box<super::RenderedDiagnostic>> {
        // Helpers can mention a placeholder inside a larger type. Only the
        // first exact match supplies its rules, even for aliases such as $A.
        let mut owners = HashMap::default();
        for (index, nt) in self.nonterminals.iter().enumerate() {
            if let Some(name) = get_placeholder_name(&nt.ruletype) {
                let exact = nt
                    .ruletype
                    .as_ref()
                    .is_some_and(|ty| ty.to_string() == name);
                let owner = owners.entry(name).or_insert(None);
                if exact && owner.is_none() {
                    *owner = Some(index);
                }
            }
        }

        let mut resolved = HashMap::default();
        // Exhaust identity seeds before structural inference. A result from
        // the second phase must never enable another identity shortcut.
        for structural in [false, true] {
            if resolved.len() == owners.len() {
                break;
            }
            let mut waiting = HashMap::<String, HashSet<&String>>::default();
            let mut work: HashSet<_> = owners
                .keys()
                .filter(|name| !resolved.contains_key(*name))
                .collect();
            while !work.is_empty() {
                let mut updates = Vec::new();
                for name in std::mem::take(&mut work) {
                    let Some(index) = owners[name] else { continue };
                    // Watch the first missing placeholder in each value we
                    // actually read. Retrying can reveal another nested one.
                    let wait = |dependency| {
                        waiting.entry(dependency).or_default().insert(name);
                    };
                    if structural {
                        if let Some(ty) = self.infer_result_type(index, &resolved, wait) {
                            updates.push((name, Some(ty)));
                        }
                    } else if let TypeInference::Resolved(ty) =
                        self.infer_identity_type(index, &resolved, wait)
                    {
                        updates.push((name, ty));
                    }
                }
                // Commit the whole round before retrying dependents so the
                // first available identity in production order still wins.
                for (name, ty) in updates {
                    resolved.insert(name.clone(), ty);
                    if let Some(dependents) = waiting.remove(name) {
                        work.extend(dependents);
                    }
                }
                // An earlier, blocked alternative may have registered a
                // dependency even when a later alternative supplied a seed.
                work.retain(|name| !resolved.contains_key(*name));
            }
        }

        if resolved.len() != owners.len() {
            let unresolved = owners
                .into_keys()
                .filter(|name| !resolved.contains_key(name))
                .collect();
            return Err(Box::new(self.inference_failure(&unresolved, &resolved)));
        }

        // Generated helper nonterminals can contain placeholders inside compound types.
        for nonterminal in &mut self.nonterminals {
            nonterminal.ruletype = nonterminal
                .ruletype
                .as_ref()
                .and_then(|typename| substitute_placeholders(typename.clone(), &resolved));
        }
        Ok(())
    }

    fn infer_identity_type(
        &self,
        nonterminal_idx: usize,
        resolved: &HashMap<String, Option<TokenStream>>,
        mut wait: impl FnMut(String),
    ) -> TypeInference {
        // An implicit tuple requires checking every alternative, even if
        // another production forwards a single value.
        let rules = &self.nonterminals[nonterminal_idx].rules;
        if rules
            .iter()
            .any(|rule| matches!(rule.reduce_action, Some(ReduceAction::Tuple(_))))
        {
            return TypeInference::Pending;
        }
        for production in rules {
            let Some(ReduceAction::Identity(symbol_idx)) = &production.reduce_action else {
                continue;
            };
            let Some(symbol) = production.tokens.get(*symbol_idx) else {
                continue;
            };
            match symbol.symbol {
                Symbol::Terminal(_) => {
                    return TypeInference::Resolved(Some(self.token_typename.clone()));
                }
                Symbol::NonTerminal(target_idx) => {
                    let substituted = self.nonterminals[target_idx]
                        .ruletype
                        .as_ref()
                        .and_then(|typename| substitute_placeholders(typename.clone(), resolved));
                    if let Some(name) = get_placeholder_name(&substituted) {
                        wait(name);
                    } else {
                        return TypeInference::Resolved(substituted);
                    }
                }
            }
        }
        TypeInference::Pending
    }

    pub(super) fn warn_list_allocators(
        &mut self,
        declarations: Vec<(usize, VecDeclaration)>,
        pattern_map: &HashMap<Pattern, PatternToToken>,
    ) {
        if declarations.is_empty() {
            return;
        }
        // Only list patterns establish provenance. A user nonterminal can
        // spell the same type without producing a context-allocated list.
        let lists = pattern_map
            .iter()
            .filter_map(|(pattern, token)| {
                if matches!(
                    pattern.internal,
                    PatternInternal::Plus(..)
                        | PatternInternal::Star(..)
                        | PatternInternal::Counted(..)
                        | PatternInternal::Sep { .. }
                ) && let Symbol::NonTerminal(id) = token.symbol
                {
                    Some(id)
                } else {
                    None
                }
            })
            .collect::<HashSet<_>>();
        for (index, VecDeclaration { item, start, end }) in declarations {
            let nt = &self.nonterminals[index];
            let expected = quote!(Vec<#item, __RustyLRAllocator>).to_string();
            if !nt.rules.is_empty()
                && nt.rules.iter().all(|rule| {
                    if let Some(ReduceAction::Identity(i)) = rule.reduce_action
                        && let Symbol::NonTerminal(id) = rule.tokens[i].symbol
                        && lists.contains(&id)
                        && let Some(actual) = &self.nonterminals[id].ruletype
                    {
                        return actual.to_string() == expected;
                    }
                    false
                })
            {
                let start = self.span_manager.add_span(start);
                let end = self.span_manager.add_span(end);
                self.warnings.push(Warning::ListAllocator {
                    nonterm_name: nt.name.clone(),
                    item: item.to_string(),
                    location: Location::Range(start, end + 1),
                });
            }
        }
    }

    fn infer_result_type(
        &self,
        index: usize,
        resolved: &HashMap<String, Option<TokenStream>>,
        mut wait: impl FnMut(String),
    ) -> Option<TokenStream> {
        let mut result: Option<TokenStream> = None;
        let mut has_none = false;
        let mut has_some = false;
        for rule in &self.nonterminals[index].rules {
            let ty = match production_type(rule, |i| {
                let ty = self.value_type(rule, i, resolved)?;
                if let Some(name) = get_placeholder_name(&Some(ty.clone())) {
                    wait(name);
                    return None;
                }
                Some(ty)
            })? {
                ResultType::None => {
                    has_none = true;
                    continue;
                }
                ResultType::Value(ty, some) => {
                    has_some |= some;
                    ty
                }
            };
            if let Some(previous) = &result {
                if previous.to_string() != ty.to_string() {
                    return None;
                }
            } else {
                result = Some(ty);
            }
        }
        if has_none && !has_some {
            return None;
        }
        result
    }

    fn value_type(
        &self,
        rule: &Rule,
        i: usize,
        resolved: &HashMap<String, Option<TokenStream>>,
    ) -> Option<TokenStream> {
        let ty = match rule.tokens.get(i)?.symbol {
            Symbol::Terminal(_) => self.token_typename.clone(),
            Symbol::NonTerminal(target) => self.nonterminals[target].ruletype.clone()?,
        };
        substitute_placeholders(ty, resolved)
    }
}

// Only an explicit qualified Some can supply the element type for None.
enum ResultType {
    Value(TokenStream, bool),
    None,
}

fn production_type(
    rule: &Rule,
    mut value: impl FnMut(usize) -> Option<TokenStream>,
) -> Option<ResultType> {
    let ty = match rule.reduce_action.as_ref()? {
        ReduceAction::Identity(i) => value(*i)?,
        ReduceAction::Tuple(indices) => {
            let types = indices
                .iter()
                .copied()
                .map(value)
                .collect::<Option<Vec<_>>>()?;
            quote!((#(#types,)*))
        }
        ReduceAction::Custom(action) => {
            let expr = syn::parse2::<Expr>(action.body.clone()).ok()?;
            let expr = unwrapped(&expr);
            if option_variant(expr, "None") {
                return Some(ResultType::None);
            }
            let some = matches!(expr, Expr::Call(call) if option_variant(&call.func, "Some"));
            return Some(ResultType::Value(
                expression_type(expr, rule, &mut value)?,
                some,
            ));
        }
        _ => return None,
    };
    Some(ResultType::Value(ty, false))
}

// A single tail expression introduces no local bindings or control flow.
// Do not rewrite the action, even when the result is just a variable.
fn unwrapped(mut expr: &Expr) -> &Expr {
    loop {
        match expr {
            Expr::Paren(p) if p.attrs.is_empty() => expr = &p.expr,
            Expr::Block(b) if b.attrs.is_empty() && b.label.is_none() => {
                let [Stmt::Expr(tail, None)] = b.block.stmts.as_slice() else {
                    return expr;
                };
                expr = tail;
            }
            _ => return expr,
        }
    }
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

fn expression_type(
    expr: &Expr,
    rule: &Rule,
    value: &mut impl FnMut(usize) -> Option<TokenStream>,
) -> Option<TokenStream> {
    match unwrapped(expr) {
        Expr::Path(p) if p.attrs.is_empty() && p.qself.is_none() => {
            let name = p.path.get_ident()?.to_string();
            // Positional references have already been renamed. Named
            // bindings have already undergone the emitter's shadowing pass.
            let index = if let Some(n) = name.strip_prefix("__rustylr_data_") {
                n.parse().ok()?
            } else {
                rule.tokens
                    .iter()
                    .position(|t| t.mapto.as_ref().is_some_and(|m| m.value() == &name))?
            };
            value(index)
        }
        Expr::Tuple(t) if t.attrs.is_empty() => {
            let types = t
                .elems
                .iter()
                .map(|e| expression_type(e, rule, value))
                .collect::<Option<Vec<_>>>()?;
            Some(quote!((#(#types,)*)))
        }
        Expr::Call(c)
            if c.attrs.is_empty() && option_variant(&c.func, "Some") && c.args.len() == 1 =>
        {
            let inner = expression_type(&c.args[0], rule, value)?;
            Some(quote!(::core::option::Option<#inner>))
        }
        _ => None,
    }
}

pub(super) struct VecDeclaration {
    item: proc_macro2::Ident,
    start: proc_macro2::Span,
    end: proc_macro2::Span,
}

// Keep this diagnostic to the literal spelling Vec<T> with a simple
// element name. Do not guess at aliases, macros, paths or custom allocators.
pub(super) fn plain_vec(ty: &TokenStream) -> Option<VecDeclaration> {
    use proc_macro2::TokenTree::{Ident, Punct};
    let mut tokens = ty.clone().into_iter();
    if let Ident(name) = tokens.next()?
        && name == "Vec"
        && let Punct(open) = tokens.next()?
        && open.as_char() == '<'
        && let Ident(item) = tokens.next()?
        && item != "_"
        && let Punct(close) = tokens.next()?
        && close.as_char() == '>'
        && tokens.next().is_none()
    {
        return Some(VecDeclaration {
            item,
            start: name.span(),
            end: close.span(),
        });
    }
    None
}

fn get_placeholder_name(ruletype: &Option<TokenStream>) -> Option<String> {
    if let Some(ts) = ruletype {
        for token in ts.clone() {
            match token {
                proc_macro2::TokenTree::Ident(ident) => {
                    let s = ident.to_string();
                    if s.starts_with("__rustylr_placeholder_") {
                        return Some(s);
                    }
                }
                proc_macro2::TokenTree::Group(group) => {
                    if let Some(name) = get_placeholder_name(&Some(group.stream())) {
                        return Some(name);
                    }
                }
                _ => {}
            }
        }
    }
    None
}

fn substitute_placeholders(
    ts: TokenStream,
    resolved: &HashMap<String, Option<TokenStream>>,
) -> Option<TokenStream> {
    let mut new_ts = TokenStream::new();
    for token in ts {
        match token {
            proc_macro2::TokenTree::Ident(ident) => {
                let s = ident.to_string();
                if s.starts_with("__rustylr_placeholder_") {
                    if let Some(replacement_opt) = resolved.get(&s) {
                        if let Some(replacement) = replacement_opt {
                            new_ts.extend(replacement.clone());
                        }
                    } else {
                        new_ts.extend([proc_macro2::TokenTree::Ident(ident)]);
                    }
                } else {
                    new_ts.extend([proc_macro2::TokenTree::Ident(ident)]);
                }
            }
            proc_macro2::TokenTree::Group(group) => {
                if let Some(sub) = substitute_placeholders(group.stream(), resolved) {
                    let new_group = proc_macro2::Group::new(group.delimiter(), sub);
                    new_ts.extend([proc_macro2::TokenTree::Group(new_group)]);
                }
            }
            other => {
                new_ts.extend([other]);
            }
        }
    }
    if new_ts.is_empty() {
        None
    } else {
        Some(new_ts)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use quote::quote;

    #[test]
    fn substitution_preserves_unknown_types_and_resolves_nested_groups() {
        let resolved = HashMap::from_iter([
            ("__rustylr_placeholder_A".to_owned(), Some(quote! { i32 })),
            ("__rustylr_placeholder_B".to_owned(), None),
        ]);
        let substituted = substitute_placeholders(
            quote! {
                (__rustylr_placeholder_A, [__rustylr_placeholder_A; 2], __rustylr_placeholder_C)
            },
            &resolved,
        )
        .unwrap();
        assert_eq!(
            substituted.to_string(),
            quote! { (i32, [i32; 2], __rustylr_placeholder_C) }.to_string()
        );
        assert_eq!(
            get_placeholder_name(&Some(substituted)).as_deref(),
            Some("__rustylr_placeholder_C")
        );
        assert!(substitute_placeholders(quote! { (__rustylr_placeholder_B) }, &resolved).is_none());
    }

    #[test]
    fn identity_inference_distinguishes_pending_and_valueless_types() {
        let args = Grammar::parse_args(quote! {
            %tokentype char;
            %start Expr;
            Expr(_) : Atom;
            Atom(_) : 'a';
        })
        .unwrap();
        let mut grammar = Grammar::from_grammar_args(args).unwrap();
        let expr = grammar.nonterminals_index["Expr"];
        let atom = grammar.nonterminals_index["Atom"];
        grammar.nonterminals[atom].ruletype = Some(quote! { __rustylr_placeholder_Atom });
        assert!(matches!(
            grammar.infer_identity_type(expr, &HashMap::default(), |_| {}),
            TypeInference::Pending
        ));
        let resolved = HashMap::from_iter([("__rustylr_placeholder_Atom".to_owned(), None)]);
        assert!(matches!(
            grammar.infer_identity_type(expr, &resolved, |_| {}),
            TypeInference::Resolved(None)
        ));
    }
}
