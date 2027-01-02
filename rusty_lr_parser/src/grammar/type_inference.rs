mod diagnostics;
mod expression;

use proc_macro2::TokenStream;
use quote::quote;
use rusty_lr_core::Symbol;
use rusty_lr_core::hash::{HashMap, HashSet};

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
                    if let Some(ty) = &substituted
                        && Budget::new().types.charge(ty.clone(), 0).is_none()
                    {
                        continue;
                    }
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
        let mut evaluate = |rule: &Rule, assumed: Option<&TokenStream>| {
            let mut recursive = false;
            let result = production_type(self, rule, &mut Budget::new(), |i| {
                if rule.tokens.get(i)?.symbol == Symbol::NonTerminal(index) {
                    recursive = true;
                    return assumed.cloned();
                }
                let ty = self.value_type(rule, i, resolved)?;
                if let Some(name) = get_placeholder_name(&Some(ty.clone())) {
                    wait(name);
                    return None;
                }
                Some(ty)
            });
            (result, recursive)
        };
        // A direct recurrence may use its own result in a
        // type-preserving operation. Find independent evidence first,
        // then check every deferred production against that hypothesis.
        // Neither an untyped literal nor the recursive use is a seed.
        let mut deferred = Vec::new();
        let seed = ResultType::common(self.nonterminals[index].rules.iter().filter_map(|rule| {
            let (result, recursive) = evaluate(rule, None);
            // A bare S -> S cannot advance. Preserve the original cycle
            // diagnostic instead of using the hypothesis to justify itself.
            if recursive && rule.tokens.len() > 1 {
                deferred.push(rule);
                None
            } else {
                Some(result)
            }
        }))?;
        if deferred.is_empty() {
            return seed.known();
        }
        let ResultType::Value(ty, some) = seed else {
            return None;
        };
        // Type equality on the replayed result also works for tuples and
        // arrays. A step that grows the type fails on its first replay.
        let seed = Some(ResultType::Value(ty.clone(), some));
        ResultType::common(
            std::iter::once(seed)
                .chain(deferred.into_iter().map(|rule| evaluate(rule, Some(&ty)).0)),
        )?
        .known()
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
    // An unsuffixed literal constrains a result without choosing a
    // default type. A second operand, branch or production may supply it.
    Literal(expression::LiteralKind),
    // A return exits the action before this expression yields a value.
    // rustc still checks its explicit result against the chosen type.
    Never,
}

impl ResultType {
    fn known(self) -> Option<TokenStream> {
        match self {
            Self::Value(ty, _) => Some(ty),
            Self::None | Self::Never | Self::Literal(_) => None,
        }
    }

    // Use the same agreement rule for alternatives and Rust branches.
    // A block or local alias must preserve the evidence for qualified Some.
    fn common(types: impl Iterator<Item = Option<Self>>) -> Option<Self> {
        let mut ty: Option<TokenStream> = None;
        let mut has_none = false;
        let mut has_some = false;
        let mut diverges = false;
        let mut constraint: Option<expression::LiteralKind> = None;
        for result in types {
            match result? {
                Self::Never => diverges = true,
                Self::None => has_none = true,
                Self::Literal(kind) => {
                    constraint = Some(match constraint {
                        Some(prev) => prev.intersect(kind)?,
                        None => kind,
                    });
                }
                Self::Value(t, some) => {
                    has_some |= some;
                    ty = Some(if let Some(prev) = &ty {
                        expression::agree(prev, &t)?
                    } else {
                        t
                    });
                }
            }
        }
        if let Some(kind) = constraint {
            if has_none || ty.as_ref().is_some_and(|t| !kind.accepts(t)) {
                return None;
            }
            if ty.is_none() {
                return Some(Self::Literal(kind));
            }
        }
        match ty {
            Some(t) if !has_none || has_some => Some(Self::Value(t, has_some)),
            None if has_none => Some(Self::None),
            None if diverges => Some(Self::Never),
            _ => None,
        }
    }
}

// Each production is small in a chain S_i -> (S_{i-1}, S_{i-1}), but
// the result doubles at every step. Nested one-tuples also need a depth
// limit. Exceeding either budget asks for an explicit declaration.
struct Budget {
    types: Limit,
    expressions: Limit,
}

impl Budget {
    fn new() -> Self {
        Self {
            types: Limit(Some(16_384)),
            expressions: Limit(Some(4096)),
        }
    }

    fn exhausted(&self) -> bool {
        self.types.0.is_none() || self.expressions.0.is_none()
    }
}

// Preserve the reason for failure when replaying inference for diagnostics.
struct Limit(Option<usize>);

impl Limit {
    fn step(&mut self, depth: usize) -> Option<()> {
        self.0 = self.0?.checked_sub(1).filter(|_| depth < 96);
        self.0.map(|_| ())
    }

    fn charge(&mut self, ty: TokenStream, depth: usize) -> Option<()> {
        // Angle brackets are separate punctuation tokens, unlike tuple
        // and array delimiters. A function pointer's arrow closes nothing.
        let mut angles = 0usize;
        let mut arrow = false;
        for token in ty {
            self.step(depth + angles)?;
            match &token {
                proc_macro2::TokenTree::Group(g) => self.charge(g.stream(), depth + angles + 1)?,
                proc_macro2::TokenTree::Punct(p) if p.as_char() == '<' => angles += 1,
                proc_macro2::TokenTree::Punct(p) if p.as_char() == '>' && !arrow => {
                    angles = angles.saturating_sub(1);
                }
                _ => {}
            }
            arrow = matches!(token, proc_macro2::TokenTree::Punct(p)
                if p.as_char() == '-' && p.spacing() == proc_macro2::Spacing::Joint);
        }
        Some(())
    }
}

fn production_type(
    grammar: &Grammar,
    rule: &Rule,
    budget: &mut Budget,
    mut lookup: impl FnMut(usize) -> Option<TokenStream>,
) -> Option<ResultType> {
    let mut value = |i| {
        let ty = lookup(i)?;
        budget.types.charge(ty.clone(), 0)?;
        Some(ty)
    };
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
            return expression::infer(grammar, rule, action, &mut budget.expressions, value);
        }
        _ => return None,
    };
    Some(ResultType::Value(ty, false))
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
