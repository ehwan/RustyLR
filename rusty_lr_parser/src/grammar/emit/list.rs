//! Replace a private repetition with a scalar only when every use agrees.
//! The LR productions, item actions, locations and fold schedule stay intact.

mod queries;

use super::Grammar;
use crate::nonterminal_info::{CustomReduceAction, ReduceAction, Rule};
use proc_macro2::{Ident, TokenStream};
use queries::Queries;
use quote::{format_ident, quote};
use rusty_lr_core::Symbol;
use rusty_lr_core::parser::nonterminal::NonTerminalType::{Group, Optional, Plus, PlusLeft, Star};
use std::collections::BTreeMap;
use syn::{Expr, Stmt, Type};

#[derive(Clone)]
pub(super) struct Accumulator {
    pub ty: TokenStream,
    pub seed: TokenStream,
    // A zero-based modular sum needs no computation for its first item.
    pub forwards_first: bool,
    step: Option<syn::ExprClosure>,
    item: Type,
    token_count: bool,
    queries: Queries,
}

impl Accumulator {
    fn count(item: Type, queries: Queries) -> Self {
        Self {
            token_count: !primitive_item(&item),
            item,
            queries,
            // The whole group selects one representation after all uses agree.
            ty: TokenStream::new(),
            seed: TokenStream::new(),
            forwards_first: false,
            step: None,
        }
    }

    pub(super) fn copy_count(&self, prefix: &TokenStream, optional: bool) -> Option<TokenStream> {
        if self.step.is_some() {
            return None;
        }
        let item = &self.item;
        let copy = quote!(
            #prefix::parser::semantic_value::count::Repetition::<#item>::copy(__value, |__item| {
                (&#prefix::parser::allocation::Leaf(__item)).copy_value()
            })?
        );
        Some(if optional {
            quote!(match __value {Some(__value) => Some(#copy), None => None})
        } else {
            copy
        })
    }

    pub(super) fn description(&self) -> &'static str {
        if self.token_count {
            "count for Copy tokens when queries borrow, Vec otherwise"
        } else if self.scalar_count() {
            "count only when queries borrow, Vec otherwise"
        } else {
            "integer fold"
        }
    }

    // Only primitive length accumulators can skip their element updates.
    // A fold closure, a user token or an action chain must still run.
    pub(super) fn scalar_count(&self) -> bool {
        !self.token_count && self.step.is_none()
    }

    fn storage_type(&self, optional: bool) -> TokenStream {
        let ty = &self.ty;
        if optional {
            quote!(Option<#ty>)
        } else {
            ty.clone()
        }
    }

    // Both ordinary reductions and fused shifts must use the same operation.
    pub fn update(&self, slot: TokenStream, elem: TokenStream) -> TokenStream {
        if self.step.is_none() {
            return quote!(#slot.push_value(#elem)?);
        }
        let next = self.append(quote!(*#slot), elem);
        quote!(*#slot = #next)
    }

    pub fn append(&self, acc: TokenStream, elem: TokenStream) -> TokenStream {
        let item = &self.item;
        let ty = &self.ty;
        if let Some(step) = &self.step {
            quote! {{
                let __step: fn(#ty, #item) -> #ty = #step;
                __step(#acc, #elem)
            }}
        } else {
            quote! {{
                let mut __list: #ty = #acc;
                (&mut __list).push_value(#elem)?;
                __list
            }}
        }
    }
}

#[derive(Default)]
pub(super) struct Lists {
    // A guard is part of the storage type. Reuse it so equivalent lists
    // still share one enum variant and one payload column.
    guards: BTreeMap<(String, bool, bool), Guard>,
    pub storage: BTreeMap<usize, Accumulator>,
    pub chains: BTreeMap<usize, (TokenStream, TokenStream)>,
    pub actions: BTreeMap<(usize, usize), TokenStream>,
    pub specialized: std::collections::BTreeSet<usize>,
}

struct Guard {
    name: Ident,
    item: Type,
    queries: Queries,
}

pub(super) fn integer(name: &str) -> bool {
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
    )
}

pub(super) fn primitive(n: &str) -> bool {
    integer(n) || matches!(n, "char" | "bool")
}

pub(super) fn name(ty: &Type) -> Option<&Ident> {
    let Type::Path(p) = ty else { return None };
    p.path.get_ident()
}

fn primitive_item(ty: &Type) -> bool {
    if let Some(id) = name(ty) {
        return primitive(&id.to_string());
    }
    // Literal inference emits fully qualified primitive paths. Do not
    // interpret a user type such as module::u8 as a primitive.
    let Type::Path(p) = ty else { return false };
    p.qself.is_none()
        && p.path.leading_colon.is_some()
        && p.path.segments.len() == 3
        && p.path.segments[0].ident == "core"
        && p.path.segments[1].ident == "primitive"
        && p.path.segments.iter().all(|s| s.arguments.is_none())
        && primitive(&p.path.segments[2].ident.to_string())
}

fn inner_type(ty: &Type, container: &str) -> Option<Type> {
    let Type::Path(p) = ty else {
        return None;
    };
    let seg = p.path.segments.last()?;
    if seg.ident != container {
        return None;
    }
    let syn::PathArguments::AngleBracketed(args) = &seg.arguments else {
        return None;
    };
    let syn::GenericArgument::Type(ty) = args.args.first()? else {
        return None;
    };
    Some(ty.clone())
}

fn item_type(ty: &TokenStream, optional: bool) -> Option<Type> {
    let mut ty = syn::parse2(ty.clone()).ok()?;
    if optional {
        ty = inner_type(&ty, "Option")?;
    }
    inner_type(&ty, "Vec")
}

pub(super) fn binding(expr: &Expr, id: &Ident) -> bool {
    matches!(expr, Expr::Path(p) if p.attrs.is_empty() && p.path.is_ident(id))
}

// Only total operations on integers can run before the consuming reduction.
// In particular, ordinary arithmetic can panic on overflow in debug builds.
pub(super) fn pure(expr: &Expr, args: &[&Ident]) -> bool {
    match expr {
        Expr::Path(_) => args.iter().any(|a| binding(expr, a)),
        Expr::Lit(l) => l.attrs.is_empty() && matches!(l.lit, syn::Lit::Int(_)),
        Expr::Cast(c) => {
            c.attrs.is_empty()
                && name(&c.ty).is_some_and(|n| integer(&n.to_string()))
                && pure(&c.expr, args)
        }
        Expr::MethodCall(m) => {
            m.attrs.is_empty()
                && m.turbofish.is_none()
                && matches!(
                    m.method.to_string().as_str(),
                    "wrapping_add" | "wrapping_mul" | "wrapping_sub"
                )
                && m.args.len() == 1
                && pure(&m.receiver, args)
                && pure(&m.args[0], args)
        }
        _ => false,
    }
}

fn optional_consumer(expr: &Expr, id: &Ident, item: Type) -> Option<(Accumulator, TokenStream)> {
    // Keep the Option tag and evaluate the fallback at the consumer.
    // Only the closure's private list becomes an accumulator.
    let Expr::MethodCall(call) = expr else {
        return None;
    };
    if call.method != "map_or"
        || !call.attrs.is_empty()
        || call.turbofish.is_some()
        || !binding(&call.receiver, id)
        || call.args.len() != 2
    {
        return None;
    }
    let default = &call.args[0];
    if !matches!(default, Expr::Lit(l) if l.attrs.is_empty() && matches!(l.lit, syn::Lit::Int(_) | syn::Lit::Bool(_)))
    {
        return None;
    }
    let Expr::Closure(map) = &call.args[1] else {
        return None;
    };
    if map.inputs.len() != 1
        || map.asyncness.is_some()
        || !map.attrs.is_empty()
        || !matches!(map.output, syn::ReturnType::Default)
    {
        return None;
    }
    let syn::Pat::Ident(param) = &map.inputs[0] else {
        return None;
    };
    if !param.attrs.is_empty() || param.by_ref.is_some() || param.subpat.is_some() {
        return None;
    }
    let arg = &param.ident;
    if let Some(queries) = Queries::in_map(&map.body, arg, id) {
        return Some((Accumulator::count(item, queries), quote!(#expr)));
    }
    let (acc, finish) = scalar(&map.body, arg, item, |_, _| false)?;
    Some((acc, quote!(#id.map_or(#default, |#arg| #finish))))
}

fn consumer(
    action: &CustomReduceAction,
    rewritten: Option<&TokenStream>,
    id: &Ident,
    item: Type,
    optional: bool,
    seed_is_item: impl Fn(&Expr, &Type) -> bool,
) -> Option<(Accumulator, TokenStream)> {
    let parse = |expr: &Expr, item: Type, allow_sibling: bool| {
        if optional {
            optional_consumer(expr, id, item)
        } else {
            scalar(expr, id, item, |e, t| allow_sibling && seed_is_item(e, t))
        }
    };
    // Reparse only if a different list's fold changed this action.
    let parsed;
    let block = if let Some(tokens) = rewritten {
        parsed = syn::parse2::<syn::Block>(tokens.clone()).ok()?;
        &parsed
    } else {
        action.block()?
    };
    if !optional && let Some(queries) = Queries::in_block(block, id) {
        return Some((
            Accumulator::count(item, queries),
            rewritten.unwrap_or(&action.body).clone(),
        ));
    }
    if let [Stmt::Expr(expr, None)] = block.stmts.as_slice() {
        if let Some(result) = parse(expr, item.clone(), true) {
            return Some(result);
        }
    }
    // A use item anywhere in the block (even after the let) can change
    // method lookup inside map_or. The module-level guard cannot see it.
    if block.stmts.iter().any(|stmt| {
        matches!(
            stmt,
            Stmt::Item(_) | Stmt::Macro(_) | Stmt::Expr(Expr::Macro(_), _)
        )
    }) {
        return None;
    }
    // Only replace the initializer. The local binding, surrounding actions
    // and final expression must still execute at the consuming reduction.
    for (idx, stmt) in block.stmts.iter().enumerate() {
        let Stmt::Local(local) = stmt else { continue };
        let Some(init) = &local.init else { continue };
        if !local.attrs.is_empty() || init.diverge.is_some() {
            continue;
        }
        let Some((acc, value)) = parse(&init.expr, item.clone(), false) else {
            continue;
        };
        let (before, rest) = block.stmts.split_at(idx);
        let after = &rest[1..];
        let pat = &local.pat;
        if !independent(quote!(#(#before)* #pat #(#after)*), id) {
            return None;
        }
        return Some((acc, quote!({ #(#before)* let #pat = #value; #(#after)* })));
    }
    None
}

// A second use can observe Vec-specific properties or mutate the list.
// Be conservative about shadowing, raw identifiers and implicit macro captures.
fn independent(tokens: TokenStream, id: &Ident) -> bool {
    use proc_macro2::TokenTree;
    use syn::ext::IdentExt;
    let mut iter = tokens.into_iter().peekable();
    while let Some(t) = iter.next() {
        match t {
            TokenTree::Ident(i) if i.unraw() == id.unraw() => return false,
            TokenTree::Group(g) if !independent(g.stream(), id) => return false,
            TokenTree::Punct(p) if p.as_char() == '#' => return false,
            TokenTree::Punct(p) if p.as_char() == '!' => {
                if !matches!(iter.peek(), Some(TokenTree::Group(g)) if g.stream().is_empty()) {
                    return false;
                }
            }
            _ => {}
        }
    }
    true
}

fn scalar(
    expr: &Expr,
    id: &Ident,
    item: Type,
    seed_is_item: impl FnOnce(&Expr, &Type) -> bool,
) -> Option<(Accumulator, TokenStream)> {
    let (expr, cast) = match expr {
        Expr::Cast(c) if c.attrs.is_empty() => {
            let ty = &c.ty;
            (&*c.expr, quote!(as #ty))
        }
        _ => (expr, quote!()),
    };
    let Expr::MethodCall(call) = expr else {
        return None;
    };
    if !call.attrs.is_empty() || call.turbofish.is_some() {
        return None;
    }
    // Leave the final cast at the original reduction, including when unit
    // elimination has threaded it into a longer chain of actions.
    let finish = quote!({ #id #cast });
    if call.method != "fold" || call.args.len() != 2 || !integer(&name(&item)?.to_string()) {
        return None;
    }
    let Expr::MethodCall(iter) = &*call.receiver else {
        return None;
    };
    if iter.method != "into_iter"
        || !iter.attrs.is_empty()
        || iter.turbofish.is_some()
        || !iter.args.is_empty()
        || !binding(&iter.receiver, id)
    {
        return None;
    }
    let Expr::Closure(step) = &call.args[1] else {
        return None;
    };
    if !step.attrs.is_empty()
        || step.inputs.len() != 2
        || step.asyncness.is_some()
        || !matches!(step.output, syn::ReturnType::Default)
    {
        return None;
    }
    // Only a noncapturing, infallible closure can move to the item reduction.
    let args = step
        .inputs
        .iter()
        .map(|p| match p {
            syn::Pat::Ident(i)
                if i.attrs.is_empty() && i.by_ref.is_none() && i.subpat.is_none() =>
            {
                Some(&i.ident)
            }
            _ => None,
        })
        .collect::<Option<Vec<_>>>()?;
    if !pure(&step.body, &args) {
        return None;
    }
    let initial = &call.args[0];
    let item_name = name(&item)?;
    let ty = if let Expr::Lit(seed) = initial {
        let syn::Lit::Int(lit) = &seed.lit else {
            return None;
        };
        if !seed.attrs.is_empty() || !integer(lit.suffix()) {
            return None;
        }
        format_ident!("{}", lit.suffix())
    } else if seed_is_item(initial, &item) {
        item_name.clone()
    } else {
        return None;
    };
    // Integer addition modulo 2^N is associative. Sharing a zero seed lets
    // different consumers of the same list supply different initial values.
    // Keep the seed expression and any final cast at the original reduction.
    let forwards_first = item_name == &ty
        && matches!(&*step.body, Expr::MethodCall(m)
        if m.method == "wrapping_add" && binding(&m.receiver, args[0]) && binding(&m.args[0], args[1]));
    let (seed, finish) = if forwards_first {
        let zero = syn::LitInt::new(&format!("0{ty}"), ty.span());
        (quote!(#zero), quote!({ #id.wrapping_add(#initial) #cast }))
    } else if matches!(initial, Expr::Lit(_)) {
        (quote!(#initial), finish)
    } else {
        return None;
    };
    Some((
        Accumulator {
            ty: quote!(#ty),
            seed,
            forwards_first,
            step: Some(step.clone()),
            token_count: false,
            queries: Queries::default(),
            item,
        },
        finish,
    ))
}

// Only whole-action folds can refer directly to a sibling without
// intervening declarations that might shadow its binding. Keep unwrap_or at
// the consumer and require the parser's own optional wrapper.
fn compatible_seed(g: &Grammar, rule: &Rule, pos: usize, seed: &Expr, item: &Type) -> bool {
    use rusty_lr_core::parser::nonterminal::NonTerminalType::Optional;
    let (source, optional) = match seed {
        Expr::MethodCall(call)
            if call.attrs.is_empty()
                && call.turbofish.is_none()
                && call.method == "unwrap_or"
                && call.args.len() == 1
                && matches!(&call.args[0], Expr::Lit(x) if x.attrs.is_empty() && matches!(x.lit, syn::Lit::Int(_))) =>
        {
            (&*call.receiver, true)
        }
        Expr::Path(_) => (seed, false),
        _ => return false,
    };
    rule.tokens.iter().enumerate().any(|(idx, token)| {
        if idx == pos || !binding(source, &rule.token_binding_ident(idx)) {
            return false;
        }
        // A unit production may have been inlined into the seed symbol.
        let output = if let Some(&last) = token.reduce_action_chains.last() {
            if optional {
                return false;
            }
            g.custom_reduce_actions[last].output_type.as_ref()
        } else if let Symbol::NonTerminal(n) = token.symbol {
            let nt = &g.nonterminals[n];
            if optional && !(nt.is_auto_generated() && nt.nonterm_type == Some(Optional)) {
                return false;
            }
            nt.ruletype.as_ref()
        } else {
            None
        };
        let Some(ty) = output.and_then(|t| syn::parse2::<Type>(t.clone()).ok()) else {
            return false;
        };
        if optional {
            let expected: Type = syn::parse_quote!(Option<#item>);
            ty == expected
        } else {
            &ty == item
        }
    })
}

impl Lists {
    /// Use the same guard for the target's layout report and its storage.
    pub(super) fn count_guard(&self, nt: usize) -> Option<&Ident> {
        let acc = self.storage.get(&nt)?;
        acc.step
            .is_none()
            .then(|| &self.guards[&acc.queries.key(&acc.item)].name)
    }

    // A later list can supply an expected method result that an earlier
    // call inside a larger expression lacked. Emit only after all groups.
    pub fn guards(&self, prefix: &TokenStream) -> TokenStream {
        self.guards
            .values()
            .map(|g| g.queries.guard(prefix, &g.item, &g.name))
            .collect()
    }

    pub fn analyze(g: &Grammar, mut skipped: impl FnMut(usize, &'static str)) -> Self {
        let mut result = Self::default();
        if !g.optimize || !g.merges.is_empty() {
            return result;
        }
        // Group the left-recursive core with *all* its exit wrappers. Greedy,
        // lazy and optional uses can share the same underlying repetition.
        let mut uses = vec![Vec::new(); g.nonterminals.len()];
        for (lhs, nt) in g.nonterminals.iter().enumerate() {
            // A bypassed identity has no remaining reduce state, but its
            // parent still receives the list payload directly. For example,
            // one start can return the Vec while another asks for its length.
            for (local, rule) in nt.rules.iter().enumerate().filter(|(_, r)| {
                r.is_used
                    || (r.tokens.len() == 1
                        && g.reduce_only_state_bypass_push(lhs, r) == Some(true))
            }) {
                for (pos, t) in rule.tokens.iter().enumerate() {
                    if let Symbol::NonTerminal(n) = t.symbol {
                        uses[n].push((lhs, local, pos));
                    }
                }
            }
        }
        for (root, nt) in g.nonterminals.iter().enumerate() {
            if nt.nonterm_type == Some(PlusLeft) && nt.is_auto_generated() && nt.ruletype.is_some()
            {
                if let Err(reason) = result.try_group(g, root, &uses) {
                    skipped(root, reason);
                }
            }
        }
        result
    }

    fn try_group(
        &mut self,
        g: &Grammar,
        root: usize,
        uses: &[Vec<(usize, usize, usize)>],
    ) -> Result<(), &'static str> {
        let item = g.nonterminals[root]
            .ruletype
            .as_ref()
            .and_then(|ty| item_type(ty, false))
            .ok_or("unsupported list type")?;
        // Only tokens have a concrete user-defined type known to the emitted
        // parser without following arbitrary nonterminal action chains.
        // Keep compound types out of the module-level probe and the Leaf
        // copy path. They can refer to $allocator or require nested copies.
        if !primitive_item(&item) && name(&item).is_none() {
            return Err("unsupported item type");
        }
        if !primitive_item(&item)
            && syn::parse2::<Type>(g.token_typename.clone()).as_ref().ok() != Some(&item)
        {
            return Err("item is neither a supported primitive nor the token type");
        }
        let mut group = vec![root];
        // Record edits locally until every use has been checked. Never
        // expose an accumulator to a consumer that expects the original Vec.
        let mut actions = BTreeMap::new();
        let mut specialized = Vec::new();
        let mut chains = Vec::new();
        let mut plan: Option<Accumulator> = None;
        let mut next = 0;
        while next < group.len() {
            let n = group[next];
            next += 1;
            let nt = &g.nonterminals[n];
            let optional = nt.nonterm_type == Some(Optional);
            if nt.ruletype_boxed
                || nt
                    .ruletype
                    .as_ref()
                    .and_then(|ty| item_type(ty, optional))
                    .as_ref()
                    != Some(&item)
            {
                return Err("boxed or incompatible list wrapper");
            }
            for &(lhs, local, pos) in &uses[n] {
                let parent = &g.nonterminals[lhs];
                let rule = &parent.rules[local];
                let t = &rule.tokens[pos];
                let candidate = if let Some(&chain) = t.reduce_action_chains.first() {
                    // A unit action shared across references is attached to
                    // the same source symbol by unit elimination.
                    let action = &g.custom_reduce_actions[chain];
                    let (arg, _) = action
                        .input_type
                        .as_ref()
                        .ok_or("action chain discards its input")?;
                    let (mut acc, finish) = consumer(
                        &action.body,
                        None,
                        &format_ident!("{}", arg),
                        item.clone(),
                        optional,
                        |_, _| false,
                    )
                    .ok_or("action chain is not a supported count or integer fold")?;
                    acc.queries
                        .context(g, &action.body, &format_ident!("{}", arg), optional);
                    specialized.extend(action.body.check_id);
                    chains.push((chain, optional, finish));
                    acc
                } else {
                    match &rule.reduce_action {
                        Some(ReduceAction::VecPush { vec_idx, .. })
                            if *vec_idx == pos && lhs == root =>
                        {
                            continue;
                        }
                        Some(ReduceAction::Identity(i))
                            if *i == pos
                                && parent.is_auto_generated()
                                && !optional
                                && matches!(parent.nonterm_type, Some(Star | Plus | Group))
                                // A second alternative could supply an unoptimized Vec.
                                && (parent.nonterm_type != Some(Group) || parent.rules.len() == 1) =>
                        {
                            if !group.contains(&lhs) {
                                group.push(lhs);
                            }
                            continue;
                        }
                        Some(ReduceAction::OptionSome(i))
                            if *i == pos
                                && !optional
                                && parent.is_auto_generated()
                                && parent.nonterm_type == Some(Optional) =>
                        {
                            if !group.contains(&lhs) {
                                group.push(lhs);
                            }
                            continue;
                        }
                        Some(ReduceAction::Custom(custom)) => {
                            let mut binding = rule.token_binding_ident(pos);
                            if let Some(mapto) = &t.mapto
                                && custom.contains_ident(&format!("__rustylr_data_{pos}"))
                            {
                                if custom.contains_ident(mapto.value()) {
                                    return Err("action also uses the positional binding");
                                }
                                binding = format_ident!("__rustylr_data_{pos}");
                            }
                            // Multiple independent lists can feed the same action.
                            let key = (lhs, local);
                            let body = actions.get(&key).or_else(|| self.actions.get(&key));
                            let (mut acc, finish) = consumer(
                                custom,
                                body,
                                &binding,
                                item.clone(),
                                optional,
                                |seed, ty| compatible_seed(g, rule, pos, seed, ty),
                            )
                            .ok_or("action is not a supported count or integer fold")?;
                            acc.queries.context(g, custom, &binding, optional);
                            specialized.extend(custom.check_id);
                            if acc.step.is_some() {
                                actions.insert(key, finish);
                            }
                            acc
                        }
                        _ => return Err("another rule requires the list value"),
                    }
                };
                if let Some(old) = &mut plan {
                    if candidate.step != old.step
                        || candidate.seed.to_string() != old.seed.to_string()
                    {
                        return Err("list uses require different accumulators");
                    }
                    old.queries.merge(&candidate.queries);
                } else {
                    plan = Some(candidate);
                }
            }
        }
        let mut plan = plan.ok_or("no count or integer fold consumes the list")?;
        if plan.step.is_none() {
            let prefix = &g.module_prefix;
            let count = quote!(#prefix::parser::semantic_value::count);
            let guard = &self
                .guards
                .entry(plan.queries.key(&item))
                .and_modify(|g| g.queries.merge(&plan.queries))
                .or_insert_with(|| Guard {
                    name: format_ident!("__RUSTYLR_COUNT_{}", root),
                    item: item.clone(),
                    queries: plan.queries.clone(),
                })
                .name;
            plan.ty =
                quote!(<#count::Select<#guard> as #count::Storage<#item,__RustyLRAllocator>>::List);
            let ty = &plan.ty;
            plan.seed = quote!(<#ty as #prefix::parser::semantic_value::Column<_>>::empty_in(__rustylr_allocator));
        }
        for n in group {
            let mut storage = plan.clone();
            storage.ty = plan.storage_type(g.nonterminals[n].nonterm_type == Some(Optional));
            self.storage.insert(n, storage);
        }
        self.actions.extend(actions);
        self.specialized.extend(specialized);
        for (chain, optional, finish) in chains {
            self.chains
                .insert(chain, (plan.storage_type(optional), finish));
        }
        Ok(())
    }
}
