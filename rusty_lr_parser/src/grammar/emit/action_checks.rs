//! rustc must see an expression even when no parser path needs its value.
//! Keep the argument types independent of the optimized stack representation.

use proc_macro2::TokenStream;
use quote::{format_ident, quote};
use rusty_lr_core::{Symbol, TerminalSymbol};

use super::Grammar;
use crate::nonterminal_info::ReduceAction;
use crate::utils;

pub(crate) struct ActionCheck {
    // Named and positional references to one slot share one owned value.
    bindings: Vec<(String, Option<String>, TokenStream)>,
    body: TokenStream,
    pub(super) result: Option<TokenStream>,
}

impl Grammar {
    /// Record only user actions, after placeholder inference and before any
    /// pass can erase a type, inline a unit rule or prune its helper.
    pub(in crate::grammar) fn record_action_checks(&mut self) {
        let types: Vec<_> = self
            .nonterminals
            .iter()
            .map(|n| n.ruletype.clone())
            .collect();
        let input_type = |symbol: Symbol<TerminalSymbol<usize>, usize>| match symbol {
            Symbol::Terminal(TerminalSymbol::Terminal(_)) => Some(&self.token_typename),
            Symbol::NonTerminal(i) => types[i].as_ref(),
            _ => None,
        };
        for nt in &mut self.nonterminals {
            if nt.is_auto_generated() {
                continue;
            }
            for rule in &mut nt.rules {
                // Forwarding across a coercion (e.g. &[T; N] -> &[T]) is
                // a typed conversion. Preserve that boundary in unit chains.
                if let Some(ReduceAction::Identity(i)) = &rule.reduce_action
                    && let Some(output) = &nt.ruletype
                {
                    let input = input_type(rule.tokens[*i].symbol);
                    if input.is_some_and(|ty| same_type(ty, output)) {
                        continue;
                    }
                    let name = rule.token_binding_ident(*i);
                    rule.reduce_action = Some(ReduceAction::new_custom(quote!({ #name })));
                }
                let Some(ReduceAction::Custom(action)) = &mut rule.reduce_action else {
                    continue;
                };
                action.check_id = Some(self.action_checks.len());
                let mut bindings = Vec::new();
                for (i, token) in rule.tokens.iter().enumerate() {
                    let name = token.mapto.as_ref().map(|n| n.value().clone());
                    let mut bind = |pos: String, name: Option<String>, ty: &TokenStream| {
                        let name = name.filter(|n| action.contains_ident(n));
                        if action.contains_ident(&pos) {
                            bindings.push((pos, name, ty.clone()));
                        } else if let Some(name) = name {
                            bindings.push((name, None, ty.clone()));
                        }
                    };
                    if let Some(ty) = input_type(token.symbol) {
                        bind(format!("__rustylr_data_{i}"), name.clone(), ty);
                    }
                    bind(
                        format!("__rustylr_location_{i}"),
                        name.as_deref().map(utils::location_variable_name),
                        &self.location_typename,
                    );
                }
                self.action_checks.push(ActionCheck {
                    bindings,
                    body: action.body.clone(),
                    result: nt.ruletype.clone(),
                });
            }
        }
    }

    pub(super) fn elided_action_checks(&self, lists: &super::list::Lists) -> TokenStream {
        let mut live = vec![false; self.action_checks.len()];
        for rule in self.nonterminals.iter().flat_map(|nt| &nt.rules) {
            if rule.is_used
                && let Some(ReduceAction::Custom(a)) = &rule.reduce_action
                && let Some(i) = a.check_id
            {
                live[i] = true;
            }
        }
        for helper in &self.custom_reduce_actions {
            if let Some(i) = helper.body.check_id {
                live[i] = true;
            }
        }
        let mut checks = TokenStream::new();
        let location = &self.location_typename;
        let error = &self.error_typename;
        for (
            i,
            ActionCheck {
                bindings,
                body,
                result,
            },
        ) in self.action_checks.iter().enumerate()
        {
            // A surviving action can also change representation. In
            // particular an integer fold no longer contains the source
            // iterator call and a count can be Copy even though Vec is not.
            if live[i] && !lists.specialized.contains(&i) {
                continue;
            }
            let method = format_ident!("__check_action_{i}");
            let mut args = TokenStream::new();
            let mut aliases = TokenStream::new();
            for (j, (name, alias, ty)) in bindings.iter().enumerate() {
                let arg = format_ident!("__input_{j}");
                let name = format_ident!("{}", name);
                args.extend(quote!(#arg: #ty,));
                aliases.extend(quote!(let mut #name = #arg;));
                if let Some(alias) = alias {
                    let alias = format_ident!("{}", alias);
                    aliases.extend(quote!(let mut #alias = #name;));
                }
            }
            // A valueless rule discards the tail expression, but return
            // and ? inside it still target the action's Result.
            let evaluate = super::action_result(body, result.as_ref(), error);
            let check = if result.is_some() {
                quote!(let _ = #evaluate?;)
            } else {
                quote!(#evaluate?;)
            };
            checks.extend(quote! {
                #[allow(dead_code)]
                fn #method(
                    #args
                    __rustylr_location0: &#location,
                    allocator: __RustyLRAllocator,
                ) -> Result<(), #error> {
                    #aliases
                    #check
                    Ok(())
                }
            });
        }
        checks
    }
}

// Token spacing can change when substituting allocator or inferred types.
fn same_type(a: &TokenStream, b: &TokenStream) -> bool {
    a.to_string() == b.to_string()
        || matches!(
            (syn::parse2::<syn::Type>(a.clone()), syn::parse2::<syn::Type>(b.clone())),
            (Ok(left), Ok(right)) if left == right
        )
}
