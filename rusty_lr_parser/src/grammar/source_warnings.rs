//! Source diagnostics run before any transformation can rename bindings,
//! merge set entries, or inline a valueless production.
use std::collections::BTreeSet;

use proc_macro2::TokenStream;
use rusty_lr_core::hash::HashMap;

use super::{Grammar, Terminal};
use crate::error::Warning;
use crate::nonterminal_info::{CustomReduceAction, ReduceAction};
use crate::symbol::MappedSymbol;
use crate::{IdentOrLiteral, Located, Location, utils};

impl Grammar {
    pub(super) fn warn_action_bindings(
        &mut self,
        owner: &Located<String>,
        tokens: &[MappedSymbol],
        explicit: &[bool],
        prec: Option<&IdentOrLiteral>,
        action: &ReduceAction,
        body: &TokenStream,
    ) {
        let mut names = HashMap::default();
        for (i, t) in tokens.iter().enumerate() {
            let Some(binding) = &t.mapto else { continue };
            let key = utils::ident_fragment(binding.value());
            if key == "_" {
                continue;
            }
            let (_, last, count) = names.entry(key).or_insert((i, i, 0));
            *last = i;
            *count += usize::from(explicit[i]);
        }
        let site = |i: usize| {
            if explicit[i] {
                tokens[i].mapto.as_ref().unwrap().location()
            } else {
                tokens[i].location
            }
        };
        let mut refs = None;
        for (i, t) in tokens.iter().enumerate() {
            let Some(binding) = &t.mapto else { continue };
            let key = utils::ident_fragment(binding.value());
            let Some(&(first, last, explicit_count)) = names.get(key) else {
                continue;
            };
            // Two explicit occurrences already have a binding_shadow warning.
            if last != i || explicit_count > 1 {
                continue;
            }
            if first != last {
                let refs = match action {
                    ReduceAction::Custom(a) => a,
                    _ => refs.get_or_insert_with(|| CustomReduceAction::new(body.clone())),
                };
                if let Some(span) = refs
                    .read_span(key)
                    .or_else(|| refs.read_span(&utils::location_variable_name(key)))
                {
                    let start = self.span_manager.add_span(span);
                    self.warnings.push(Warning::AmbiguousBinding {
                        nonterm_name: owner.clone(),
                        name: binding.value().clone(),
                        location: Location::Range(start, start + 1),
                        first: site(first),
                        last: site(last),
                        position: last + 1,
                    });
                }
                continue;
            }
            if !explicit[i]
                || key.starts_with('_')
                || matches!(prec, Some(IdentOrLiteral::Ident(id)) if id == binding)
            {
                continue;
            }
            // Count all spellings of this slot, including positional reads,
            // locations, and the formatter captures recognized by liveness.
            let used = match action {
                ReduceAction::Identity(index) => *index == i,
                ReduceAction::Custom(a) => {
                    a.contains_ident(key)
                        || a.contains_ident(&utils::location_variable_name(key))
                        || a.contains_ident(&format!("__rustylr_data_{i}"))
                        || a.contains_ident(&format!("__rustylr_location_{i}"))
                }
                _ => true,
            };
            if !used {
                self.warnings.push(Warning::UnusedBinding {
                    nonterm_name: owner.clone(),
                    binding: binding.clone(),
                });
            }
        }
    }

    pub(crate) fn warn_empty_set(
        &mut self,
        owner: Option<&Located<String>>,
        location: Location,
        negated: bool,
        items: &BTreeSet<Terminal>,
    ) {
        let Some(name) = owner else { return };
        // The synthetic fallback is an actual possibility for arbitrary
        // Rust tokens. Only char and u8 have a provably exhaustive domain.
        let empty = if negated {
            items.len() + 1 == self.terminals.len() && self.covers_literal_domain()
        } else {
            items.is_empty()
        };
        if empty {
            self.warnings.push(Warning::EmptyTerminalSet {
                nonterm_name: name.clone(),
                location,
            });
        }
    }
}
