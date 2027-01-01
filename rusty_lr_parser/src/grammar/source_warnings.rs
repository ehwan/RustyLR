//! Source diagnostics run before any transformation can rename bindings,
//! merge set entries, or inline a valueless production.
use std::collections::BTreeSet;

use proc_macro2::{Span, TokenStream};
use rusty_lr_core::hash::HashMap;
use syn::visit::Visit;

use super::{Grammar, Terminal};
use crate::error::Warning;
use crate::nonterminal_info::ReduceAction;
use crate::symbol::MappedSymbol;
use crate::{IdentOrLiteral, Located, Location, utils};

// Only infer a named read from a plain Rust value path. A local of the
// same name, even in a nested pattern, makes such a diagnosis uncertain.
// Macro input is opaque here; liveness still accounts for its captures.
#[derive(Default)]
struct References {
    paths: HashMap<String, Span>,
    locals: BTreeSet<String>,
    has_items: bool,
}

impl<'ast> Visit<'ast> for References {
    fn visit_item(&mut self, _: &'ast syn::Item) {
        // A local item or glob import can change what an unqualified
        // name resolves to anywhere in this block.
        self.has_items = true;
    }

    fn visit_expr_path(&mut self, path: &'ast syn::ExprPath) {
        if let Some(id) = path.path.get_ident() {
            self.paths
                .entry(utils::ident_fragment(&id.to_string()).to_owned())
                .or_insert(id.span());
        }
    }
    fn visit_pat_ident(&mut self, pat: &'ast syn::PatIdent) {
        self.locals
            .insert(utils::ident_fragment(&pat.ident.to_string()).to_owned());
        syn::visit::visit_pat_ident(self, pat);
    }
}

impl References {
    fn from_action(action: &TokenStream) -> Self {
        let mut refs = Self::default();
        if let Ok(expr) = syn::parse2::<syn::Expr>(action.clone()) {
            refs.visit_expr(&expr);
        }
        refs
    }

    fn read(&self, name: &str) -> Option<Span> {
        if self.has_items || self.locals.contains(name) {
            None
        } else {
            self.paths.get(name).copied()
        }
    }
}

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
                let refs = refs.get_or_insert_with(|| References::from_action(body));
                if let Some(span) = refs
                    .read(key)
                    .or_else(|| refs.read(&utils::location_variable_name(key)))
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
