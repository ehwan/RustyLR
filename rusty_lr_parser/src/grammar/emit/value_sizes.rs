//! Describe the final payload groups for target-side layout measurements.

use super::{Grammar, list::Lists, type_name};
use proc_macro2::{Ident, TokenStream};
use quote::quote;
use rusty_lr_core::hash::HashMap;
use rusty_lr_core::parser::nonterminal::NonTerminalType::Optional;
use std::collections::BTreeSet;

impl Grammar {
    pub(super) fn emit_value_sizes(
        &self,
        variants: &[(Ident, TokenStream, bool)],
        nonterms: &[Ident],
        terminal: &Ident,
        lists: &Lists,
    ) -> TokenStream {
        let module = &self.module_prefix;
        // Use the emitter's final groups, including shared terminal variants
        // and scalar accumulators chosen in place of repetition lists.
        let mut symbols = HashMap::<_, BTreeSet<String>>::default();
        let mut selected = HashMap::default();
        symbols
            .entry(terminal)
            .or_default()
            .insert("%tokentype".into());
        for (nt, name) in nonterms.iter().enumerate() {
            symbols
                .entry(name)
                .or_default()
                .insert(self.nonterm_pretty_name(nt));
            if let Some(guard) = lists.count_guard(nt) {
                // The generated type is a projection. Show the representation
                // chosen by Rust without exposing the internal guard name.
                let nt = &self.nonterminals[nt];
                let original = type_name(nt.ruletype.as_ref().expect("typed repetition"));
                let count = if nt.nonterm_type == Some(Optional) {
                    "Option<Count>"
                } else {
                    "Count"
                };
                selected.insert(name, quote!(if #guard { #count } else { #original }));
            }
        }
        let rows = variants.iter().map(|(name, ty, boxed)| {
            let labels = &symbols[name];
            let spelling = selected.remove(name).unwrap_or_else(|| {
                let text = type_name(ty);
                quote!(#text)
            });
            quote! { (#ty, #spelling, #boxed, &[#(#labels),*]) }
        });

        quote! {
            #module::__rusty_lr_value_sizes! {
                Parser, __Data<__RustyLRAllocator>, #(#rows),*
            }
        }
    }
}
