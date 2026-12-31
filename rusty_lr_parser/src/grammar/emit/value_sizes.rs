//! Describe the final payload groups for target-side layout measurements.

use super::{Grammar, type_name};
use proc_macro2::{Ident, TokenStream};
use quote::quote;
use std::collections::BTreeSet;

impl Grammar {
    pub(super) fn emit_value_sizes(
        &self,
        variants: &[(Ident, TokenStream, bool)],
        nonterms: &[Ident],
        terminal: &Ident,
    ) -> TokenStream {
        let module = &self.module_prefix;
        // Use the emitter's final groups, including shared terminal variants
        // and scalar accumulators chosen in place of repetition lists.
        let mut symbols = rusty_lr_core::hash::HashMap::<_, BTreeSet<String>>::default();
        symbols
            .entry(terminal)
            .or_default()
            .insert("%tokentype".into());
        for (nt, name) in nonterms.iter().enumerate() {
            symbols
                .entry(name)
                .or_default()
                .insert(self.nonterm_pretty_name(nt));
        }
        let rows = variants.iter().map(|(name, ty, boxed)| {
            let labels = &symbols[name];
            let spelling = type_name(ty);
            quote! { (#ty, #spelling, #boxed, &[#(#labels),*]) }
        });

        quote! {
            #module::__rusty_lr_value_sizes! {
                Parser, __Data<__RustyLRAllocator>, #(#rows),*
            }
        }
    }
}
