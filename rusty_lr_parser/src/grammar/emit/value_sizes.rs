//! Optional target-side layout measurements for the generated semantic value enum.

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
        let count = variants.len();
        let rows = variants.iter().map(|(name, ty, boxed)| {
            let labels = &symbols[name];
            let spelling = type_name(ty);
            quote! {
                value_sizes::Variant {
                    symbols: &[#(#labels),*],
                    ty: #spelling,
                    is_boxed: #boxed,
                    inline: ::core::alloc::Layout::new::<#ty>(),
                    with_box: ::core::alloc::Layout::new::<#module::__prelude::Box<#ty, __RustyLRAllocator>>(),
                }
            }
        });

        quote! {
            /// Target layouts of the semantic value stack and its payloads.
            #[allow(dead_code)]
            pub mod value_sizes {
                use ::core::alloc::Layout;

                /// One variant shared by all listed symbols. Layouts exclude heap contents.
                #[derive(Clone, Copy, Debug)]
                pub struct Variant {
                    /// Grammar symbols or patterns sharing this variant.
                    pub symbols: &'static [&'static str],
                    /// Payload type before the grammar's `box` modifier.
                    pub ty: &'static str,
                    /// Whether the grammar applies `box` to this group.
                    pub is_boxed: bool,
                    /// Payload layout without the modifier.
                    pub inline: Layout,
                    /// Layout of a box containing the payload with the selected allocator.
                    pub with_box: Layout,
                }

                impl Variant {
                    /// Current payload layout, excluding the enum's tag and padding.
                    pub const fn stored(&self) -> Layout {
                        if self.is_boxed { self.with_box } else { self.inline }
                    }
                }

                /// Display lists payloads from largest to smallest by stored size.
                #[derive(Debug)]
                pub struct Report {
                    /// One element of the ordinary semantic value stack, including padding.
                    pub slot: Layout,
                    /// Whether the parser also has code for separate typed columns.
                    pub typed_stack: bool,
                    /// One entry per payload variant, in generated enum order.
                    pub variants: &'static [Variant; #count],
                }

                impl ::core::fmt::Display for Report {
                    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
                        ::core::writeln!(f, "Semantic value slot: {} bytes (alignment {})",
                            self.slot.size(), self.slot.align())?;
                        if self.typed_stack {
                            ::core::writeln!(f, "Some paths can store payloads in separate typed columns.")?;
                        }
                        ::core::write!(f, "  stored  align  inline     box  symbols (type)")?;
                        let mut rows = self.variants.each_ref();
                        rows.sort_unstable_by_key(|v| ::core::cmp::Reverse((v.stored().size(), v.stored().align())));
                        for row in rows {
                            ::core::write!(f, "\n{:8} {:6} {:7} {:7}  ",
                                row.stored().size(), row.stored().align(), row.inline.size(), row.with_box.size())?;
                            for (i, symbol) in row.symbols.iter().enumerate() {
                                if i != 0 {
                                    f.write_str(", ")?;
                                }
                                f.write_str(symbol)?;
                            }
                            ::core::write!(f, " ({}{})", if row.is_boxed { "box " } else { "" }, row.ty)?;
                        }
                        Ok(())
                    }
                }
            }

            #[allow(dead_code, unused_braces, unused_parens)]
            impl Parser {
                /// Measure semantic values for the default allocator on this target.
                pub const fn value_sizes() -> value_sizes::Report {
                    Self::value_sizes_in::<#module::__prelude::Global>()
                }

                /// Measure semantic values for the allocator type used with `new_in`.
                /// Does not construct the allocator or run the parser.
                pub const fn value_sizes_in<__RustyLRAllocator: #module::__prelude::Allocator + Copy>() -> value_sizes::Report {
                    value_sizes::Report {
                        slot: ::core::alloc::Layout::new::<__Data<__RustyLRAllocator>>(),
                        typed_stack: <__Data<__RustyLRAllocator> as #module::parser::semantic_value::SemanticValue>::TYPED_STACK,
                        variants: const { &[#(#rows),*] },
                    }
                }
            }
        }
    }
}
