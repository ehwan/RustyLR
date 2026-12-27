//! Build the complete DFS rows at generation time. Packed interpreter cells
//! deliberately omit conflicts, so they cannot reconstruct these rows.

use std::collections::BTreeMap;

use proc_macro2::{Literal, TokenStream};
use quote::quote;
use rusty_lr_core::parser::table::{FoldAction, IntermediateShift};

use crate::grammar::{Grammar, ResolvedTableLayout};

#[derive(Default)]
struct Rows {
    spans: Vec<TokenStream>,
    keys: Vec<Literal>,
    cells: Vec<(usize, TokenStream)>,
    len: usize,
}

impl Rows {
    fn push(&mut self, row: BTreeMap<usize, TokenStream>, stride: usize, sparse: bool) {
        let start = self.len;
        let first = if stride != 0 || sparse {
            0
        } else {
            row.keys().next().copied().unwrap_or(0)
        };
        for (key, cell) in row {
            if sparse {
                self.keys.push(Literal::usize_unsuffixed(key));
            } else {
                self.len = start + key - first;
            }
            self.cells.push((self.len, cell));
            self.len += 1;
        }
        if stride != 0 {
            self.len = start + stride;
        } else {
            let len = Literal::usize_unsuffixed(self.len - start);
            let start = Literal::usize_unsuffixed(start);
            let first = Literal::usize_unsuffixed(first);
            self.spans.push(quote!((#start, #first, #len)));
        }
    }

    fn emit(self, ranks: Option<(Vec<u16>, Vec<u8>)>) -> TokenStream {
        let Self {
            spans,
            keys,
            cells,
            len,
        } = self;
        let ranks = if let Some((offsets, ranks)) = ranks {
            let bytes = Literal::byte_string(&ranks);
            quote!(Some((&[ #(#offsets),* ], #bytes)))
        } else {
            quote!(None)
        };
        // A forced dense layout can have large gaps. Avoid expanding one
        // source token for each empty slot in that case.
        let values = if len > cells.len() * 3 {
            let writes = cells.into_iter().map(|(i, cell)| {
                let i = Literal::usize_unsuffixed(i);
                quote!(values[#i] = Some(#cell);)
            });
            quote!(&{
                let mut values = [const { None }; #len];
                #(#writes)*
                values
            })
        } else {
            let mut values = vec![quote!(None); len];
            for (i, cell) in cells {
                values[i] = quote!(Some(#cell));
            }
            quote!(&[ #(#values),* ])
        };
        quote!(StaticRows {
            values: #values,
            spans: &[ #(#spans),* ],
            keys: &[ #(#keys),* ],
            ranks: #ranks,
        })
    }
}

fn target(shift: IntermediateShift) -> TokenStream {
    let state = Literal::usize_unsuffixed(shift.state);
    let push = shift.push;
    quote!(ShiftTarget::new(#state, #push))
}

fn reductions(rules: &[usize], cap: usize) -> TokenStream {
    if cap == 1 {
        let rule = Literal::usize_unsuffixed(rules[0]);
        return quote!(#rule);
    }
    let len = Literal::usize_unsuffixed(rules.len());
    let padded = rules
        .iter()
        .copied()
        .chain(std::iter::repeat(0))
        .take(cap)
        .map(Literal::usize_unsuffixed);
    quote!(StaticRules([#(#padded),*], #len))
}

impl Grammar {
    pub(super) fn emit_flat_actions(
        &self,
        cap: usize,
        width: usize,
        nt_width: usize,
    ) -> TokenStream {
        let sparse = self.resolved_layout == ResolvedTableLayout::SparseFlat;
        let mut terms = Rows::default();
        let mut gotos = Rows::default();
        let mut folds = Vec::new();
        let mut fold_ids = BTreeMap::new();

        for state in &self.states {
            // Merge by generated discriminant so lookup and expected-symbol
            // iteration use the same order, including error and virtual starts.
            let mut row = BTreeMap::new();
            for &(term, shift) in &state.shift_goto_map_term {
                row.insert(self.terminal_index(term), (Some(shift), None));
            }
            for (term, rules) in &state.reduce_map {
                let shift_first = state.shift_first_terms.binary_search(term).is_ok();
                row.entry(self.terminal_index(*term)).or_default().1 =
                    Some((reductions(rules, cap), shift_first));
            }
            let row = row
                .into_iter()
                .map(|(key, (shift, reduce))| {
                    let action = match (shift, reduce) {
                        (Some(shift), Some((rules, shift_first))) => {
                            assert_eq!(shift.fold, FoldAction::None);
                            let dest = target(shift);
                            if shift_first {
                                quote!(TermAction::ShiftThenReduce(#dest, #rules))
                            } else {
                                quote!(TermAction::ReduceThenShift(#dest, #rules))
                            }
                        }
                        (None, Some((rules, _))) => quote!(TermAction::Reduce(#rules)),
                        (Some(shift), None) => {
                            let dest = target(shift);
                            if shift.fold == FoldAction::None {
                                quote!(TermAction::Shift(#dest))
                            } else {
                                let packed = shift.fold.to_packed();
                                let id = fold_ids
                                    .entry((shift.state, shift.push, packed))
                                    .or_insert_with(|| {
                                        let id = u16::try_from(folds.len())
                                            .expect("too many distinct folded shifts");
                                        folds.push(
                                            quote!((#dest, FoldAction::from_packed(#packed))),
                                        );
                                        id
                                    });
                                let id = *id;
                                quote!(TermAction::ShiftFold(#id.to_le_bytes()))
                            }
                        }
                        (None, None) => unreachable!(),
                    };
                    (key, action)
                })
                .collect();
            terms.push(row, width, sparse);
            gotos.push(
                state
                    .shift_goto_map_nonterm
                    .iter()
                    .map(|&(nt, shift)| (nt, target(shift)))
                    .collect(),
                nt_width,
                sparse,
            );
        }

        let terms = terms.emit(self.sparse_terminal_ranks());
        let gotos = gotos.emit(None);
        let module = &self.module_prefix;
        quote!({
            #[allow(unused_imports)]
            use #module::parser::table::{FlatActions, FoldAction, StaticRows, StaticRules, TermAction};
            FlatActions { terms: #terms, gotos: #gotos, folds: &[ #(#folds),* ] }
        })
    }
}
