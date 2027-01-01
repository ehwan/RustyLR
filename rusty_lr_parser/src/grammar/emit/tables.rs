//! Build the complete DFS rows at generation time. Packed interpreter cells
//! deliberately omit conflicts, so they cannot reconstruct these rows.

#[cfg(feature = "verification")]
pub(super) mod certificate;

use std::collections::BTreeMap;

use proc_macro2::{Literal, TokenStream};
use quote::quote;
use rusty_lr_core::parser::table::{FoldAction, IntermediateShift};

use crate::grammar::{Grammar, ResolvedTableLayout, StateRow};
use crate::parser::args::TableLayout;

enum Cell<'a> {
    Goto(IntermediateShift),
    Shift(IntermediateShift),
    ShiftFold(u16),
    Reduce(&'a [usize]),
    Conflict(IntermediateShift, &'a [usize], bool),
}

impl Cell<'_> {
    fn emit(self, cap: usize) -> TokenStream {
        match self {
            Self::Goto(shift) => target(shift),
            Self::Shift(shift) => {
                let dest = target(shift);
                quote!(TermAction::Shift(#dest))
            }
            Self::ShiftFold(id) => quote!(TermAction::ShiftFold(#id.to_le_bytes())),
            Self::Reduce(rules) => {
                let rules = reductions(rules, cap);
                quote!(TermAction::Reduce(#rules))
            }
            Self::Conflict(shift, rules, shift_first) => {
                let dest = target(shift);
                let rules = reductions(rules, cap);
                if shift_first {
                    quote!(TermAction::ShiftThenReduce(#dest, #rules))
                } else {
                    quote!(TermAction::ReduceThenShift(#dest, #rules))
                }
            }
        }
    }
}

#[derive(Default)]
struct Rows<'a> {
    spans: Vec<(usize, usize, usize)>,
    keys: Vec<usize>,
    cells: Vec<(usize, Cell<'a>)>,
    len: usize,
}

impl<'a> Rows<'a> {
    fn push(&mut self, row: BTreeMap<usize, Cell<'a>>, stride: usize, sparse: bool) {
        let start = self.len;
        let first = if stride != 0 || sparse {
            0
        } else {
            row.keys().next().copied().unwrap_or(0)
        };
        for (key, cell) in row {
            if sparse {
                self.keys.push(key);
            } else {
                self.len = start + key - first;
            }
            self.cells.push((self.len, cell));
            self.len += 1;
        }
        if stride != 0 {
            self.len = start + stride;
        } else {
            self.spans.push((start, first, self.len - start));
        }
    }

    fn emit(self, cap: usize, ranks: Option<(Vec<u16>, Vec<u8>)>) -> TokenStream {
        let Self {
            spans,
            keys,
            cells,
            len,
        } = self;
        let spans = spans.into_iter().map(|(start, first, len)| {
            let start = Literal::usize_unsuffixed(start);
            let first = Literal::usize_unsuffixed(first);
            let len = Literal::usize_unsuffixed(len);
            quote!((#start, #first, #len))
        });
        let keys = keys.into_iter().map(Literal::usize_unsuffixed);
        let cells = cells.into_iter().map(|(i, cell)| (i, cell.emit(cap)));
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

pub(super) struct TablePlan {
    pub width: usize,
    pub nt_width: usize,
    pub term_shifts: usize,
    pub nonterm_shifts: usize,
    pub fold_words: usize,
    pub reduction_words: usize,
    pub max_reduce_rules: usize,
    pub has_conflicts: bool,
    pub packed: PackedTables,
}

pub(super) enum PackedTables {
    Disabled(&'static str),
    Separate(&'static str),
    Shared,
}

impl Grammar {
    // Decide before serialization so --analyze can explain the exact same
    // tables without constructing a token stream.
    pub(super) fn table_plan(&self) -> TablePlan {
        self.plan_for(&self.states, self.resolved_layout)
    }

    pub(in crate::grammar) fn packed_lookup_bytes(
        &self,
        states: &[StateRow],
        layout: ResolvedTableLayout,
        flat: usize,
    ) -> usize {
        let plan = self.plan_for(states, layout);
        let packed = states.len() * (4 * plan.width + 2 * plan.nt_width);
        match plan.packed {
            PackedTables::Shared => packed,
            PackedTables::Separate(_) => packed + flat,
            PackedTables::Disabled(_) => flat,
        }
    }

    pub(super) fn plan_for(&self, states: &[StateRow], layout: ResolvedTableLayout) -> TablePlan {
        let mut max_reduce_rules = 1;
        let mut has_conflicts = false;
        let mut lossless_gotos = true;
        let mut fold_words = 0;
        let mut term_shifts = 0;
        let mut nonterm_shifts = 0;
        let mut reduction_words = 0;
        for state in states {
            term_shifts += state.shift_goto_map_term.len();
            nonterm_shifts += state.shift_goto_map_nonterm.len();
            // Each folded shift stores its offset and its packed fold.
            fold_words += 2 * state
                .shift_goto_map_term
                .iter()
                .filter(|(_, target)| target.fold != FoldAction::None)
                .count();
            // A non-pushing goto zero is indistinguishable from a miss.
            lossless_gotos &= state
                .shift_goto_map_nonterm
                .iter()
                .all(|(_, target)| target.push || target.state != 0);
            for (term, rules) in &state.reduce_map {
                // A reduction stores its terminal, count and rule IDs.
                reduction_words += 2 + rules.len();
                max_reduce_rules = max_reduce_rules.max(rules.len());
                if !has_conflicts {
                    has_conflicts = rules.len() > 1
                        || state
                            .shift_goto_map_term
                            .binary_search_by_key(term, |(key, _)| *key)
                            .is_ok();
                }
            }
        }

        // Limit both static storage and const evaluation work. A shift uses
        // 15 bits for its state and 15 for the fold tag. A reduction uses
        // 9 for length, 10 for LHS and 12 for its production index.
        let num_states = states.len();
        let width = self.terminal_classes.len() + 2 + self.start_rule_names.len();
        let nt_width = self.nonterminals.len();
        use PackedTables::{Disabled, Separate, Shared};
        let packed = if !self.optimize {
            Disabled("optimization disabled")
        } else if self.optimization == crate::Optimization::Size {
            Disabled("size mode")
        } else if !self.merges.is_empty() {
            Disabled("%merge")
        } else if num_states > 1 << 15 {
            Disabled("more than 32768 states")
        } else if fold_words >= 1 << 15 {
            Disabled("fold offsets exceed 15 bits")
        } else if self.builder.rules.len() > 1 << 12 {
            Disabled("more than 4096 productions")
        } else if nt_width > 1 << 10 {
            Disabled("more than 1024 nonterminals")
        } else if self
            .builder
            .rules
            .iter()
            .any(|r| r.rule.rhs.len() >= 1 << 9)
        {
            Disabled("production length exceeds 9 bits")
        } else if num_states.saturating_mul(width + nt_width) > 262_144 {
            Disabled("more than 262144 action and goto cells")
        } else if num_states + term_shifts + nonterm_shifts + reduction_words / 3 > 65_536 {
            Disabled("const evaluation budget exceeded")
        } else if has_conflicts && self.error_used {
            Disabled("conflicting actions with error recovery")
        } else if has_conflicts && num_states > 256 {
            Disabled("conflicting actions with more than 256 states")
        } else if has_conflicts {
            // A zero in DIRECT can be a conflict or a miss. Only share this
            // representation when it is lossless.
            Separate("conflicting actions")
        } else if self.error_used {
            Separate("error recovery")
        } else if !lossless_gotos {
            Separate("goto zero would be lost")
        } else if self.layout != TableLayout::Auto && layout != ResolvedTableLayout::DirectDense {
            Separate("explicit layout")
        } else {
            Shared
        };

        TablePlan {
            width,
            nt_width,
            term_shifts,
            nonterm_shifts,
            fold_words,
            reduction_words,
            max_reduce_rules,
            has_conflicts,
            packed,
        }
    }

    pub(super) fn emit_flat_actions(
        &self,
        cap: usize,
        width: usize,
        nt_width: usize,
        #[cfg(feature = "verification")] evidence: Option<&mut serde_json::Value>,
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
                    Some((rules.as_slice(), shift_first));
            }
            let row = row
                .into_iter()
                .map(|(key, (shift, reduce))| {
                    let action = match (shift, reduce) {
                        (Some(shift), Some((rules, shift_first))) => {
                            assert_eq!(shift.fold, FoldAction::None);
                            Cell::Conflict(shift, rules, shift_first)
                        }
                        (None, Some((rules, _))) => Cell::Reduce(rules),
                        (Some(shift), None) => {
                            if shift.fold == FoldAction::None {
                                Cell::Shift(shift)
                            } else {
                                let packed = shift.fold.to_packed();
                                let id = fold_ids
                                    .entry((shift.state, shift.push, packed))
                                    .or_insert_with(|| {
                                        let id = u16::try_from(folds.len())
                                            .expect("too many distinct folded shifts");
                                        folds.push((shift, packed));
                                        id
                                    });
                                Cell::ShiftFold(*id)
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
                    .map(|&(nt, shift)| (nt, Cell::Goto(shift)))
                    .collect(),
                nt_width,
                sparse,
            );
        }

        let ranks = self.sparse_terminal_ranks();
        #[cfg(feature = "verification")]
        if let Some(evidence) = evidence {
            *evidence = serde_json::json!({
                "stride": width, "ntStride": nt_width, "sparse": sparse, "cap": cap,
                "terms": terms.snapshot(), "gotos": gotos.snapshot(),
                "ranked": ranks.is_some(), "ranks": ranks,
                "folds": folds.iter().map(|(s, packed)| (s.state, s.push as usize, *packed as usize)).collect::<Vec<_>>(),
            });
        }
        let terms = terms.emit(cap, ranks);
        let gotos = gotos.emit(cap, None);
        let folds = folds.into_iter().map(|(shift, packed)| {
            let dest = target(shift);
            quote!((#dest, FoldAction::from_packed(#packed)))
        });
        let module = &self.module_prefix;
        quote!({
            #[allow(unused_imports)]
            use #module::parser::table::{FlatActions, FoldAction, StaticRows, StaticRules, TermAction};
            FlatActions { terms: #terms, gotos: #gotos, folds: &[ #(#folds),* ] }
        })
    }
}
