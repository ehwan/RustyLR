//! Three-tier runtime table layout selection (`DirectDense`, `DenseFlat`, `SparseFlat`).

use rusty_lr_core::TerminalSymbol;

use super::Grammar;
use super::ResolvedTableLayout;
use super::TerminalClass;
use crate::parser::args::TableLayout;

impl Grammar {
    // Match the discriminants of the generated TerminalClasses enum.
    pub(super) fn terminal_index(&self, term: TerminalSymbol<TerminalClass>) -> usize {
        let count = self.terminal_classes.len();
        match term {
            TerminalSymbol::Terminal(t) => t,
            TerminalSymbol::Error => count,
            TerminalSymbol::Eof => count + 1,
            TerminalSymbol::VirtualStart(i) => count + 2 + i as usize,
        }
    }

    /// Index the union of shift and reduce keys in the same order as the
    /// sparse decoder. Conflicting actions share one position in the row.
    pub(super) fn sparse_terminal_ranks(&self) -> Option<(Vec<u16>, Vec<u8>)> {
        let width = self.terminal_classes.len() + 2 + self.start_rule_names.len();
        if self.resolved_layout != ResolvedTableLayout::SparseFlat || width > u8::MAX as usize {
            return None;
        }

        let mut shapes = rusty_lr_core::hash::HashMap::default();
        let mut ranks = Vec::new();
        let mut offsets = Vec::with_capacity(self.states.len());
        let mut row = vec![u8::MAX; width];
        let mut entries = 0;
        for state in &self.states {
            row.fill(u8::MAX);
            for term in state
                .shift_goto_map_term
                .iter()
                .map(|(t, _)| t)
                .chain(state.reduce_map.iter().map(|(t, _)| t))
            {
                row[self.terminal_index(*term)] = 0;
            }
            let mut rank = 0;
            for slot in &mut row {
                if *slot != u8::MAX {
                    *slot = rank;
                    rank += 1;
                }
            }
            entries += rank as usize;
            let offset = if let Some(&offset) = shapes.get(&row) {
                offset
            } else {
                // Bound the payload even when every row has a different shape.
                if ranks.len() + width > u16::MAX as usize {
                    return None;
                }
                let offset = ranks.len() as u16;
                ranks.extend_from_slice(&row);
                shapes.insert(row.clone(), offset);
                offset
            };
            offsets.push(offset);
        }

        // Keep sparse storage economical. Budget at most one extra u16
        // per occupied action cell for both arrays combined.
        (ranks.len() + offsets.len() * 2 <= entries * 2).then_some((offsets, ranks))
    }

    pub(super) fn resolve_table_layout(&self) -> ResolvedTableLayout {
        if self.layout == TableLayout::Auto && self.optimization == crate::Optimization::Size {
            return ResolvedTableLayout::SparseFlat;
        }
        // Resolve runtime table layout across three tiers using host-independent size estimates.
        // Tier 1 vs Tier 2 compares only the hot lookup arrays (`term_actions`, `nonterm_goto`,
        // and `DenseRowMeta`) because cold metadata (`term_keys`, `nonterm_keys`, `rules`, folds,
        // chains) is identical between `DirectDenseTables` and `DenseFlatTables`:
        // - Tier 1 (`DirectDenseTables`): 2D flat arrays indexed by `state * STRIDE + symbol` with
        //   compile-time constant strides (1 load, 0 extra metadata/span branches). Selected when
        //   the hot 2D lookup arrays fit within the conservative cross-machine L1d ceiling (32 KiB,
        //   matching the smallest modern desktop/server/mobile L1d) and do not bloat more than 2x
        //   over row-local span-compressed `DenseFlatTables` (or unconditionally under 8 KiB).
        // - Tier 2 (`DenseFlatTables`): Row-local span-compressed dense arrays (`min..=max`) for
        //   medium dense grammars above the 2D ceiling or bloat cap (selected in `Auto` when
        //   `total_dense_size <= dense_limit` or the dense/sparse ratio is below 2.5x).
        // - Tier 3 (`SparseFlatTables`): Sorted per-row sparse slices with compact `#[repr(u8/u16)]`
        //   symbol keys for large sparse grammars.
        const DIRECT_DENSE_UNCONDITIONAL_LIMIT: usize = 8_192;
        const DIRECT_DENSE_CACHE_CEILING: usize = 32_768;

        match self.layout {
            TableLayout::Sparse => ResolvedTableLayout::SparseFlat,
            TableLayout::Dense | TableLayout::Auto => {
                let mut dense_action_slots = 0usize;
                let mut dense_goto_slots = 0usize;
                let mut sparse_action_entries = 0usize;
                let mut sparse_goto_entries = 0usize;
                let mut shift_key_entries = 0usize;
                let mut max_reduce_rules = 1usize;

                for state in &self.states {
                    for (_, rules) in &state.reduce_map {
                        max_reduce_rules = max_reduce_rules.max(rules.len());
                    }

                    // DenseFlatTables stores one terminal action row built from the union of shift and reduce keys.
                    // Count that union rather than charging shifts and reduces as independent tables.
                    let mut shift_terms = state
                        .shift_goto_map_term
                        .iter()
                        .map(|(term, _)| self.terminal_index(*term));
                    let mut reduce_terms = state
                        .reduce_map
                        .iter()
                        .map(|(term, _)| self.terminal_index(*term));
                    let first_shift = shift_terms.next();
                    let first_reduce = reduce_terms.next();
                    let term_min = first_shift.into_iter().chain(first_reduce).min();
                    let term_max = state
                        .shift_goto_map_term
                        .last()
                        .map(|(term, _)| self.terminal_index(*term))
                        .into_iter()
                        .chain(
                            state
                                .reduce_map
                                .last()
                                .map(|(term, _)| self.terminal_index(*term)),
                        )
                        .max();
                    dense_action_slots += match (term_min, term_max) {
                        (Some(min), Some(max)) => max - min + 1,
                        _ => 0,
                    };

                    let mut shift_iter = state
                        .shift_goto_map_term
                        .iter()
                        .map(|(term, _)| self.terminal_index(*term));
                    let mut reduce_iter = state
                        .reduce_map
                        .iter()
                        .map(|(term, _)| self.terminal_index(*term));
                    let mut shift_next = shift_iter.next();
                    let mut reduce_next = reduce_iter.next();
                    while shift_next.is_some() || reduce_next.is_some() {
                        match (shift_next, reduce_next) {
                            (Some(shift), Some(reduce)) if shift == reduce => {
                                sparse_action_entries += 1;
                                shift_next = shift_iter.next();
                                reduce_next = reduce_iter.next();
                            }
                            (Some(shift), Some(reduce)) if shift < reduce => {
                                sparse_action_entries += 1;
                                shift_next = shift_iter.next();
                            }
                            (Some(_), Some(_)) => {
                                sparse_action_entries += 1;
                                reduce_next = reduce_iter.next();
                            }
                            (Some(_), None) => {
                                sparse_action_entries += 1;
                                shift_next = shift_iter.next();
                            }
                            (None, Some(_)) => {
                                sparse_action_entries += 1;
                                reduce_next = reduce_iter.next();
                            }
                            (None, None) => unreachable!(),
                        }
                    }

                    // DenseFlatTables and DirectDenseTables keep shift-capable terminal keys for expected-token reporting.
                    shift_key_entries += state.shift_goto_map_term.len();

                    // Non-terminal transitions
                    let nonterm_span = if !state.shift_goto_map_nonterm.is_empty() {
                        let min = state.shift_goto_map_nonterm.first().unwrap().0;
                        let max = state.shift_goto_map_nonterm.last().unwrap().0;
                        max - min + 1
                    } else {
                        0
                    };
                    let nonterm_count = state.shift_goto_map_nonterm.len();
                    dense_goto_slots += nonterm_span;
                    sparse_goto_entries += nonterm_count;
                }

                let align_up = |size: usize, align: usize| -> usize {
                    let rem = size % align;
                    if rem == 0 { size } else { size + (align - rem) }
                };
                let index_bytes = |count: usize| -> usize {
                    if count <= u8::MAX as usize {
                        1
                    } else if count <= u16::MAX as usize {
                        2
                    } else if count <= u32::MAX as usize {
                        4
                    } else {
                        8
                    }
                };
                let compact_repr_bytes = |variants: usize| -> usize {
                    if variants <= (u8::MAX as usize) + 1 {
                        1
                    } else if variants <= (u16::MAX as usize) + 1 {
                        2
                    } else if variants <= (u32::MAX as usize) + 1 {
                        4
                    } else {
                        8
                    }
                };

                let state_count = self.states.len();
                let term_stride = self.terminal_classes.len() + 2 + self.start_rule_names.len();
                let nonterm_stride = self.nonterminals.len();

                let state_index_bytes = index_bytes(state_count);
                let rule_index_bytes = index_bytes(self.builder.rules.len());
                let shift_target_bytes = state_index_bytes * 2;
                let (rule_container_bytes, rule_container_align) = if max_reduce_rules > 1 {
                    let align = rule_index_bytes.max(4);
                    (
                        align_up(
                            rule_index_bytes
                                .saturating_mul(max_reduce_rules)
                                .saturating_add(4),
                            align,
                        ),
                        align,
                    )
                } else {
                    (rule_index_bytes, rule_index_bytes)
                };
                let dense_action_align = state_index_bytes.max(rule_container_align).max(2);
                let dense_action_slot_bytes = align_up(
                    shift_target_bytes
                        .saturating_add(rule_container_bytes)
                        .saturating_add(1),
                    dense_action_align,
                );
                let dense_goto_slot_bytes = state_index_bytes * 2;

                let sparse_term_key_bytes = compact_repr_bytes(term_stride);
                let sparse_nonterm_key_bytes = compact_repr_bytes(nonterm_stride);
                let sparse_action_entry_bytes = align_up(
                    sparse_term_key_bytes.saturating_add(dense_action_slot_bytes),
                    dense_action_align.max(sparse_term_key_bytes),
                );
                let sparse_goto_entry_bytes = align_up(
                    sparse_nonterm_key_bytes.saturating_add(dense_goto_slot_bytes),
                    state_index_bytes.max(sparse_nonterm_key_bytes),
                );

                // Fixed 64-bit baseline for cold metadata/key tables so layout selection is
                // deterministic across host architectures (e.g., x86-64 vs wasm32).
                const COLD_USIZE_BYTES: usize = 8;
                let dense_row_meta_bytes = state_count.saturating_mul(16); // term + nonterm DenseRowMeta
                let sparse_row_meta_bytes = state_count.saturating_mul(16); // term + nonterm SparseRowMeta

                let direct_2d_hot_bytes = state_count.saturating_mul(
                    term_stride
                        .saturating_mul(dense_action_slot_bytes)
                        .saturating_add(nonterm_stride.saturating_mul(dense_goto_slot_bytes)),
                );
                let dense_flat_hot_bytes = dense_row_meta_bytes
                    .saturating_add(dense_action_slots.saturating_mul(dense_action_slot_bytes))
                    .saturating_add(dense_goto_slots.saturating_mul(dense_goto_slot_bytes));

                let direct_unconditional = match self.layout {
                    TableLayout::Dense => DIRECT_DENSE_UNCONDITIONAL_LIMIT,
                    TableLayout::Auto => DIRECT_DENSE_UNCONDITIONAL_LIMIT.min(self.dense_limit),
                    TableLayout::Sparse => unreachable!(),
                };
                let direct_ceiling = match self.layout {
                    TableLayout::Dense => DIRECT_DENSE_CACHE_CEILING,
                    TableLayout::Auto => DIRECT_DENSE_CACHE_CEILING.min(self.dense_limit),
                    TableLayout::Sparse => unreachable!(),
                };
                let use_direct_dense = direct_2d_hot_bytes <= direct_unconditional
                    || (direct_2d_hot_bytes <= direct_ceiling
                        && direct_2d_hot_bytes <= dense_flat_hot_bytes.saturating_mul(2));

                if use_direct_dense {
                    ResolvedTableLayout::DirectDense
                } else if matches!(self.layout, TableLayout::Dense) {
                    ResolvedTableLayout::DenseFlat
                } else {
                    let cold_dense_keys_bytes = (state_count.saturating_add(1))
                        .saturating_mul(COLD_USIZE_BYTES * 2)
                        .saturating_add(
                            shift_key_entries
                                .saturating_add(sparse_goto_entries)
                                .saturating_mul(COLD_USIZE_BYTES),
                        );
                    let total_dense_size =
                        dense_flat_hot_bytes.saturating_add(cold_dense_keys_bytes);
                    let total_sparse_size = sparse_row_meta_bytes
                        .saturating_add(
                            sparse_action_entries.saturating_mul(sparse_action_entry_bytes),
                        )
                        .saturating_add(
                            sparse_goto_entries.saturating_mul(sparse_goto_entry_bytes),
                        );

                    if total_dense_size <= self.dense_limit
                        || (total_sparse_size > 0
                            && (total_dense_size as f64 / total_sparse_size as f64) < 2.5)
                    {
                        ResolvedTableLayout::DenseFlat
                    } else {
                        ResolvedTableLayout::SparseFlat
                    }
                }
            }
        }
    }
}
