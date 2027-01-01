//! State numbering and table layout selection (`DirectDense`, `DenseFlat`, `SparseFlat`).

use rusty_lr_core::TerminalSymbol;
use std::cell::LazyCell;
use std::fmt::Write;

use super::Grammar;
use super::ResolvedTableLayout;
use super::StateRow;
use super::TerminalClass;
use crate::parser::args::TableLayout;

/// The last rows contain repeated groups of ordinary, ignored shifts.
/// Each group of `width` states has one target per consecutive class.
#[derive(Clone, Copy, Debug)]
pub(super) struct ShiftBlock {
    pub first: usize,
    pub low: usize,
    pub width: usize,
}

impl Grammar {
    /// Find a family of scanner loops such as whitespace between tokens.
    /// Only inputs with enough repeated transitions justify another arm.
    pub(super) fn arrange_shift_block(&self, rows: &mut [StateRow]) -> Option<ShiftBlock> {
        use rusty_lr_core::TerminalSymbol::Terminal;
        use rusty_lr_core::parser::table::FoldAction;
        use std::collections::BTreeMap;
        if !self.is_u8
            || self.error_used
            || self.custom_location
            || !self.merges.is_empty()
            || rows.len() > 256
            || !self.lookahead_guards.is_empty()
            || super::input::is_integer_range(&self.location_typename)
            || self.optimization == crate::Optimization::Size
            || rows.iter().any(|row| {
                row.reduce_map.iter().any(|(term, rules)| {
                    rules.len() != 1 || row.shift_goto_map_term.iter().any(|(k, _)| k == term)
                })
            })
        {
            return None;
        }
        let mut groups = BTreeMap::<_, Vec<usize>>::new();
        for (q, row) in rows.iter().enumerate().skip(1) {
            let shifts = &row.shift_goto_map_term;
            let Some(&(Terminal(low), head)) = shifts.first() else {
                continue;
            };
            let width = shifts.len();
            // Visit a closed group only at the target for its first key.
            // Within it the destination depends solely on the input class.
            if head.state != q
                || !width.is_power_of_two()
                || width > 8
                || !row
                    .reduce_map
                    .iter()
                    .any(|(_, ids)| self.builder.rules[ids[0]].rule.rhs.is_empty())
            {
                continue;
            }
            if shifts.iter().enumerate().all(|(i, &(term, g))| {
                term == Terminal(low + i)
                    && !g.push
                    && g.fold == FoldAction::None
                    && g.state != 0
                    && rows[g.state].chain.is_none()
                    && rows[g.state].shift_goto_map_term == *shifts
                    && !shifts[..i].iter().any(|(_, prev)| prev.state == g.state)
            }) {
                groups
                    .entry((low, width))
                    .or_default()
                    .extend(shifts.iter().map(|(_, g)| g.state));
            }
        }
        let ((low, width), targets) = groups.into_iter().max_by_key(|(_, ids)| ids.len())?;
        if targets.len() < 8 {
            return None;
        }
        let first = rows.len() - targets.len();
        let mut order: Vec<_> = (0..rows.len()).collect();
        for (i, q) in targets.into_iter().enumerate() {
            let src = order.iter().position(|&id| id == q)?;
            order.swap(first + i, src);
        }
        renumber(rows, &order);
        let block = ShiftBlock { first, low, width };
        // Replay the exact formula used by the dispatcher on final IDs.
        for (id, row) in rows.iter().enumerate().skip(first) {
            assert_eq!(row.shift_goto_map_term.len(), width);
            for i in 0..width {
                let (term, shift) = row.shift_goto_map_term[i];
                assert_eq!(term, Terminal(low + i));
                assert_eq!(shift.state, id - (id - first) % width + i);
                assert!(!shift.push && shift.fold == FoldAction::None);
            }
        }
        Some(block)
    }
}

struct TableSizes {
    direct: usize,
    dense: usize,
    sparse: usize,
}

/// Renumber only after selecting a layout. All incoming edges, including
/// chain exits, must follow the same bijection. Fold tags are assigned
/// later from this final order. The compression witness checks the map.
pub(super) fn renumber(rows: &mut [StateRow], order: &[usize]) {
    assert_eq!(order.len(), rows.len());
    assert_eq!(order[0], 0);
    let mut image = vec![usize::MAX; rows.len()];
    for (dst, &src) in order.iter().enumerate() {
        assert_eq!(image[src], usize::MAX);
        image[src] = dst;
    }
    for row in rows.iter_mut() {
        for (_, target) in &mut row.shift_goto_map_term {
            target.state = image[target.state];
        }
        for (_, target) in &mut row.shift_goto_map_nonterm {
            target.state = image[target.state];
        }
        if let Some(chain) = &mut row.chain {
            chain.target = image[chain.target];
        }
    }
    for i in 1..rows.len() {
        while image[i] != i {
            let j = image[i];
            rows.swap(i, j);
            image.swap(i, j);
        }
    }
}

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
    /// static sparse rows. Conflicting actions share one position in the row.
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
        self.select_table_layout(None)
    }

    // Explain the same comparisons used for generation. Forced sparse layouts
    // skip the size calculation entirely unless the user asks for estimates.
    pub(super) fn select_table_layout(&self, report: Option<&mut String>) -> ResolvedTableLayout {
        self.select_layout_for(&self.states, report)
    }

    pub(super) fn select_layout_for(
        &self,
        states: &[StateRow],
        report: Option<&mut String>,
    ) -> ResolvedTableLayout {
        use ResolvedTableLayout::{DenseFlat, DirectDense, SparseFlat};

        let sizes = LazyCell::new(|| self.table_sizes(states));
        let select = |layout, reason: std::fmt::Arguments| {
            if let Some(out) = report {
                let TableSizes {
                    direct,
                    dense,
                    sparse,
                } = *sizes;
                writeln!(out, "Estimated lookup bytes    DirectDense {direct}, DenseFlat {dense}, SparseFlat {sparse}").unwrap();
                writeln!(out, "Selected layout           {layout:?} ({reason})").unwrap();
            }
            layout
        };
        let limit = match self.layout {
            TableLayout::Sparse => {
                return select(SparseFlat, format_args!("explicit --layout sparse"));
            }
            TableLayout::Auto if self.optimization == crate::Optimization::Size => {
                return select(SparseFlat, format_args!("size mode with automatic layout"));
            }
            TableLayout::Dense => usize::MAX,
            TableLayout::Auto => self.dense_limit,
        };

        // Keep direct indexing within a conservative L1d budget. Beyond
        // the small-table allowance, also bound padding relative to row spans.
        let TableSizes {
            direct,
            dense,
            sparse,
        } = *sizes;
        let small = 8_192.min(limit);
        let ceiling = 32_768.min(limit);
        if direct <= small {
            return select(DirectDense, format_args!("{direct} <= {small} bytes"));
        }
        if direct <= ceiling && direct <= dense.saturating_mul(2) {
            return select(
                DirectDense,
                format_args!("{direct} <= {ceiling} bytes and at most 2x DenseFlat"),
            );
        }
        let skipped = if direct > ceiling {
            format_args!("DirectDense exceeds {ceiling} bytes")
        } else {
            format_args!("DirectDense exceeds 2x DenseFlat")
        };
        if self.layout == TableLayout::Dense {
            return select(
                DenseFlat,
                format_args!("{skipped}, explicit --layout dense"),
            );
        }
        if dense <= limit {
            return select(
                DenseFlat,
                format_args!("{skipped}, {dense} <= {limit} bytes"),
            );
        }
        if sparse > 0 && (dense as f64 / sparse as f64) < 2.5 {
            select(
                DenseFlat,
                format_args!(
                    "{skipped}, DenseFlat exceeds {limit} bytes but is below 2.5x SparseFlat"
                ),
            )
        } else {
            select(
                SparseFlat,
                format_args!(
                    "{skipped}, DenseFlat exceeds {limit} bytes and is at least 2.5x SparseFlat"
                ),
            )
        }
    }

    // Compare the hot lookup arrays with host-independent estimates.
    // All layouts share state, chain, rule and folded-shift metadata.
    fn table_sizes(&self, states: &[StateRow]) -> TableSizes {
        let mut dense_action_slots = 0usize;
        let mut dense_goto_slots = 0usize;
        let mut sparse_action_entries = 0usize;
        let mut sparse_goto_entries = 0usize;
        let mut max_reduce_rules = 1usize;

        for state in states {
            for (_, rules) in &state.reduce_map {
                max_reduce_rules = max_reduce_rules.max(rules.len());
            }

            // DenseFlat stores one terminal action row built from the union of shift and reduce keys.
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
        let state_count = states.len();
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

        // Sparse keys are stored separately, so they add no padding
        // to the actions. Dense rows recover keys from their spans.
        let sparse_action_entry_bytes = dense_action_slot_bytes + 2;
        let sparse_goto_entry_bytes = dense_goto_slot_bytes + 2;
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

        let sparse = sparse_row_meta_bytes
            .saturating_add(sparse_action_entries.saturating_mul(sparse_action_entry_bytes))
            .saturating_add(sparse_goto_entries.saturating_mul(sparse_goto_entry_bytes));
        TableSizes {
            direct: direct_2d_hot_bytes,
            dense: dense_flat_hot_bytes,
            sparse,
        }
    }

    pub(super) fn lookup_bytes(&self, states: &[StateRow]) -> usize {
        let layout = self.select_layout_for(states, None);
        let sizes = self.table_sizes(states);
        let flat = match layout {
            ResolvedTableLayout::DirectDense => sizes.direct,
            ResolvedTableLayout::DenseFlat => sizes.dense,
            ResolvedTableLayout::SparseFlat => sizes.sparse,
        };
        self.packed_lookup_bytes(states, layout, flat)
    }
}
