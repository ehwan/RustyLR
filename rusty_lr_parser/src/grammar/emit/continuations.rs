//! Pack goto transitions together with the next action on the same token.
//! No table miss is possible for the LHS of a viable reduction.

use std::cmp::Reverse;
use std::collections::BTreeSet;

use proc_macro2::TokenStream;
use quote::quote;

use super::tables::PackedTables;
use crate::grammar::{Grammar, StateRow};

pub(super) fn place_columns(
    states: &[StateRow],
    nonterms: usize,
    width: usize,
    wide: bool,
) -> Option<(Vec<u16>, Vec<usize>, usize)> {
    let mut columns = vec![Vec::new(); nonterms];
    for (base, state) in states.iter().enumerate() {
        for &(lhs, target) in &state.shift_goto_map_nonterm {
            columns[lhs].push((base, target));
        }
    }
    let mut order: Vec<_> = (0..columns.len()).collect();
    order.sort_by_key(|&i| std::cmp::Reverse(columns[i].len()));
    let mut offsets = vec![0u16; columns.len()];
    // Encode the displacement in the ten LHS bits of the batch
    // action. Leave the ordinary actions intact for EOF and recovery.
    let mut rows = vec![None; if wide { 1024 } else { (8192 / width).min(1024) }];
    // Different columns may share a slot only when the destination
    // and its value liveness agree. XOR keeps every wide slot below
    // 1024 even for high-numbered predecessor states.
    let mut targets = vec![None; rows.len()];
    let row = |offset: usize, base: usize| if wide { offset ^ base } else { offset + base };
    for lhs in order {
        let cells = &columns[lhs];
        if cells.is_empty() {
            continue;
        }
        let Some(offset) = (0..rows.len().min(1024)).find(|&offset| {
            cells.iter().all(|&(base, target)| {
                matches!(rows.get(row(offset, base)), Some(None))
                    || (wide && targets[row(offset, base)] == Some(target))
            })
        }) else {
            return None;
        };
        offsets[lhs] = offset as u16;
        for &(base, target) in cells {
            targets[row(offset, base)] = Some(target);
            rows[row(offset, base)] = Some(base * columns.len() + lhs);
        }
    }
    let Some(last) = rows.iter().rposition(Option::is_some) else {
        return None;
    };
    let count = (last + 1) * width;
    if count > 131072 {
        return None;
    }
    let sources = rows[..=last].iter().map(|x| x.unwrap_or(0)).collect();
    Some((offsets, sources, count))
}

/// For each (LHS, lookahead) used in a reduction, store only viable
/// predecessors. The displacement is part of the batch action, so the
/// hot loop needs just one addition and one load to continue reducing.
#[derive(Debug, Clone)]
pub(in crate::grammar) struct ClassPlan {
    pub(super) goto_rows: usize,
    pub(super) count: usize,
    // Sorted by lhs * width + terminal, then unique by construction.
    offsets: Vec<(usize, u32)>,
}

impl Grammar {
    pub(in crate::grammar) fn arrange_continuations(
        &self,
        rows: &mut [StateRow],
    ) -> Option<ClassPlan> {
        let width = self.terminal_classes.len() + 2 + self.start_rule_names.len();
        let nonterms = self.nonterminals.len();
        if !(257..=1024).contains(&rows.len())
            || width > 128
            || nonterms > 128
            || self.custom_location
            || self.error_used
            || !self.merges.is_empty()
            || self.builder.rules.len() > 256
            || self.builder.rules.iter().any(|r| r.rule.rhs.len() >= 64)
            || !self.lookahead_guards.is_empty()
        {
            return None;
        }
        let plan = self.plan_for(rows, self.select_layout_for(rows, None));
        if plan.has_conflicts || matches!(plan.packed, PackedTables::Disabled(_)) {
            return None;
        }
        // Only replace an existing fused table. An unsuccessful search
        // leaves both the row numbering and the original encoding intact.
        let (_, _, old_count) = place_columns(rows, nonterms, width, true)?;
        let mut groups = BTreeSet::new();
        let mut origins = vec![0usize; nonterms];
        for row in rows.iter() {
            for (term, ids) in &row.reduce_map {
                let lhs = self.builder.rules[ids[0]].rule.lhs;
                groups.insert((lhs, self.terminal_index(*term)));
            }
            for &(lhs, _) in &row.shift_goto_map_nonterm {
                origins[lhs] += 1;
            }
        }
        // Place the bases of expensive columns next to each other. Pin
        // the root and put states without gotos last so their empty rows
        // can be omitted. Preserve order among equally ranked states.
        let mut cost = vec![0usize; nonterms];
        for &(lhs, _) in &groups {
            cost[lhs] += origins[lhs];
        }
        let mut order: Vec<_> = (0..rows.len()).collect();
        order[1..].sort_by_cached_key(|&i| {
            let mut rank: Vec<_> = rows[i]
                .shift_goto_map_nonterm
                .iter()
                .map(|&(lhs, _)| (Reverse(cost[lhs]), lhs))
                .collect();
            rank.sort_unstable();
            (rank.is_empty(), rank)
        });
        let mut columns = vec![Vec::new(); nonterms];
        let mut goto_rows = 0;
        for (base, &src) in order.iter().enumerate() {
            for &(lhs, target) in &rows[src].shift_goto_map_nonterm {
                let word = target.state as u32 | (u32::from(target.push) << 15);
                if word == 0 {
                    return None;
                }
                columns[lhs].push((base, word));
                goto_rows = base + 1;
            }
        }
        let (offsets, count) =
            place_classes(&columns, groups.into_iter().collect(), width, 40_000_000)?;
        if 8 * count + 2 * nonterms * goto_rows >= 8 * old_count + 2 * nonterms * rows.len() {
            return None;
        }
        super::super::layout::renumber(rows, &order);
        Some(ClassPlan {
            goto_rows,
            count,
            offsets,
        })
    }
}

fn place_classes(
    columns: &[Vec<(usize, u32)>],
    mut groups: Vec<(usize, usize)>,
    width: usize,
    mut budget: usize,
) -> Option<(Vec<(usize, u32)>, usize)> {
    // Place denser columns first. Equal words include the lookahead,
    // target and push bit. Collisions on any other pair are forbidden.
    groups.sort_unstable_by_key(|&(lhs, k)| (Reverse(columns[lhs].len()), k, lhs));
    let mut slots = vec![0u32; 1 << 17];
    let mut offsets = Vec::with_capacity(groups.len());
    let mut count = 0;
    for (lhs, k) in groups {
        let column = &columns[lhs];
        let limit = slots.len() - column.last()?.0;
        let mut chosen = None;
        'search: for d in 0..limit {
            for &(base, target) in column {
                budget = budget.checked_sub(1)?;
                let prev = slots[base + d];
                if prev != 0 && prev != ((k as u32) << 16 | target) {
                    continue 'search;
                }
            }
            chosen = Some(d);
            break;
        }
        let d = chosen?;
        offsets.push((lhs * width + k, d as u32));
        for &(base, target) in column {
            slots[base + d] = (k as u32) << 16 | target;
            count = count.max(base + d + 1);
        }
    }
    if count == 0 {
        return None;
    }
    offsets.sort_unstable();
    // Replay every possible predecessor, including callers that the
    // grammar cannot reach below a particular RHS. Never sample cells.
    for &(key, d) in &offsets {
        for &(base, target) in &columns[key / width] {
            if slots.get(base + d as usize) != Some(&(((key % width) as u32) << 16 | target)) {
                return None;
            }
        }
    }
    Some((offsets, count))
}

impl ClassPlan {
    pub(super) fn declare_recipe(&self) -> TokenStream {
        let recipe = self.offsets.iter().map(|&(key, d)| {
            let key = proc_macro2::Literal::usize_unsuffixed(key);
            let d = proc_macro2::Literal::u32_unsuffixed(d);
            quote!((#key,#d))
        });
        quote! { const __CLASS_OFFSETS: &'static [(usize,u32)] = &[#(#recipe),*]; }
    }

    pub(super) fn emit(
        &self,
        grammar: &Grammar,
        width: usize,
        #[cfg(feature = "verification")] evidence: Option<&mut serde_json::Value>,
    ) -> TokenStream {
        let module = &grammar.module_prefix;
        let count = self.count;
        let actions = grammar.states.len() * width;
        let entries = grammar.nonterminals.len() * width;
        #[cfg(feature = "verification")]
        if let Some(evidence) = evidence {
            *evidence = serde_json::json!({
                "sources": [], "offsets": [], "wide": true, "count": count,
                "byClass": [self.goto_rows, self.offsets]
            });
        }
        quote! {
            const CLASS_CONTINUATIONS:bool = true;
            #[allow(long_running_const_eval)]
            const BATCH_ACTIONS:&'static [u32] = {
                static CELLS:[u32;#actions] = <Parser as #module::parser::Parser>::DIRECT.unwrap()
                    .class_actions::<#actions,#entries>(Parser::__CLASS_OFFSETS);
                &CELLS
            };
            #[allow(long_running_const_eval)]
            const CONTINUATIONS:&'static [u64] = {
                static NEXT:[u64;#count] = <Parser as #module::parser::Parser>::DIRECT.unwrap()
                    .class_pairs::<#count>(Parser::__CLASS_OFFSETS, <Parser as #module::parser::Parser>::BATCH_ACTIONS);
                &NEXT
            };
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn placement_checks_labels_and_push_bits_and_stops_on_budget() {
        let columns = vec![vec![(0, 1)], vec![(0, 1)], vec![(0, 0x8001)]];
        let groups = vec![(0, 0), (0, 1), (1, 0), (2, 0)];
        assert!(place_classes(&columns, groups.clone(), 2, 1).is_none());
        assert!(place_classes(&[vec![]], vec![(0, 0)], 2, 100).is_none());
        let (offsets, count) = place_classes(&columns, groups, 2, 100).unwrap();
        assert_eq!(count, 3);
        assert_eq!(offsets, [(0, 0), (1, 2), (2, 0), (4, 1)]);
    }
}
