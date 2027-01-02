//! Human-readable explanations from the final automaton and code generation decisions.

use super::{Grammar, list, tables::PackedTables};
use crate::TableLayout;
use rusty_lr_core::parser::nonterminal::NonTerminalType::{PlusLeft, PlusRight};
use std::fmt::Write;

impl Grammar {
    /// Inspect the list folds selected after [building the grammar](Self::build_grammar).
    /// This reads the same rules and packing decisions used to generate code.
    /// It does not emit Rust or run user actions. A terminal fold is instead
    /// encoded on its shift in the final automaton.
    pub fn list_fold_plan(&self) -> crate::grammar::ListFoldPlan {
        use rusty_lr_core::parser::table::FoldAction;
        let tables = self.table_plan();
        let mut rules = Vec::with_capacity(self.builder.rules.len());
        for (lhs, nt) in self.nonterminals.iter().enumerate() {
            for rule in &nt.rules {
                let action = if rule.is_used {
                    self.planned_list_fold(lhs, rule, rules.len())
                } else {
                    None
                };
                rules.push(action.unwrap_or(FoldAction::None));
            }
        }
        crate::grammar::ListFoldPlan {
            rules,
            direct: !matches!(tables.packed, PackedTables::Disabled(_)),
            has_conflicts: tables.has_conflicts,
            has_merges: !self.merges.is_empty(),
            default_location: !self.custom_location
                && !crate::grammar::input::is_integer_range(&self.location_typename),
        }
    }

    /// Explain state sharing, layout selection, packed tables and repetition optimizations
    /// after [building the grammar](Self::build_grammar), without emitting Rust.
    /// Byte estimates cover lookup arrays only. A list reduction's eligibility
    /// for folding does not guarantee that every parse can use the fold.
    pub fn explain_optimization(&self) -> String {
        let mut out = String::new();
        writeln!(out, "Optimization level        {:?}", self.optimization).unwrap();
        match self.layout {
            TableLayout::Auto if self.optimization == crate::Optimization::Size => writeln!(
                out,
                "Requested layout          auto (--dense-limit ignored in size mode)"
            ),
            TableLayout::Auto => writeln!(
                out,
                "Requested layout          auto (--dense-limit {} bytes)",
                self.dense_limit
            ),
            TableLayout::Dense => writeln!(
                out,
                "Requested layout          explicit --layout dense (--dense-limit ignored)"
            ),
            TableLayout::Sparse => writeln!(
                out,
                "Requested layout          explicit --layout sparse (--dense-limit ignored)"
            ),
        }
        .unwrap();
        let layout = self.select_table_layout(Some(&mut out));
        debug_assert_eq!(layout, self.resolved_layout);
        let plan = self.table_plan();
        write!(out, "Generated actions         ").unwrap();
        match plan.packed {
            PackedTables::Shared => writeln!(
                out,
                "shared packed direct tables (lossless, no conflicts or recovery)"
            ),
            PackedTables::Separate(why) => {
                writeln!(out, "{layout:?} plus separate packed direct tables ({why})")
            }
            PackedTables::Disabled(why) => {
                writeln!(out, "{layout:?} without packed tables ({why})")
            }
        }
        .unwrap();
        if !matches!(plan.packed, PackedTables::Disabled(_)) {
            // DIRECT stores u32 actions and u16 gotos, independent of the
            // index widths used by the alternative flat layouts.
            let stored = self
                .class_continuations
                .as_ref()
                .map_or(self.states.len(), |p| p.goto_rows);
            let counted = self.counted_plan();
            let bytes = match &counted {
                Some(c) => c.count * (4 * plan.width + 2 * plan.nt_width),
                None => self.states.len() * 4 * plan.width + stored * 2 * plan.nt_width,
            };
            writeln!(out, "Packed lookup bytes       {bytes} (actions and gotos)").unwrap();
            if let Some(counted) = counted {
                writeln!(
                    out,
                    "Counted repetition        {} -> {} rows",
                    self.states.len(),
                    counted.count
                )
                .unwrap();
            }
        }

        if self.lookahead_savings != 0 {
            writeln!(
                out,
                "Checked lookahead merge   {} -> {} states after chain compression ({} terminal cells under existing planning)",
                self.states.len() + self.lookahead_savings,
                self.states.len(),
                self.lookahead_guards.len()
            )
            .unwrap();
        }
        if let Some(block) = self.shift_block {
            writeln!(
                out,
                "Repeated scanner shifts   {} states, {} classes starting at {}",
                self.states.len() - block.first,
                block.width,
                block.low
            )
            .unwrap();
        }
        if let Some(classes) = &self.class_continuations {
            let bytes = self.states.len() * 4 * plan.width + classes.count * 8;
            writeln!(
                out,
                "Class continuations       {} slots, {} stored goto rows, {bytes} bytes for batch actions and continuations",
                classes.count, classes.goto_rows
            )
            .unwrap();
        }
        let mut shifts = vec![0usize; self.nonterminals.len()];
        let mut chains = 0;
        for state in &self.states {
            chains += usize::from(state.chain.is_some());
            for (_, target) in &state.shift_goto_map_term {
                if let Some(rule) = target.fold.rule() {
                    shifts[self.builder.rules[rule as usize].rule.lhs] += 1;
                }
            }
        }
        writeln!(
            out,
            "Final automaton           {} states, {chains} shift chains, {} folded shifts",
            self.states.len(),
            shifts.iter().sum::<usize>()
        )
        .unwrap();
        self.explain_repetitions(&mut out, &shifts);
        out
    }

    fn explain_repetitions(&self, out: &mut String, shifts: &[usize]) {
        let mut skipped = vec![None; self.nonterminals.len()];
        let lists = list::Lists::analyze(self, |lhs, why| skipped[lhs] = Some(why));

        // Report each recursive core once. Several optional or lazy exits
        // can share the same representation and the same reductions.
        let mut rule_index = 0;
        let mut header = false;
        for (lhs, nt) in self.nonterminals.iter().enumerate() {
            let first = rule_index;
            rule_index += nt.rules.len();
            let recursion = match nt.nonterm_type {
                Some(PlusLeft) => "left",
                Some(PlusRight) => "right",
                _ => continue,
            };
            if !header {
                writeln!(out, "Repetitions").unwrap();
                if !self.optimize {
                    writeln!(
                        out,
                        "  Optimization is disabled. Required normalization still runs."
                    )
                    .unwrap();
                } else if !self.merges.is_empty() {
                    writeln!(out, "  %merge disables scalar list storage.").unwrap();
                }
                header = true;
            }
            let storage = match lists.storage.get(&lhs) {
                Some(acc) => acc.description(),
                None if nt.ruletype.is_some() => "Vec",
                None => "no list value",
            };
            let eligible = nt
                .rules
                .iter()
                .enumerate()
                .filter(|(i, rule)| {
                    rule.is_used && self.planned_list_fold(lhs, rule, first + i).is_some()
                })
                .count();
            writeln!(
                out,
                "  {} (production {first})    {recursion} recursion, {storage}",
                nt.pretty_name
            )
            .unwrap();
            if let Some(why) = skipped[lhs] {
                writeln!(out, "    Scalar storage skipped ({why})").unwrap();
            }
            if !self.optimize {
                continue;
            }
            if nt.nonterm_type == Some(PlusRight) {
                let why = self
                    .repetition_barriers
                    .get(&lhs)
                    .copied()
                    .unwrap_or("unsupported repetition shape");
                writeln!(out, "    Regrouping skipped ({why})").unwrap();
                continue;
            }
            if shifts[lhs] > 0 {
                writeln!(out, "    Folded terminal shifts    {}", shifts[lhs]).unwrap();
            }
            if eligible > 0 {
                writeln!(
                    out,
                    "    Reductions eligible for list folding    {eligible}"
                )
                .unwrap();
            }
            if shifts[lhs] == 0 && eligible == 0 {
                let why = if self.glr_foldable.contains(&lhs) {
                    "no safe incoming shift to a reduce-only state"
                } else if let Some(reason) = self.repetition_barriers.get(&lhs) {
                    reason
                } else {
                    "no eligible item reduction or terminal shift"
                };
                writeln!(out, "    No folds ({why})").unwrap();
            }
        }
    }
}
