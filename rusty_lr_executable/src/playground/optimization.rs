//! Structural comparison of two final LR tables. State numbers are local to
//! each build. No correspondence between executions or parse results is implied.

use super::timeline::{Action, actions};
use super::{Optimization, Project, arguments};
use rusty_lr_parser::grammar::Grammar;
use serde::Serialize;
use std::collections::BTreeMap;

#[derive(Serialize)]
pub struct Comparison {
    pub level: String,
    pub before: Table,
    pub after: Table,
    pub rules: Vec<RuleChange>,
    pub decisions: Vec<Decision>,
}

#[derive(Serialize)]
pub struct Table {
    pub rules: usize,
    pub states: usize,
    pub shifts: usize,
    pub reductions: usize,
    pub chains: usize,
    pub folded_shifts: usize,
    pub conflicts: usize,
    pub layout: String,
}

#[derive(Serialize)]
pub struct RuleChange {
    pub production: String,
    pub before: usize,
    pub after: usize,
}

#[derive(Serialize)]
pub struct Decision {
    pub lookahead: String,
    pub actions: Vec<String>,
    pub before: Vec<usize>,
    pub after: Vec<usize>,
}

// Compare visible productions as a multiset. Preserve duplicate alternatives
// even if only their Rust actions differ. Use full class labels here since a
// diagnostic's abbreviated set can hide which terminals were merged.
#[derive(Default)]
struct Tables {
    rules: BTreeMap<String, [usize; 2]>,
    decisions: BTreeMap<(String, Vec<String>), [Vec<usize>; 2]>,
}

impl Tables {
    fn collect(&mut self, g: &Grammar, side: usize) -> Table {
        let term = |t| g.class_pretty_name_list(t, usize::MAX);
        let rules = g
            .builder
            .rules
            .iter()
            .map(|rule| {
                let production = rule.rule.clone().map(term, |n| g.nonterm_pretty_name(n));
                let mut text = production.to_string();
                if production.rhs.is_empty() {
                    text.push('ε');
                }
                if rule.priority != 0 {
                    text.push_str(&format!(" %dprec {}", rule.priority));
                }
                self.rules.entry(text.clone()).or_default()[side] += 1;
                text
            })
            .collect::<Vec<_>>();
        let mut table = Table {
            rules: rules.len(),
            states: g.states.len(),
            shifts: 0,
            reductions: 0,
            chains: 0,
            folded_shifts: 0,
            conflicts: 0,
            layout: format!("{:?}", g.resolved_layout),
        };
        for (state, row) in g.states.iter().enumerate() {
            table.shifts += row.shift_goto_map_term.len();
            table.chains += usize::from(row.chain.is_some());
            table.folded_shifts += row
                .shift_goto_map_term
                .iter()
                .filter(|(_, target)| target.fold.rule().is_some())
                .count();
            // Any cell with competing actions has at least one reduction.
            // Keep action order but omit table-local shift targets from the key.
            for (lookahead, reductions) in &row.reduce_map {
                table.reductions += reductions.len();
                let choices = actions(g, state, *lookahead);
                if choices.len() < 2 {
                    continue;
                }
                table.conflicts += 1;
                let labels = choices
                    .into_iter()
                    .map(|action| match action {
                        Action::Shift { .. } => "shift".to_owned(),
                        Action::Reduce { id } => format!("reduce {}", rules[id]),
                    })
                    .collect();
                self.decisions
                    .entry((term(*lookahead), labels))
                    .or_default()[side]
                    .push(state);
            }
        }
        table
    }
}

pub(super) fn target(level: &str) -> Result<Optimization, String> {
    let opt = level.parse::<Optimization>()?;
    if opt == Optimization::None {
        return Err("Compare none with balanced, speed or size.".into());
    }
    Ok(opt)
}

impl Project {
    pub fn compare(source: &str, level: &str) -> Result<Comparison, String> {
        let opt = target(level)?;
        // Resolve the same parsed source twice. Release one LR table before
        // building the other to keep the browser worker's peak memory down.
        let args = arguments(source)?;
        let mut tables = Tables::default();
        let before = tables.collect(
            &Self::build_table(args.clone(), Optimization::None)?.grammar,
            0,
        );
        let after = tables.collect(&Self::build_table(args, opt)?.grammar, 1);
        let rules = tables
            .rules
            .into_iter()
            .filter(|(_, [a, b])| a != b)
            .map(|(production, [before, after])| RuleChange {
                production,
                before,
                after,
            })
            .collect();
        let decisions = tables
            .decisions
            .into_iter()
            .map(|((lookahead, actions), [before, after])| Decision {
                lookahead,
                actions,
                before,
                after,
            })
            .collect();
        Ok(Comparison {
            level: level.into(),
            before,
            after,
            rules,
            decisions,
        })
    }

    pub fn inspect(source: &str, index: usize, level: &str) -> Result<String, String> {
        Self::build_table(arguments(source)?, level.parse::<Optimization>()?)?.state(index)
    }
}
