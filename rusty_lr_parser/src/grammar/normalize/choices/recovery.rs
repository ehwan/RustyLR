//! A take can turn one failed shift into two stacks. If both can unwind
//! to the same error action, the parser would return a recovered value twice.

use std::collections::BTreeSet;

use rusty_lr_core::production::LR0ItemRef;
use rusty_lr_core::{Symbol, TerminalSymbol};

use super::{Grammar, Table, Term, is_take};

fn reachable(edges: &[Vec<usize>], seeds: &[usize]) -> Vec<bool> {
    let mut seen = vec![false; edges.len()];
    let mut pending = seeds.to_vec();
    while let Some(i) = pending.pop() {
        if !std::mem::replace(&mut seen[i], true) {
            pending.extend(&edges[i]);
        }
    }
    seen
}

impl Table {
    // Each shift or goto represents one possible stack edge. A recovery
    // action can already be below the choice, or appear above it while
    // parsing the shared prefix. Keep alternative first tokens separate.
    fn recovery_sites(&self) -> BTreeSet<LR0ItemRef> {
        let mut next = vec![Vec::new(); self.states.len()];
        let mut prev = vec![Vec::new(); self.states.len()];
        let mut seeds = Vec::new();
        for (i, row) in self.states.iter().enumerate() {
            if row.shift_goto_map_term.contains_key(&TerminalSymbol::Error)
                || row.reduce_map.contains_key(&TerminalSymbol::Error)
            {
                seeds.push(i);
            }
            for &j in row
                .shift_goto_map_term
                .values()
                .chain(row.shift_goto_map_nonterm.values())
            {
                next[i].push(j);
                prev[j].push(i);
            }
        }
        let below = reachable(&next, &seeds);
        let above = reachable(&prev, &seeds);
        let mut sites = BTreeSet::new();
        for (i, row) in self.states.iter().enumerate() {
            if !below[i] && !above[i] {
                continue;
            }
            let exposed = |t: &Term| {
                row.shift_goto_map_term.get(t).is_some_and(|&j| above[j])
                    || row.shift_goto_map_nonterm.iter().any(|(n, &j)| {
                        let (first, nullable) = &self.builder.firsts[n];
                        // A nullable sibling can leave this token in place
                        // only when its successor can continue on it.
                        let after = &self.states[j];
                        above[j]
                            && (first.contains(t)
                                || (*nullable
                                    && (after.shift_goto_map_term.contains_key(t)
                                        || after.reduce_map.contains_key(t))))
                    })
            };
            for item in &row.ruleset {
                let rule = &self.builder.rules[item.production_idx].rule;
                let Some(symbol) = rule.rhs.get(item.dot) else {
                    continue;
                };
                if below[i]
                    || match symbol {
                        Symbol::Terminal(t) => exposed(t),
                        Symbol::NonTerminal(n) => self.builder.firsts[n].0.iter().any(exposed),
                    }
                {
                    sites.insert(*item);
                }
            }
        }
        sites
    }
}

impl Grammar {
    pub(super) fn guard_recovery(&mut self, plain: &Table, first: usize) {
        if !self.error_used {
            return;
        }
        let sites = plain.recovery_sites();
        let rules = self.nonterminals[..first]
            .iter_mut()
            .flat_map(|nt| &mut nt.rules);
        for (production_idx, rule) in rules.enumerate() {
            let mut dot = 0;
            rule.tokens.retain(|token| {
                if is_take(token, first) {
                    !sites.contains(&LR0ItemRef {
                        production_idx,
                        dot,
                    })
                } else {
                    dot += 1;
                    true
                }
            });
        }
        self.compact_takes(first);
    }
}
