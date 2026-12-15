//! Reachability, productivity, and dead-symbol/state/rule pruning passes.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;

use super::Grammar;
use super::TerminalClass;
use crate::error::Warning;

impl Grammar {
    /// Remove rules from non-protected non-terminals unreachable from start symbols or
    /// protected non-terminals.
    pub(super) fn prune_unreachable_nonterminals(&mut self) -> bool {
        let mut something_changed = false;

        // Reachability analysis from the start symbols
        let mut nonterm_used = vec![false; self.nonterminals.len()];
        let mut queue = Vec::new();

        for start_rule_name in &self.start_rule_names {
            let start_idx_opt = self.nonterminals_index.get(start_rule_name.value());
            if let Some(&start_idx) = start_idx_opt {
                nonterm_used[start_idx] = true;
                queue.push(start_idx);
            }
        }

        // Also queue protected non-terminals
        for (i, nonterm) in self.nonterminals.iter().enumerate() {
            if nonterm.is_protected() && !nonterm_used[i] {
                nonterm_used[i] = true;
                queue.push(i);
            }
        }

        // DFS reachability
        while let Some(nt_idx) = queue.pop() {
            for rule in &self.nonterminals[nt_idx].rules {
                for token in &rule.tokens {
                    if let Symbol::NonTerminal(next_nt) = token.symbol {
                        if !nonterm_used[next_nt] {
                            nonterm_used[next_nt] = true;
                            queue.push(next_nt);
                        }
                    }
                }
            }
        }

        for (nonterm_idx, nonterm) in self.nonterminals.iter_mut().enumerate() {
            // do not delete protected non-terminals
            if nonterm.is_protected() {
                continue;
            }
            if nonterm.rules.is_empty() {
                continue;
            }

            if !nonterm_used[nonterm_idx] {
                // this rule was not used
                nonterm.rules.clear();
                something_changed = true;
                if !nonterm.is_auto_generated() {
                    self.warnings.push(Warning::NonTermUnreachable {
                        nonterm_name: nonterm.name.clone(),
                    });
                }
            }
        }

        something_changed
    }

    /// Remove rules referencing unproductive non-terminals (those that cannot derive any
    /// terminal string).
    pub(super) fn prune_unproductive_nonterminals(&mut self) -> bool {
        let mut something_changed = false;

        // Productivity Analysis
        // A non-terminal is productive if it has at least one rule that contains only productive symbols (terminals, or productive non-terminals).
        let mut productive = vec![false; self.nonterminals.len()];
        let mut prod_changed = true;

        while prod_changed {
            prod_changed = false;
            for (i, nonterm) in self.nonterminals.iter().enumerate() {
                if productive[i] {
                    continue;
                }

                let mut is_productive = false;
                for rule in &nonterm.rules {
                    let mut rule_productive = true;
                    for token in &rule.tokens {
                        if let Symbol::NonTerminal(next_nt) = token.symbol {
                            if !productive[next_nt] {
                                rule_productive = false;
                                break;
                            }
                        }
                    }
                    if rule_productive {
                        is_productive = true;
                        break;
                    }
                }

                if is_productive {
                    productive[i] = true;
                    prod_changed = true;
                }
            }
        }

        // Remove rules containing unproductive non-terminals
        for (nonterm_idx, nonterm) in self.nonterminals.iter_mut().enumerate() {
            if nonterm.is_protected() && nonterm.rules.is_empty() {
                continue;
            }

            let original_rule_count = nonterm.rules.len();
            if original_rule_count == 0 {
                continue;
            }

            nonterm.rules.retain(|rule| {
                rule.tokens.iter().all(|token| {
                    if let Symbol::NonTerminal(next_nt) = token.symbol {
                        productive[next_nt]
                    } else {
                        true
                    }
                })
            });

            if nonterm.rules.len() < original_rule_count {
                something_changed = true;
            }

            // If it lost all its rules and is now unproductive
            if nonterm.rules.is_empty() && !productive[nonterm_idx] && !nonterm.is_auto_generated()
            {
                self.warnings.push(Warning::NonTermUnproductive {
                    nonterm_name: nonterm.name.clone(),
                });
            }
        }

        something_changed
    }

    /// Remove empty non-protected non-terminals and remap all remaining `Symbol::NonTerminal` indices.
    pub(super) fn compact_nonterminals(&mut self) {
        let mut nonterm_old_to_new = vec![0; self.nonterminals.len()];
        let mut new_idx = 0;
        for (old_idx, nonterm) in self.nonterminals.iter().enumerate() {
            if nonterm.rules.is_empty() && !nonterm.is_protected() {
                continue;
            }
            nonterm_old_to_new[old_idx] = new_idx;
            new_idx += 1;
        }
        self.nonterminals = std::mem::take(&mut self.nonterminals)
            .into_iter()
            .filter(|nonterm| nonterm.is_protected() || !nonterm.rules.is_empty())
            .collect();
        self.nonterminals_index.clear();
        for (idx, nonterm) in self.nonterminals.iter().enumerate() {
            self.nonterminals_index
                .insert(nonterm.name.value().clone(), idx);
        }
        for nonterm in &mut self.nonterminals {
            for rule in &mut nonterm.rules {
                for token in &mut rule.tokens {
                    if let Symbol::NonTerminal(nonterm_idx) = token.symbol {
                        token.symbol = Symbol::NonTerminal(nonterm_old_to_new[nonterm_idx]);
                    }
                }
            }
        }
    }

    /// Remove automaton states unreachable from state `0` and remap state indices.
    pub(super) fn prune_unreachable_states(
        states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
    ) -> Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>> {
        let mut states_used = vec![false; states.len()];
        let mut ping = vec![0];
        states_used[0] = true;
        let mut pong = Vec::new();
        while !ping.is_empty() {
            pong.clear();
            for &p in &ping {
                let s = &states[p];

                for next_state in s
                    .shift_goto_map_term
                    .iter()
                    .map(|(_, v)| v.state)
                    .chain(s.shift_goto_map_nonterm.iter().map(|(_, v)| v.state))
                {
                    if !states_used[next_state] {
                        states_used[next_state] = true;
                        pong.push(next_state);
                    }
                }
            }
            std::mem::swap(&mut ping, &mut pong);
        }

        Self::compact_states(states, &states_used)
    }

    /// Mark `rule.is_used` for every production referenced in `states`' reduce maps.
    pub(super) fn mark_used_rules(
        &mut self,
        states: &[IntermediateState<TerminalSymbol<TerminalClass>, usize>],
    ) {
        let mut rules_used = vec![false; self.builder.rules.len()];
        for state in states {
            for rules in state.reduce_map.iter().map(|(_, r)| r) {
                for &rule in rules {
                    rules_used[rule] = true;
                }
            }
        }
        let mut i = 0;
        for nonterm in &mut self.nonterminals {
            for rule in &mut nonterm.rules {
                rule.is_used = rules_used[i];
                i += 1;
            }
        }
    }
}
