//! Grammar-level semantic data liveness passes:
//! - Eliminating unused non-terminal `ruletype`s and pure `reduce_action`s.
//! - Computing `data_used` flags for terminal classes.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use std::collections::BTreeSet;

use super::Grammar;
use crate::error::Warning;
use crate::nonterminal_info::ReduceAction;

impl Grammar {
    /// Remove `ruletype` and pure/auto-generated `reduce_action`s from non-start non-terminals
    /// whose semantic value is never observed in any production rule.
    pub(super) fn eliminate_unused_nonterm_data(&mut self) {
        let mut add_to_diags = BTreeSet::new();
        loop {
            let start_rule_indices: std::collections::HashSet<usize> = self
                .start_rule_names
                .iter()
                .map(|name| *self.nonterminals_index.get(name.value()).unwrap())
                .collect();
            let mut changed = self.trim_unused_chain_actions();
            let mut can_removes = Vec::new();

            for (i, nonterm) in self.nonterminals.iter().enumerate() {
                if start_rule_indices.contains(&i) {
                    // do not remove ruletype from start rules
                    continue;
                }

                if nonterm.ruletype.is_none() {
                    continue;
                }

                let mut can_remove = true;

                // check for every production rules,
                // if it is still compilable without this nonterminal's ruletype
                // if it is possible, we can remove this nonterminal's ruletype (and reduce action)
                for (j, nonterm_j) in self.nonterminals.iter().enumerate() {
                    if i == j {
                        if nonterm_j.is_auto_generated() {
                            // if nonterm_i is auto-generated, do not check self rules
                            continue;
                        }
                    }
                    for rule in nonterm_j.rules.iter() {
                        for (token_idx, token) in rule.tokens.iter().enumerate() {
                            if token.symbol != Symbol::NonTerminal(i) {
                                continue;
                            }

                            // nonterm_i's data was used in this rule
                            if self.rule_token_data_observed(rule, token_idx) {
                                // nonterm_i's data cannot be removed
                                can_remove = false;
                                break;
                            }
                        }
                        if !can_remove {
                            break;
                        }
                    }
                    if !can_remove {
                        break;
                    }
                }

                if let Some(merge) = self.merges.get_mut(nonterm.name.value()) {
                    // A merge remains an observer of its own inputs. This
                    // flag only governs the lifetime after the fold, so it
                    // does not change the fixed point of parent reads.
                    merge.local_only = can_remove;
                } else if can_remove {
                    can_removes.push(i);
                }
            }

            for i in can_removes {
                let nonterm = &mut self.nonterminals[i];
                let discarded_type = nonterm.ruletype.take();
                changed |= discarded_type.is_some();
                for rule in &mut nonterm.rules {
                    if let Some(ReduceAction::Custom(action)) = &mut rule.reduce_action {
                        add_to_diags.insert(i);
                        if !action.can_skip_if_unused() {
                            // A typed helper may still run for its effects or
                            // reject this branch when no stack slot is needed.
                            action.discarded_type = discarded_type.clone();
                            continue;
                        }
                    }
                    // Removing a value-only action can make its inputs dead
                    // on the next iteration. Check input chains separately.
                    rule.reduce_action = None;
                }
            }

            if !changed {
                break;
            }
        }
        let already_warned: BTreeSet<String> = self
            .warnings
            .iter()
            .filter_map(|w| match w {
                Warning::UnusedNonTermData { nonterm_name } => Some(nonterm_name.value().clone()),
                _ => None,
            })
            .collect();
        for i in add_to_diags {
            let nonterm = &self.nonterminals[i];
            if !already_warned.contains(nonterm.name.value()) {
                self.warnings.push(Warning::UnusedNonTermData {
                    nonterm_name: nonterm.name.clone(),
                });
            }
        }
    }

    /// Different occurrences of the same inlined production can have
    /// different consumers. Walk backward from each parent, retaining every
    /// effectful step and anything it reads, even if the parent ignores it.
    fn trim_unused_chain_actions(&mut self) -> bool {
        let mut changed = false;
        for nt in &mut self.nonterminals {
            for rule in &mut nt.rules {
                for idx in 0..rule.tokens.len() {
                    if rule.tokens[idx].reduce_action_chains.is_empty() {
                        continue;
                    }
                    let mut needed = rule.reads_token_data(idx);
                    let chain = &mut rule.tokens[idx].reduce_action_chains;
                    chain.reverse();
                    chain.retain(|&id| {
                        let action = &self.custom_reduce_actions[id];
                        if !needed && action.body.can_skip_if_unused() {
                            changed = true;
                            return false;
                        }
                        needed = action.input_type.is_some();
                        true
                    });
                    chain.reverse();
                }
            }
        }
        changed
    }

    /// Compute `TerminalClassDefinition::data_used` across all rules.
    pub(super) fn compute_terminal_data_liveness(&mut self) {
        // check for any data of terminal symbol was used in any reduce action
        for class_def in &mut self.terminal_classes {
            class_def.data_used = false;
        }
        for nonterm in &self.nonterminals {
            for rule in &nonterm.rules {
                for (token_idx, token) in rule.tokens.iter().enumerate() {
                    if let Symbol::Terminal(TerminalSymbol::Terminal(term)) = token.symbol {
                        if self.rule_token_data_observed(rule, token_idx) {
                            self.terminal_classes[term].data_used = true;
                        }
                    }
                }
            }
        }
    }
}
