//! Grammar-level semantic data liveness passes:
//! - Eliminating unused non-terminal `ruletype`s and pure `reduce_action`s.
//! - Computing `data_used` flags for terminal classes.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use std::collections::BTreeSet;

use super::Grammar;
use crate::error::Warning;
use crate::nonterminal_info::ReduceAction;

// A dependency is conditional only while every computation between the
// producer and its consumer is optional. A required helper can restart
// demand even when the enclosing production ignores the occurrence.
#[derive(Clone, Copy)]
enum Demand {
    Never,
    IfResult,
    Always,
}

impl Grammar {
    fn demanded_values(&self) -> Vec<bool> {
        let mut live = vec![false; self.nonterminals.len()];
        let mut dependencies = vec![Vec::new(); live.len()];
        let mut work = Vec::new();
        for name in &self.start_rule_names {
            work.push(self.nonterminals_index[name.value()]);
        }
        for (owner, nt) in self.nonterminals.iter().enumerate() {
            // A merge consumes its alternatives locally. Only actual reads
            // (including recursive ones) require the result after that fold.
            // Actions on already untyped rules also continue to run.
            let retained = nt.ruletype.is_none() || self.merges.contains_key(nt.name.value());
            for rule in &nt.rules {
                let required = retained
                    || matches!(&rule.reduce_action,
                    Some(ReduceAction::Custom(a)) if !a.can_skip_if_unused());
                for (i, token) in rule.tokens.iter().enumerate() {
                    let Symbol::NonTerminal(child) = token.symbol else {
                        continue;
                    };
                    let mut demand = if !rule.reads_token_data(i) {
                        Demand::Never
                    } else if required {
                        Demand::Always
                    } else {
                        Demand::IfResult
                    };
                    for &id in token.reduce_action_chains.iter().rev() {
                        let h = &self.custom_reduce_actions[id];
                        if h.input_type.is_none() {
                            demand = Demand::Never;
                        } else if !h.body.can_skip_if_unused() {
                            demand = Demand::Always;
                        }
                    }
                    match demand {
                        Demand::Never => {}
                        Demand::Always => work.push(child),
                        Demand::IfResult => dependencies[owner].push(child),
                    }
                }
            }
        }
        // Compute the least closed set. A cycle that only builds its own
        // discarded results has no observer and need not keep itself alive.
        while let Some(n) = work.pop() {
            if !std::mem::replace(&mut live[n], true) {
                work.extend_from_slice(&dependencies[n]);
            }
        }
        live
    }

    /// Drop unused semantic results while preserving every required action.
    pub(super) fn eliminate_unused_nonterm_data(&mut self) {
        let mut add_to_diags = BTreeSet::new();
        let live = self.demanded_values();
        for (i, nt) in self.nonterminals.iter_mut().enumerate() {
            if nt.ruletype.is_none() {
                continue;
            }
            if let Some(merge) = self.merges.get_mut(nt.name.value()) {
                merge.local_only = !live[i];
                continue;
            }
            if live[i] {
                continue;
            }
            let discarded_type = nt.ruletype.take();
            for rule in &mut nt.rules {
                if let Some(ReduceAction::Custom(action)) = &mut rule.reduce_action {
                    add_to_diags.insert(i);
                    if !action.can_skip_if_unused() {
                        // Preserve the original result type across repeated
                        // liveness passes, even when no stack slot remains.
                        action.discarded_type = discarded_type.clone();
                        continue;
                    }
                }
                rule.reduce_action = None;
            }
        }
        // Trim after erasure so no helper retains a now missing input.
        self.trim_unused_chain_actions();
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
    fn trim_unused_chain_actions(&mut self) {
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
                            return false;
                        }
                        needed = action.input_type.is_some();
                        true
                    });
                    chain.reverse();
                }
            }
        }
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
