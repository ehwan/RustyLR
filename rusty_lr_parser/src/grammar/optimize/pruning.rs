//! Reachability, productivity, and dead-symbol/state/rule pruning passes.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::nonterminal::NonTerminalType;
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

    /// Empty sets have no productions. Remove just the alternatives
    /// that would leave undefined symbols in LR closure, in every mode.
    /// Unrelated recursive definitions can still win a prefix conflict.
    pub(in crate::grammar) fn prune_empty_terminal_sets(&mut self) {
        if !self
            .nonterminals
            .iter()
            .any(|nt| nt.rules.is_empty() && nt.nonterm_type == Some(NonTerminalType::TerminalSet))
        {
            return;
        }
        // An unoptimized grammar retains the empty helper. Rebuilding
        // its table must keep the source from before the first lowering.
        #[cfg(feature = "verification")]
        if self.verifier.is_some() && !self.evidence.borrow().iter().any(|r| r[0] == "emptySets") {
            self.record_certificate("emptySets", crate::grammar::certificate::requirements(self));
        }
        // Each production loses its definition only once, even if it
        // mentions the same empty symbol twice. A nullable wrapper keeps
        // its empty alternative, and a cycle by itself loses nothing.
        let mut users = vec![Vec::new(); self.nonterminals.len()];
        let mut counts = Vec::new();
        let mut lost = Vec::new();
        let mut pending = Vec::new();
        for (lhs, nt) in self.nonterminals.iter().enumerate() {
            counts.push(nt.rules.len());
            if nt.rules.is_empty() {
                pending.push(lhs);
            }
            for rule in &nt.rules {
                for token in &rule.tokens {
                    if let Symbol::NonTerminal(n) = token.symbol {
                        users[n].push((lhs, lost.len()));
                    }
                }
                lost.push(false);
            }
        }
        while let Some(n) = pending.pop() {
            for &(lhs, id) in &users[n] {
                if !std::mem::replace(&mut lost[id], true) {
                    counts[lhs] -= 1;
                    if counts[lhs] == 0 {
                        pending.push(lhs);
                    }
                }
            }
        }
        let mut lost = lost.into_iter();
        for nt in &mut self.nonterminals {
            let had_rules = !nt.rules.is_empty();
            nt.rules.retain(|_| !lost.next().unwrap());
            if had_rules && nt.rules.is_empty() && !nt.is_auto_generated() {
                self.warnings.push(Warning::NonTermUnproductive {
                    nonterm_name: nt.name.clone(),
                });
            }
        }
    }

    /// Removing a dead alternative can restore a losing shift or reduction.
    /// Even a rule with no priority can introduce lookaheads or competing
    /// actions in its prefix. Keep the reachable grammar intact for this
    /// pass whenever precedence or rule priority can suppress alternatives.
    pub(super) fn prune_unproductive_nonterminals(&mut self, first: bool) -> bool {
        let preserve = self.nonterminals.iter().any(|nt| {
            nt.rules.iter().any(|rule| {
                rule.prec.is_some() || rule.dprec.as_ref().is_some_and(|p| *p.value() > 0)
            })
        });
        if preserve && !first {
            return false;
        }

        let productive = self.productive_nonterminals();
        let mut changed = false;
        for (i, nt) in self.nonterminals.iter_mut().enumerate() {
            if nt.rules.is_empty() {
                continue;
            }

            if first && !productive[i] && !nt.is_auto_generated() {
                self.warnings.push(Warning::NonTermUnproductive {
                    nonterm_name: nt.name.clone(),
                });
            }
            if preserve {
                continue;
            }

            let count = nt.rules.len();
            nt.rules.retain(|rule| {
                rule.tokens.iter().all(|token| match token.symbol {
                    Symbol::NonTerminal(n) => productive[n],
                    Symbol::Terminal(_) => true,
                })
            });
            changed |= nt.rules.len() != count;
        }
        changed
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
                #[cfg(feature = "playground-bindings")]
                rule.syntax.remap(|s| match s {
                    Symbol::NonTerminal(n) => Symbol::NonTerminal(nonterm_old_to_new[n]),
                    _ => s,
                });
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
        &mut self,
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

        // Only at level none is this order-preserving compaction the
        // entire change to state numbering. Keep the inverse for linking
        // an observed fork to its exact diagnostic cell in the Playground.
        #[cfg(feature = "playground-bindings")]
        {
            self.analysis_indices.clear();
            if self.track_bindings && !self.optimize {
                self.analysis_indices.extend(
                    states_used
                        .iter()
                        .enumerate()
                        .filter_map(|(index, &keep)| keep.then_some(index)),
                );
            }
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

#[cfg(all(test, feature = "playground-bindings"))]
mod binding_tests {
    use quote::quote;

    #[test]
    fn fork_links_use_only_retained_rows_of_an_unoptimized_table() {
        let mut grammar = crate::grammar::tests::build_grammar_only(quote! {
            %optimize none;
            %tokentype char;
            %start S;
            S: 'a';
        });
        grammar.track_binding_origins();
        grammar.optimize(25);
        grammar.builder = grammar.create_builder().unwrap();
        grammar.build_grammar();
        // Force an unreachable row in the middle of the table. A transition
        // to row 2 must land at final row 1 and still link to analysis row 2.
        let mut states = grammar.states.clone();
        let mut dead = states[0].clone();
        dead.shift_goto_map_term.clear();
        dead.shift_goto_map_nonterm.clear();
        dead.chain = None;
        let mut root = states.remove(0);
        root.shift_goto_map_term[0].1.state = 2;
        let compact = grammar.prune_unreachable_states(vec![root, dead.clone(), dead]);
        assert_eq!(compact[0].shift_goto_map_term[0].1.state, 1);
        assert_eq!(grammar.analysis_index(1), Some(2));
        assert_eq!(grammar.analysis_index(2), None);
        grammar.optimize = true;
        grammar.prune_unreachable_states(compact);
        assert_eq!(grammar.analysis_index(0), None);
    }
}
