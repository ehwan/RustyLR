//! Reduce-only unit state bypass optimization.
//!
//! Transitions entering a reduce-only state whose unique reduction is a length-1
//! valueless or identity rule are redirected directly to the parent's goto target.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;
use std::collections::BTreeSet;

use super::Grammar;
use super::TerminalClass;
use crate::nonterminal_info::ReduceAction;
use crate::nonterminal_info::Rule;

impl Grammar {
    pub(in crate::grammar) fn reduce_only_state_bypass_push(
        &self,
        nonterm_idx: usize,
        rule: &Rule,
    ) -> Option<bool> {
        // Neither side may skip an observable boundary or erase its input.
        let is_target = |id: usize| self.merges.contains_key(self.nonterminals[id].name.value());
        if is_target(nonterm_idx)
            || rule
                .tokens
                .iter()
                .any(|token| matches!(token.symbol, Symbol::NonTerminal(id) if is_target(id)))
        {
            return None;
        }
        // Never bypass if any RHS symbol carries chained custom reduce actions from unit elimination.
        if rule
            .tokens
            .iter()
            .any(|t| !t.reduce_action_chains.is_empty())
        {
            return None;
        }
        // Never bypass rules carrying explicit precedence, %dprec, or GLR shift/reduce order metadata.
        if rule.prec.is_some() || rule.dprec.is_some() || rule.shift_reduce_order.is_some() {
            return None;
        }

        match &rule.reduce_action {
            // A rule with `reduce_action: None` still pushes `Data::__variantN(())` when the
            // non-terminal has a ruletype, so it can only bypass into `Data::Empty` when valueless.
            // A left-recursive list needs its base node even for one item.
            // Bypassing it also makes tree flattening treat the first item's
            // children as list elements. Terminal folds create this node themselves.
            None => {
                if self.nonterminals[nonterm_idx].nonterm_type
                    == Some(rusty_lr_core::parser::nonterminal::NonTerminalType::PlusLeft)
                {
                    return None;
                }
                self.nonterminals[nonterm_idx]
                    .ruletype
                    .is_none()
                    .then_some(false)
            }
            Some(ReduceAction::Identity(identity_idx)) => {
                // Identity actions may still be required to rewrap the semantic value into
                // a different Data enum variant. Bypass only when both sides use the same
                // generated storage variant, approximated by the normalized Rust type plus
                // boxedness.
                let lhs_key = self.symbol_data_key(Symbol::NonTerminal(nonterm_idx))?;
                let rhs_key = self.symbol_data_key(rule.tokens.get(*identity_idx)?.symbol)?;
                (lhs_key == rhs_key).then_some(true)
            }
            Some(
                ReduceAction::Custom(_)
                | ReduceAction::VecInit(_)
                | ReduceAction::VecPush { .. }
                | ReduceAction::VecConcat
                | ReduceAction::VecCollect
                | ReduceAction::VecEmpty
                | ReduceAction::OptionSome(_)
                | ReduceAction::OptionNone
                | ReduceAction::Tuple(_),
            ) => None,
        }
    }

    pub(super) fn bypass_reduce_only_states(
        &self,
        states: &mut [IntermediateState<TerminalSymbol<TerminalClass>, usize>],
    ) {
        // Identify states that only perform a single reduction of a single-token rule.
        // These are candidates for optimization.
        let mut reduce_states: Vec<_> = Vec::with_capacity(states.len());
        for state in states.iter() {
            if !state.shift_goto_map_term.is_empty() || !state.shift_goto_map_nonterm.is_empty() {
                // this state is not a reduce state
                reduce_states.push(None);
                continue;
            }

            let rules = state
                .reduce_map
                .iter()
                .map(|(_, r)| r)
                .collect::<BTreeSet<_>>();

            if rules.len() != 1 {
                reduce_states.push(None);
                continue;
            }
            let rule_set = rules.into_iter().next().unwrap();
            if rule_set.len() != 1 {
                reduce_states.push(None);
                continue;
            }
            let rule = rule_set[0];
            let (nonterm, local_rule_id) = self.get_rule_by_id(rule).unwrap();
            if nonterm.rules[local_rule_id].tokens.len() != 1 {
                reduce_states.push(None);
                continue;
            }

            let nonterm_idx = self.nonterminals_index[nonterm.name.value().as_str()];
            reduce_states.push(Some((nonterm_idx, local_rule_id)));
        }

        // Iteratively optimize the state machine by bypassing the reduce-only states identified above.
        // This continues until no more optimizations can be made.
        loop {
            let mut changed = false;

            for state in states.iter_mut() {
                // Optimize shift-on-terminal transitions.
                for (_, next_state) in &mut state.shift_goto_map_term {
                    if let Some((nonterm_idx, rule_local_id)) = reduce_states[next_state.state] {
                        let rule = &self.nonterminals[nonterm_idx].rules[rule_local_id];
                        if let Some(push) = self.reduce_only_state_bypass_push(nonterm_idx, rule) {
                            let idx = state
                                .shift_goto_map_nonterm
                                .iter()
                                .position(|(nt, _)| *nt == nonterm_idx)
                                .unwrap();
                            let ns = state.shift_goto_map_nonterm[idx].1;
                            next_state.state = ns.state;
                            next_state.push = push;
                            changed = true;
                        }
                    }
                }

                // Optimize shift-on-nonterminal transitions.
                for i in 0..state.shift_goto_map_nonterm.len() {
                    let next_state = state.shift_goto_map_nonterm[i].1;
                    if let Some((nonterm_idx, rule_local_id)) = reduce_states[next_state.state] {
                        let rule = &self.nonterminals[nonterm_idx].rules[rule_local_id];
                        if let Some(push) = self.reduce_only_state_bypass_push(nonterm_idx, rule) {
                            let idx = state
                                .shift_goto_map_nonterm
                                .iter()
                                .position(|(nt, _)| *nt == nonterm_idx)
                                .unwrap();
                            let ns = state.shift_goto_map_nonterm[idx].1;
                            state.shift_goto_map_nonterm[i].1.state = ns.state;
                            state.shift_goto_map_nonterm[i].1.push = push;
                            changed = true;
                        }
                    }
                }
            }

            if !changed {
                break;
            }
        }
    }
}
