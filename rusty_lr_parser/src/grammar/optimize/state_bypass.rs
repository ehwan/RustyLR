//! Reduce-only unit state bypass optimization.
//!
//! Transitions entering a reduce-only state whose unique reduction is a length-1
//! valueless or identity rule are redirected directly to the parent's goto target.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;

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
        &mut self,
        states: &mut [IntermediateState<TerminalSymbol<TerminalClass>, usize>],
    ) {
        // A bypass must simulate one forced reduction. Resolve the whole
        // chain against the original gotos of the predecessor. Reading an
        // already redirected goto loses intervening payload decisions.
        let candidates: Vec<_> = states
            .iter()
            .map(|s| {
                if !s.shift_goto_map_term.is_empty() || !s.shift_goto_map_nonterm.is_empty() {
                    return None;
                }
                let [id] = s.reduce_map.first()?.1.as_slice() else {
                    return None;
                };
                if !s.reduce_map.iter().all(|(_, ids)| ids.as_slice() == [*id]) {
                    return None;
                }
                let (lhs, rule) = self.rule_id_to_indices(*id)?;
                let p = &self.nonterminals[lhs].rules[rule];
                let [child] = p.tokens.as_slice() else {
                    return None;
                };
                Some((
                    lhs,
                    child.symbol,
                    self.reduce_only_state_bypass_push(lhs, p)?,
                ))
            })
            .collect();

        #[cfg(feature = "playground-bindings")]
        if self.track_bindings {
            self.syntax_edges = vec![Default::default(); states.len()];
        }
        let mut changes = Vec::new();
        for i in 0..states.len() {
            let row = &states[i];
            let edges = row
                .shift_goto_map_term
                .iter()
                .map(|&(t, e)| (Symbol::Terminal(t), e))
                .chain(
                    row.shift_goto_map_nonterm
                        .iter()
                        .map(|&(n, e)| (Symbol::NonTerminal(n), e)),
                );
            for (slot, (mut symbol, original)) in edges.enumerate() {
                // Recovery can still extend the shifted error's location.
                if matches!(symbol, Symbol::Terminal(TerminalSymbol::Error)) {
                    continue;
                }
                #[cfg(feature = "playground-bindings")]
                let mut evidence = (symbol, Vec::new());
                let mut edge = original;
                for _ in 0..self.nonterminals.len() {
                    let Some((lhs, child, forward)) = candidates[edge.state] else {
                        break;
                    };
                    if child != symbol || (forward && !edge.push) {
                        break;
                    }
                    let Ok(j) = row
                        .shift_goto_map_nonterm
                        .binary_search_by_key(&lhs, |&(n, _)| n)
                    else {
                        break;
                    };
                    let parent = row.shift_goto_map_nonterm[j].1;
                    // An eager reduction must not enable an action that
                    // the old reduce-only state would have refused.
                    let lookaheads = &states[edge.state].reduce_map;
                    let next = &states[parent.state];
                    if !next
                        .shift_goto_map_term
                        .iter()
                        .map(|(t, _)| t)
                        .chain(next.reduce_map.iter().map(|(t, _)| t))
                        .all(|t| lookaheads.binary_search_by_key(t, |(k, _)| *k).is_ok())
                    {
                        break;
                    }
                    #[cfg(feature = "playground-bindings")]
                    if self.track_bindings {
                        evidence.1.push(lookaheads[0].1[0]);
                    }
                    edge.state = parent.state;
                    edge.push = forward && parent.push;
                    symbol = Symbol::NonTerminal(lhs);
                }
                #[cfg(feature = "playground-bindings")]
                if self.track_bindings {
                    self.syntax_edges[i].insert(evidence.0, (edge.state, evidence.1));
                }
                if edge != original {
                    changes.push((slot, edge));
                }
            }
            let row = &mut states[i];
            for (slot, edge) in changes.drain(..) {
                if let Some((_, dst)) = row.shift_goto_map_term.get_mut(slot) {
                    *dst = edge;
                } else {
                    row.shift_goto_map_nonterm[slot - row.shift_goto_map_term.len()].1 = edge;
                }
            }
        }
    }
}
