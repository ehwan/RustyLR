//! Moore partition refinement for equivalent LR automaton state minimization.
//!
//! Merges unreachable-pruned automaton states that are bisimilar across all observable
//! actions (`reduce_map`, `shift_first_terms`), transition keys, `push` flags, `FoldAction`s,
//! and target equivalence classes. State `0` (root) is kept in a singleton class.

use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;
use std::collections::BTreeMap;

use super::Grammar;
use super::TerminalClass;

impl Grammar {
    pub(in crate::grammar) fn minimize_equivalent_states(
        states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
    ) -> Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>> {
        let n = states.len();
        if n <= 2 {
            return states;
        }

        // Initial partition by local observable state signature (excluding target state indices).
        // State 0 is pinned to its own singleton class (class 0) via `s == 0`.
        let mut class_of = vec![0usize; n];
        let mut num_classes = 0usize;
        {
            let mut sig_map = BTreeMap::new();
            for (s, st) in states.iter().enumerate() {
                let term_edges: Vec<_> = st
                    .shift_goto_map_term
                    .iter()
                    .map(|&(sym, target)| (sym, target.push, target.fold.to_packed()))
                    .collect();
                let nonterm_edges: Vec<_> = st
                    .shift_goto_map_nonterm
                    .iter()
                    .map(|&(sym, target)| (sym, target.push, target.fold.to_packed()))
                    .collect();
                let sig = (
                    s == 0,
                    &st.reduce_map,
                    &st.shift_first_terms,
                    term_edges,
                    nonterm_edges,
                );
                let cls = *sig_map.entry(sig).or_insert_with(|| {
                    let id = num_classes;
                    num_classes += 1;
                    id
                });
                class_of[s] = cls;
            }
        }

        if num_classes == n {
            return states;
        }

        // Moore partition refinement until equivalence classes stabilize.
        let mut next_class_of = vec![0usize; n];
        loop {
            let mut ref_map = BTreeMap::new();
            let mut next_num_classes = 0usize;

            for (s, st) in states.iter().enumerate() {
                let term_targets: Vec<usize> = st
                    .shift_goto_map_term
                    .iter()
                    .map(|&(_, target)| class_of[target.state])
                    .collect();
                let nonterm_targets: Vec<usize> = st
                    .shift_goto_map_nonterm
                    .iter()
                    .map(|&(_, target)| class_of[target.state])
                    .collect();
                let key = (class_of[s], term_targets, nonterm_targets);
                let cls = *ref_map.entry(key).or_insert_with(|| {
                    let id = next_num_classes;
                    next_num_classes += 1;
                    id
                });
                next_class_of[s] = cls;
            }

            std::mem::swap(&mut class_of, &mut next_class_of);
            if next_num_classes == num_classes {
                break;
            }
            num_classes = next_num_classes;
            if num_classes == n {
                return states;
            }
        }

        // Elect the first state in each equivalence class as representative, merge `ruleset`s
        // for `--state` diagnostics, and compact/remap all transition targets.
        let mut class_rep: Vec<Option<usize>> = vec![None; num_classes];
        let mut old_to_new = vec![0usize; n];
        let mut new_states = Vec::with_capacity(num_classes);

        for (s, mut state) in states.into_iter().enumerate() {
            debug_assert!(state.chain.is_none());
            let cls = class_of[s];
            match class_rep[cls] {
                None => {
                    let new_idx = new_states.len();
                    class_rep[cls] = Some(new_idx);
                    old_to_new[s] = new_idx;
                    new_states.push(state);
                }
                Some(rep_new_idx) => {
                    old_to_new[s] = rep_new_idx;
                    new_states[rep_new_idx].ruleset.append(&mut state.ruleset);
                }
            }
        }

        for state in &mut new_states {
            state
                .ruleset
                .sort_unstable_by_key(|item| (item.production_idx, item.dot));
            state.ruleset.dedup();
            for (_, next_state) in &mut state.shift_goto_map_term {
                next_state.state = old_to_new[next_state.state];
            }
            for (_, next_state) in &mut state.shift_goto_map_nonterm {
                next_state.state = old_to_new[next_state.state];
            }
        }

        new_states
    }
}
