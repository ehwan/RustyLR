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

type Row = IntermediateState<TerminalSymbol<TerminalClass>, usize>;

impl Grammar {
    pub(in crate::grammar) fn minimize_equivalent_states(states: Vec<Row>) -> Vec<Row> {
        let n = states.len();
        if n <= 2 {
            return states;
        }
        let image = partition(&states, |_| None);
        compact(states, &image)
    }
}

/// The ordinary minimizer compares complete rows. The lookahead pass may
/// provisionally name a common reduction instead, subject to a separate
/// stack check before any of the resulting classes can be used.
pub(super) fn partition(states: &[Row], uniform: impl Fn(usize) -> Option<usize>) -> Vec<usize> {
    let n = states.len();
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
            let rule = uniform(s);
            let sig = (
                s == 0,
                rule,
                rule.is_none().then_some(&st.reduce_map),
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

    refine(states, &mut class_of);
    class_of
}

/// Refine a partition in first-occurrence order. A split at a successor
/// must propagate back through every predecessor, including cycles.
pub(super) fn refine(states: &[Row], class_of: &mut Vec<usize>) {
    let n = states.len();
    let mut num_classes = class_of.iter().max().map_or(0, |m| m + 1);
    if num_classes == n {
        return;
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

        std::mem::swap(class_of, &mut next_class_of);
        if next_num_classes == num_classes {
            break;
        }
        num_classes = next_num_classes;
        if num_classes == n {
            return;
        }
    }
}

pub(super) fn compact(states: Vec<Row>, class_of: &[usize]) -> Vec<Row> {
    let num_classes = class_of.iter().max().map_or(0, |m| m + 1);
    if num_classes == states.len() {
        return states;
    }
    // Elect the first state in each equivalence class as representative, merge `ruleset`s
    // for `--state` diagnostics, and compact/remap all transition targets.
    let mut new_states: Vec<Row> = Vec::with_capacity(num_classes);

    for (s, mut state) in states.into_iter().enumerate() {
        debug_assert!(state.chain.is_none());
        let cls = class_of[s];
        if cls == new_states.len() {
            new_states.push(state);
        } else {
            new_states[cls].ruleset.append(&mut state.ruleset);
        }
    }

    for state in &mut new_states {
        state
            .ruleset
            .sort_unstable_by_key(|item| (item.production_idx, item.dot));
        state.ruleset.dedup();
        for (_, next_state) in &mut state.shift_goto_map_term {
            next_state.state = class_of[next_state.state];
        }
        for (_, next_state) in &mut state.shift_goto_map_nonterm {
            next_state.state = class_of[next_state.state];
        }
    }

    new_states
}
