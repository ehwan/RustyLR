//! Grammar IR and LR automaton optimization passes.
//!
//! Optimizations run in two stages (both disabled by `%optimize none;`, except for
//! unconditional terminal push disablement when `data_used == false` and
//! unreachable state/rule cleanup):
//!
//! 1. **Grammar IR passes** ([`Grammar::optimize`]):
//!    - [`data_liveness`]: eliminate unused non-terminal types/actions and compute terminal `data_used`.
//!    - Fixed-point loop (`optimize_iterate`):
//!      - [`terminal_merge`]: merge contextually equivalent terminals into `TerminalClass`es.
//!      - [`pruning`]: prune unreachable and unproductive non-terminals/rules.
//!      - [`unit_elim`]: inline single-rule, single-symbol unit productions.
//!    - Post-loop cleanup: compact non-terminals, refresh data liveness, coalesce `char`/`u8` ranges, and emit merge/unused diagnostics.
//!
//! 2. **Automaton/state passes** ([`Grammar::optimize_states`]):
//!    - [`push_liveness`]: set per-`(state, terminal)` shift `push` flags from state `ruleset` liveness.
//!    - [`state_bypass`]: bypass unambiguous unit reduce-only states directly to parent goto targets.
//!    - [`pattern_fold`]: fold pure auto-generated pattern reduce states (`FoldAction`).
//!    - [`pruning`]: prune unreachable states, mark `rule.is_used`, and prune dead custom reduce actions.
//!    - [`state_minimize`]: merge bisimilar LR automaton states via Moore partition refinement.
//!    - [`shift_chain`]: compress maximal linear terminal-shift chains into `IntermediateChain` states.

use proc_macro2::TokenStream;
use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;

use super::Grammar;
use super::TerminalClass;
use crate::nonterminal_info::Rule;

mod data_liveness;
mod pattern_fold;
mod pruning;
mod push_liveness;
mod shift_chain;
mod state_bypass;
mod state_minimize;
mod terminal_merge;
mod unit_elim;

impl Grammar {
    fn ruletype_key(ruletype: &TokenStream, boxed: bool) -> (String, bool) {
        (
            ruletype
                .to_string()
                .chars()
                .filter(|c| !c.is_whitespace())
                .collect(),
            boxed,
        )
    }

    fn symbol_data_key(
        &self,
        symbol: Symbol<TerminalSymbol<TerminalClass>, usize>,
    ) -> Option<(String, bool)> {
        match symbol {
            Symbol::Terminal(TerminalSymbol::Terminal(term)) => self.terminal_classes[term]
                .data_used
                .then(|| Self::ruletype_key(&self.token_typename, self.is_tokentype_boxed)),
            Symbol::Terminal(
                TerminalSymbol::Error | TerminalSymbol::Eof | TerminalSymbol::VirtualStart(_),
            ) => None,
            Symbol::NonTerminal(nonterm) => {
                let nonterminal = &self.nonterminals[nonterm];
                nonterminal
                    .ruletype
                    .as_ref()
                    .map(|ruletype| Self::ruletype_key(ruletype, nonterminal.ruletype_boxed))
            }
        }
    }

    pub(super) fn rule_token_data_observed(&self, rule: &Rule, token_idx: usize) -> bool {
        let token = &rule.tokens[token_idx];
        if let Some(&first_chain) = token.reduce_action_chains.first() {
            return self.custom_reduce_actions[first_chain].input_type.is_some();
        }
        if rule.reduce_action_contains_ident(&format!("__rustylr_data_{}", token_idx)) {
            return true;
        }
        token
            .mapto
            .as_ref()
            .is_some_and(|mapto| rule.reduce_action_contains_ident(mapto.value().as_str()))
    }

    /// Compact `states` to those where `keep[i]` is true and remap all state indices
    /// (`shift_goto_map_term`, `shift_goto_map_nonterm`, and `chain.target`).
    pub(super) fn compact_states(
        states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
        keep: &[bool],
    ) -> Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>> {
        let mut state_remap = Vec::with_capacity(states.len());
        let mut new_states = Vec::with_capacity(states.len());
        for (i, state) in states.into_iter().enumerate() {
            state_remap.push(new_states.len());
            if keep[i] {
                new_states.push(state);
            }
        }
        for state in &mut new_states {
            for (_, next_state) in &mut state.shift_goto_map_term {
                debug_assert!(keep[next_state.state]);
                next_state.state = state_remap[next_state.state];
            }
            for (_, next_state) in &mut state.shift_goto_map_nonterm {
                debug_assert!(keep[next_state.state]);
                next_state.state = state_remap[next_state.state];
            }
            if let Some(chain) = &mut state.chain {
                debug_assert!(keep[chain.target]);
                chain.target = state_remap[chain.target];
            }
        }
        new_states
    }

    /// Run one fixed-point Grammar IR optimization iteration.
    fn optimize_iterate(&mut self) -> bool {
        let Some(mut something_changed) = self.merge_equivalent_terminal_classes() else {
            // Duplicate rule (reduce/reduce conflict) detected during terminal partitioning;
            // stop optimization early without modifying remaining passes.
            return false;
        };
        something_changed |= self.prune_unreachable_nonterminals();
        something_changed |= self.prune_unproductive_nonterminals();
        // A custom Location::new can change even a single child's span.
        // Keep that call both here and in the reduce-only state pass.
        if !self.custom_location {
            something_changed |= self.eliminate_unit_productions();
        }
        something_changed
    }

    pub fn optimize(&mut self, max_iter: usize) {
        // Do not prune an invalid entry point. create_builder reports the
        // original start symbol to the caller, including under %optimize none.
        if !self.optimize || self.validate_starts().is_err() {
            return;
        }

        self.eliminate_unused_nonterm_data();
        self.compute_terminal_data_liveness();

        for _ in 0..max_iter {
            if !self.optimize_iterate() {
                break;
            }
        }

        self.compact_nonterminals();
        self.eliminate_unused_nonterm_data();
        self.compute_terminal_data_liveness();
        self.coalesce_terminal_ranges();
        self.collect_terminal_merge_diagnostics();
    }

    pub(super) fn optimize_states(
        &mut self,
        mut states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
    ) -> Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>> {
        // Populate terminal shift push flags before state-level optimizations so bypass/folding
        // passes can inspect and refine `push` without being overwritten later.
        self.compute_terminal_shift_push_flags(&mut states);

        if self.optimize {
            if !self.custom_location {
                self.bypass_reduce_only_states(&mut states);
            }

            // Fold unambiguous auto-generated pure pattern reduce-only
            // states directly into their incoming terminal shifts.
            if !self.glr_foldable.is_empty() {
                self.fold_pattern_reduce_states(&mut states);
            }
        }

        let mut new_states = Self::prune_unreachable_states(states);
        self.mark_used_rules(&new_states);

        if self.optimize {
            self.prune_dead_custom_reduce_actions();
            new_states = Self::minimize_equivalent_states(new_states);
            new_states = Self::compress_linear_shift_chains(new_states);
        }

        new_states
    }
}
