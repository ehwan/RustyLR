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
//!    - [`lookahead_merge`]: prove extra lookaheads dead and split unsafe classes.
//!    - [`shift_chain`]: compress maximal linear terminal-shift chains into `IntermediateChain` states.

use proc_macro2::TokenStream;
use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::nonterminal::NonTerminalType;
use rusty_lr_core::parser::state::IntermediateState;

use super::Grammar;
use super::TerminalClass;
#[cfg(feature = "verification")]
use super::verification::StatePass;
use crate::nonterminal_info::Rule;

mod data_liveness;
#[cfg(feature = "certificate-data")]
pub(super) mod evidence;
mod lookahead_merge;
mod pattern_fold;
mod pruning;
mod push_liveness;
mod shift_chain;
mod state_bypass;
mod state_minimize;
mod terminal_merge;
mod unit_elim;

impl Grammar {
    pub(super) fn ruletype_key(ruletype: &TokenStream, boxed: bool) -> (String, bool) {
        // Token boundaries and whitespace inside literals are significant.
        // TokenStream renders a generic argument boundary as either
        // "> ," or ">,". Ignore that spacing outside literals and macros.
        let ty = ruletype.to_string();
        let ty = if ty.contains(['"', '!']) {
            ty
        } else {
            ty.replace("> ,", ">,")
        };
        (ty, boxed)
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
        rule.reads_token_data(token_idx)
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
    fn optimize_iterate(
        &mut self,
        #[cfg(feature = "verification")] trace: &mut Option<evidence::Trace>,
    ) -> bool {
        let merged = self.merge_equivalent_terminal_classes();
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.after(self, "terminal");
        }
        let Some(mut something_changed) = merged else {
            // Duplicate rule (reduce/reduce conflict) detected during terminal partitioning;
            // stop optimization early without modifying remaining passes.
            return false;
        };
        something_changed |= self.prune_unreachable_nonterminals();
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.after(self, "reach");
        }
        something_changed |= self.prune_unproductive_nonterminals();
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.after(self, "productive");
        }
        // Unit reductions preserve the child location by construction.
        something_changed |= self.eliminate_unit_productions();
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.after(self, "unit");
        }
        something_changed
    }

    fn optimize_data_liveness(&mut self) {
        #[cfg(feature = "verification")]
        let required = self
            .checker
            .is_some()
            .then(|| super::verification::values::Requirements::capture(self));
        self.eliminate_unused_nonterm_data();
        self.compute_terminal_data_liveness();
        #[cfg(feature = "verification")]
        if let Some(required) = required {
            self.record_certificate("values", required.payload(self));
        }
    }

    // An empty terminal set lowers to a helper with no productions. Drop
    // alternatives that depend on it before LR closure or compaction.
    // A nullable wrapper can still derive its empty alternative.
    pub(super) fn prune_empty_terminal_sets(&mut self) -> bool {
        self.nonterminals
            .iter()
            .any(|nt| nt.rules.is_empty() && nt.nonterm_type == Some(NonTerminalType::TerminalSet))
            && self.prune_unproductive_nonterminals()
    }

    pub fn optimize(&mut self, max_iter: usize) {
        // Do not prune an invalid entry point. create_builder reports the
        // original start symbol to the caller, including under %optimize none.
        if !self.optimize || self.validate_starts().is_err() {
            return;
        }

        #[cfg(all(test, feature = "verification-tests"))]
        let start = self.evidence.borrow().len();
        self.optimize_data_liveness();

        #[cfg(feature = "verification")]
        let mut trace = self.checker.is_some().then(|| evidence::Trace::new(self));
        // Terminal merging can stop as soon as it sees duplicate rules.
        // Never let compaction remap a reference to an empty helper.
        if self.prune_empty_terminal_sets() {
            #[cfg(feature = "verification")]
            if let Some(trace) = &mut trace {
                trace.after(self, "productive");
            }
        }
        for _ in 0..max_iter {
            if !self.optimize_iterate(
                #[cfg(feature = "verification")]
                &mut trace,
            ) {
                break;
            }
        }

        self.compact_nonterminals();
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.finish(self);
        }
        self.optimize_data_liveness();
        self.coalesce_terminal_ranges();
        self.collect_terminal_merge_diagnostics();
        #[cfg(all(test, feature = "verification-tests"))]
        self.verify_grammar(start);
    }

    pub(super) fn optimize_states(
        &mut self,
        mut states: Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>>,
        #[cfg(feature = "verification")] collector: &rusty_lr_core::builder::DiagnosticCollector<
            TerminalSymbol<TerminalClass>,
        >,
    ) -> Vec<IntermediateState<TerminalSymbol<TerminalClass>, usize>> {
        #[cfg(feature = "verification")]
        let raw = self
            .checker
            .is_some()
            .then(|| super::verification::normalization::raw(self, &states, collector));
        // Populate terminal shift push flags before state-level optimizations so bypass/folding
        // passes can inspect and refine `push` without being overwritten later.
        self.compute_terminal_shift_push_flags(&mut states);

        if self.optimize {
            self.bypass_reduce_only_states(&mut states);
        }
        #[cfg(feature = "verification")]
        if let Some(raw) = raw {
            self.record_certificate(
                "early",
                serde_json::json!({
                    "raw": raw,
                    "bypassed": states.iter().map(super::certificate::row).collect::<Vec<_>>(),
                }),
            );
        }
        if self.optimize {
            // Fold unambiguous auto-generated pure pattern reduce-only
            // states directly into their incoming terminal shifts.
            if !self.glr_foldable.is_empty() {
                self.fold_pattern_reduce_states(&mut states);
            }
        }

        #[cfg(feature = "verification")]
        let input = self.checker.is_some().then(|| states.clone());
        let mut new_states = self.prune_unreachable_states(states);
        #[cfg(feature = "verification")]
        if let Some(input) = input {
            self.certify(StatePass::Prune, input, &new_states);
        }
        self.mark_used_rules(&new_states);
        self.lookahead_savings = 0;
        self.lookahead_guards.clear();
        self.class_continuations = None;
        self.shift_block = None;

        if self.optimize {
            self.prune_dead_custom_reduce_actions();
            #[cfg(feature = "verification")]
            let input = self.checker.is_some().then(|| new_states.clone());
            new_states = Self::minimize_equivalent_states(new_states);
            #[cfg(feature = "verification")]
            if let Some(input) = input {
                self.certify(StatePass::Minimize, input, &new_states);
            }

            // A smaller quotient can break a linear chain or widen a dense
            // span. Compare the actual final layouts before committing it.
            let proposals = self.lookahead_candidates(&new_states);
            #[cfg(feature = "verification")]
            let mut input = self.checker.is_some().then(|| new_states.clone());
            new_states = Self::compress_linear_shift_chains(new_states);
            if !proposals.is_empty() {
                let limit = self.lookup_bytes(&new_states);
                let best = proposals
                    .into_iter()
                    .filter_map(|merged| {
                        let candidate = Self::compress_linear_shift_chains(merged.rows.clone());
                        if candidate.len() >= new_states.len() {
                            return None;
                        }
                        let bytes = self.lookup_bytes(&candidate);
                        if bytes > limit {
                            return None;
                        }
                        let guards = merged.guarded_cells(&candidate)?;
                        Some((merged, candidate, bytes, guards))
                    })
                    .min_by_key(|(_, rows, bytes, guards)| (rows.len(), *bytes, guards.len()));
                if let Some((_merged, candidate, _, guards)) = best {
                    self.lookahead_savings = new_states.len() - candidate.len();
                    self.lookahead_guards = guards;
                    #[cfg(feature = "verification")]
                    if let Some(before) = input.take() {
                        self.certify(StatePass::Merge, before, &_merged.rows);
                        input = Some(_merged.rows);
                    }
                    new_states = candidate;
                }
            }
            // Include any bijective renumbering in the compression witness.
            self.class_continuations = self.arrange_continuations(&mut new_states);
            self.shift_block = self.arrange_shift_block(&mut new_states);
            #[cfg(feature = "verification")]
            if let Some(input) = input {
                self.certify(StatePass::Compress, input, &new_states);
            }
        }

        new_states
    }
}
