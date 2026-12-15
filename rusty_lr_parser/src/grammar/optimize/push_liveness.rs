//! Per-`(state, terminal)` shift `push` liveness analysis from LR(0) `state.ruleset`.

use rusty_lr_core::Symbol;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;

use super::Grammar;
use super::TerminalClass;

impl Grammar {
    /// Populate terminal shift `push` flags from terminal `data_used` and per-state item
    /// observation liveness.
    ///
    /// When `self.optimize` is true, computes `push` per `(state, terminal)` from the items in
    /// `state.ruleset` whose dot precedes that terminal, avoiding pushing values in states
    /// where no applicable production observes that terminal's semantic data.
    pub(super) fn compute_terminal_shift_push_flags(
        &self,
        states: &mut [IntermediateState<TerminalSymbol<TerminalClass>, usize>],
    ) {
        for state in states {
            for (term, shift_target) in &mut state.shift_goto_map_term {
                if let TerminalSymbol::Terminal(term_class) = *term {
                    if !self.terminal_classes[term_class].data_used {
                        shift_target.push = false;
                    } else if !self.optimize {
                        shift_target.push = true;
                    } else {
                        let expected_sym = Symbol::Terminal(TerminalSymbol::Terminal(term_class));
                        let mut observed = false;
                        for item in &state.ruleset {
                            let Some((nonterm, local_rule_id)) =
                                self.get_rule_by_id(item.production_idx)
                            else {
                                continue;
                            };
                            let rule = &nonterm.rules[local_rule_id];
                            if rule
                                .tokens
                                .get(item.dot)
                                .is_some_and(|t| t.symbol == expected_sym)
                                && self.rule_token_data_observed(rule, item.dot)
                            {
                                observed = true;
                                break;
                            }
                        }
                        shift_target.push = observed;
                    }
                }
            }
        }
    }
}
