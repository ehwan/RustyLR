//! Single-rule, single-symbol unit production elimination (`A -> B`).

use rusty_lr_core::Symbol;
use std::collections::BTreeMap;
use std::collections::BTreeSet;

use super::super::CustomSingleReduceAction;
use super::Grammar;
use crate::error::Info;
use crate::nonterminal_info::ReduceAction;
use crate::utils;

impl Grammar {
    /// Inline non-protected single-rule, single-symbol unit productions `A -> B`,
    /// preserving any custom reduce action via `MappedSymbol::reduce_action_chains`.
    pub(super) fn eliminate_unit_productions(&mut self) -> bool {
        // remove rules that have single production rule and single token
        // e.g. A -> B, then fix all occurrences of A to B
        let mut nonterm_replace = BTreeMap::new();

        // in one optimize iteration, do not allow optimize-chains (e.g. A -> B, B -> C)
        let mut optimize_related_nonterminals = BTreeSet::new();

        for (nonterm_id, nonterm) in self.nonterminals.iter().enumerate() {
            // do not delete protected non-terminals
            if nonterm.is_protected() {
                continue;
            }
            if nonterm.rules.len() != 1 {
                continue;
            }
            let rule = &nonterm.rules[0];
            if rule.dprec.is_some() {
                // this rule has %dprec, so do not optimize
                continue;
            }
            if rule.prec.is_some() {
                // this rule has %prec, so do not optimize
                continue;
            }
            if rule.shift_reduce_order.is_some() {
                // this rule has an explicit shift/reduce exploration order, so do not eliminate it
                continue;
            }
            if rule.tokens.len() != 1 {
                continue;
            }
            if optimize_related_nonterminals.contains(&nonterm_id) {
                continue;
            }
            let totoken = rule.tokens[0].symbol;
            if let Symbol::NonTerminal(to_nonterm_id) = totoken {
                if optimize_related_nonterminals.contains(&to_nonterm_id) {
                    continue;
                }
            }

            if totoken == Symbol::NonTerminal(nonterm_id) {
                // A -> A cycle, do not optimize
                continue;
            }

            let mut reduce_action_chain = rule.tokens[0].reduce_action_chains.clone();

            match &rule.reduce_action {
                None | Some(ReduceAction::Identity(_)) => {}
                Some(ReduceAction::Custom(body)) => {
                    if rule.reduce_action_contains_ident(utils::LOOKAHEAD_PARAMETER_NAME) {
                        continue;
                    }
                    // if this rule has custom reduce action, save it
                    let output_type = nonterm.ruletype.clone();
                    let mapto = &rule.tokens[0].mapto;
                    let location_mapto = if let Some(mapto) = mapto {
                        let location_varname =
                            utils::location_variable_name(mapto.value().as_str());
                        if rule.reduce_action_contains_ident(&location_varname) {
                            Some(location_varname)
                        } else {
                            None
                        }
                    } else {
                        None
                    };

                    let input_type = if let Some(mapto) = mapto {
                        let ruletype = match totoken {
                            Symbol::Terminal(_) => Some(self.token_typename.clone()),
                            Symbol::NonTerminal(to_nonterm_id) => {
                                self.nonterminals[to_nonterm_id].ruletype.clone()
                            }
                        };

                        if let Some(ruletype) = ruletype {
                            if rule.reduce_action_contains_ident(mapto.value().as_str()) {
                                Some((mapto.value().clone(), ruletype))
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    } else {
                        None
                    };
                    let idx = self.custom_reduce_actions.len();
                    self.custom_reduce_actions.push(CustomSingleReduceAction {
                        body: body.clone(),
                        input_type,
                        input_location: location_mapto,
                        output_type,
                    });
                    reduce_action_chain.push(idx);
                }
                Some(
                    ReduceAction::VecInit(_)
                    | ReduceAction::VecPush { .. }
                    | ReduceAction::VecEmpty
                    | ReduceAction::OptionSome(_)
                    | ReduceAction::OptionNone
                    | ReduceAction::Tuple(_),
                ) => {
                    // Do not eliminate unit productions with non-identity structured actions;
                    // removing the production would drop its container/wrapper construction.
                    continue;
                }
            }

            optimize_related_nonterminals.insert(nonterm_id);
            if let Symbol::NonTerminal(to_nonterm_id) = totoken {
                optimize_related_nonterminals.insert(to_nonterm_id);
            }

            nonterm_replace.insert(nonterm_id, (totoken, reduce_action_chain));
        }

        // replace all Symbol::NonTerminal that can be replaced into Symbol::Terminal calculated above
        for nonterm in self.nonterminals.iter_mut() {
            for rule in &mut nonterm.rules {
                for token in &mut rule.tokens {
                    if let Symbol::NonTerminal(nonterm_id) = token.symbol {
                        if let Some((newclass, custom_reduce_action)) =
                            nonterm_replace.get(&nonterm_id)
                        {
                            token.symbol = *newclass;
                            let mut new_reduce_chain = custom_reduce_action.clone();
                            new_reduce_chain
                                .append(&mut std::mem::take(&mut token.reduce_action_chains));
                            token.reduce_action_chains = new_reduce_chain;
                        }
                    }
                }
            }
        }

        let changed = !nonterm_replace.is_empty();
        // delete rules - keys of nonterm_replace
        for &nonterm_id in nonterm_replace.keys() {
            let nonterm = &mut self.nonterminals[nonterm_id];
            let rules = std::mem::take(&mut nonterm.rules);
            let rule = rules.into_iter().next().unwrap();
            // add to diags only if it was not auto-generated
            if !nonterm.is_auto_generated() {
                self.infos.push(Info::UnitProductionEliminated {
                    nonterm_name: nonterm.name.clone(),
                    rule_location: rule.location(),
                });
            }
        }

        changed
    }
}
