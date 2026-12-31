//! Single-rule, single-symbol unit production elimination (`A -> B`) and
//! dead `custom_reduce_actions` pruning.

use rusty_lr_core::Symbol;
use std::collections::BTreeMap;

use super::super::CustomSingleReduceAction;
use super::Grammar;
use super::TerminalClass;
use crate::error::Info;
use crate::nonterminal_info::ReduceAction;
use crate::utils;

type SymbolId = Symbol<rusty_lr_core::TerminalSymbol<TerminalClass>, usize>;

#[derive(Clone)]
enum ResolveState {
    Resolving,
    Cyclic,
    Resolved(SymbolId, Vec<usize>),
}

struct UnitCandidate {
    totoken: SymbolId,
    pre_chains: Vec<usize>,
    custom_action: Option<CustomSingleReduceAction>,
    can_defer_action: bool,
}

impl Grammar {
    /// Overapproximate LR(0) states by grouping kernels with the same incoming
    /// symbol. Every non-initial item with a nonzero dot has that symbol just
    /// before the dot. The augmented productions supply the virtual starts.
    /// Expanding each group once avoids building another LR automaton.
    fn guard_unit_candidates(&self, candidates: &mut [Option<UnitCandidate>]) {
        let mut kernels = BTreeMap::new();
        for nt in &self.nonterminals {
            for rule in &nt.rules {
                for (i, pair) in rule.tokens.windows(2).enumerate() {
                    kernels
                        .entry(pair[0].symbol)
                        .or_insert_with(Vec::new)
                        .push((pair[1].symbol, i + 2 == rule.tokens.len()));
                }
            }
        }

        // A prefix before a nonterminal can expose a recursive optional.
        // Normalization splices the present child into the caller. Follow
        // nested optionals and transparent aliases so this cannot move a
        // rejection past a sibling or its recovery point.
        let mut prefixes = Vec::new();
        for (&symbol, uses) in &kernels {
            if let Symbol::NonTerminal(id) = symbol
                && uses
                    .iter()
                    .any(|(next, _)| matches!(next, Symbol::NonTerminal(_)))
            {
                prefixes.push(id);
            }
        }
        let mut seen = vec![false; self.nonterminals.len()];
        while let Some(id) = prefixes.pop() {
            if std::mem::replace(&mut seen[id], true) {
                continue;
            }
            let nt = &self.nonterminals[id];
            if nt.nonterm_type
                == Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            {
                for rule in &nt.rules {
                    if let Some(item) = rule.tokens.first()
                        && let Symbol::NonTerminal(child) = item.symbol
                    {
                        if let Some(c) = &mut candidates[child] {
                            c.can_defer_action = false;
                        }
                        prefixes.push(child);
                    }
                }
            } else if let Some(c) = &candidates[id]
                && c.custom_action.is_none()
                && c.pre_chains.is_empty()
                && let Symbol::NonTerminal(child) = c.totoken
            {
                prefixes.push(child);
            }
        }

        for mut pending in kernels.into_values() {
            // Count distinct items expecting each symbol. Closure adds a
            // production at dot zero only once, even with several callers.
            let mut uses = BTreeMap::new();
            while let Some((symbol, last)) = pending.pop() {
                let count = uses.entry(symbol).or_insert(0);
                *count += 1;
                if let Symbol::NonTerminal(nt) = symbol {
                    if let Some(candidate) = &mut candidates[nt] {
                        // An action runs in the parent after substitution. The
                        // parent must reduce immediately, before a sibling,
                        // another branch, or recovery can observe the delay.
                        candidate.can_defer_action &= last && *count == 1;
                    }
                    if *count == 1 {
                        for rule in &self.nonterminals[nt].rules {
                            if let Some(first) = rule.tokens.first() {
                                pending.push((first.symbol, rule.tokens.len() == 1));
                            }
                        }
                    }
                }
            }

            // For A -> B, goto(B) must contain only A -> B . in this
            // context. Otherwise substituting B can put previously separate
            // parents in competition and let %dprec discard a valid path.
            for &symbol in uses.keys() {
                if let Symbol::NonTerminal(nt) = symbol
                    && let Some(candidate) = &candidates[nt]
                    && uses[&candidate.totoken] > 1
                {
                    candidates[nt] = None;
                }
            }
        }
    }

    fn resolve_unit_chain(
        &mut self,
        nt_id: usize,
        candidates: &mut [Option<UnitCandidate>],
        resolved: &mut [Option<ResolveState>],
    ) -> Option<(SymbolId, Vec<usize>)> {
        match &resolved[nt_id] {
            Some(ResolveState::Resolving) | Some(ResolveState::Cyclic) => {
                resolved[nt_id] = Some(ResolveState::Cyclic);
                return None;
            }
            Some(ResolveState::Resolved(sym, chain)) => {
                return Some((*sym, chain.clone()));
            }
            None => {}
        }

        let cand = candidates[nt_id].as_ref()?;
        let totoken = cand.totoken;
        resolved[nt_id] = Some(ResolveState::Resolving);

        let (final_sym, mut chain) = match totoken {
            // Resolving a sibling consumes the candidate but leaves its expansion cached.
            // Reuse it before pruning the intermediate nonterminal.
            Symbol::NonTerminal(next_nt)
                if candidates[next_nt].is_some() || resolved[next_nt].is_some() =>
            {
                match self.resolve_unit_chain(next_nt, candidates, resolved) {
                    Some(res) => res,
                    None => {
                        resolved[nt_id] = Some(ResolveState::Cyclic);
                        return None;
                    }
                }
            }
            _ => (totoken, Vec::new()),
        };

        let cand = candidates[nt_id].take().unwrap();
        // An otherwise silent alias may have acquired an inner action
        // during this very traversal. Keep the alias as its execution point
        // while still substituting the inner chain into its production.
        if !cand.can_defer_action
            && (!chain.is_empty() || !cand.pre_chains.is_empty() || cand.custom_action.is_some())
        {
            resolved[nt_id] = None;
            return Some((Symbol::NonTerminal(nt_id), Vec::new()));
        }
        chain.extend(cand.pre_chains);
        if let Some(custom_action) = cand.custom_action {
            let idx = self.custom_reduce_actions.len();
            self.custom_reduce_actions.push(custom_action);
            chain.push(idx);
        }

        resolved[nt_id] = Some(ResolveState::Resolved(final_sym, chain.clone()));
        Some((final_sym, chain))
    }

    /// Inline non-protected single-rule, single-symbol unit productions `A -> B`
    /// transitively across acyclic chains, preserving custom reduce actions via
    /// `MappedSymbol::reduce_action_chains`.
    pub(super) fn eliminate_unit_productions(&mut self) -> bool {
        let num_nonterms = self.nonterminals.len();
        let preserve = self.cycle_candidates();
        let mut candidates: Vec<Option<UnitCandidate>> = (0..num_nonterms).map(|_| None).collect();

        for (nonterm_id, nonterm) in self.nonterminals.iter().enumerate() {
            if preserve[nonterm_id] || nonterm.is_protected() || nonterm.rules.len() != 1 {
                continue;
            }
            let rule = &nonterm.rules[0];
            if rule.dprec.is_some()
                || rule.prec.is_some()
                || rule.shift_reduce_order.is_some()
                || rule.tokens.len() != 1
            {
                continue;
            }
            let totoken = rule.tokens[0].symbol;
            if totoken == Symbol::NonTerminal(nonterm_id) {
                continue;
            }

            let custom_action = match &rule.reduce_action {
                None | Some(ReduceAction::Identity(_)) => None,
                Some(ReduceAction::Custom(body)) => {
                    // Inlining would bind @$ to the enclosing production,
                    // which may cover more input than the unit production.
                    if rule.reduce_action_contains_ident("__rustylr_location0") {
                        continue;
                    }
                    let output_type = nonterm
                        .ruletype
                        .clone()
                        .or_else(|| body.discarded_type.clone());
                    let mapto = &rule.tokens[0].mapto;
                    let uses_pos_data = rule.reduce_action_contains_ident("__rustylr_data_0");
                    let uses_pos_loc = rule.reduce_action_contains_ident("__rustylr_location_0");
                    let uses_named_data = mapto
                        .as_ref()
                        .is_some_and(|m| rule.reduce_action_contains_ident(m.value().as_str()));
                    let uses_named_loc = mapto.as_ref().is_some_and(|m| {
                        rule.reduce_action_contains_ident(&utils::location_variable_name(
                            m.value().as_str(),
                        ))
                    });
                    if (uses_pos_data && uses_named_data) || (uses_pos_loc && uses_named_loc) {
                        continue;
                    }

                    let location_mapto = if uses_pos_loc {
                        Some("__rustylr_location_0".to_string())
                    } else if uses_named_loc {
                        Some(utils::location_variable_name(
                            mapto.as_ref().unwrap().value().as_str(),
                        ))
                    } else {
                        None
                    };

                    let input_type = if uses_pos_data || uses_named_data {
                        // On a later optimization pass the underlying
                        // symbol may already feed a typed action chain.
                        let ruletype =
                            if let Some(&last) = rule.tokens[0].reduce_action_chains.last() {
                                self.custom_reduce_actions[last].output_type.clone()
                            } else {
                                match totoken {
                                    Symbol::Terminal(_) => Some(self.token_typename.clone()),
                                    Symbol::NonTerminal(i) => self.nonterminals[i].ruletype.clone(),
                                }
                            };
                        let param_name = if uses_pos_data {
                            "__rustylr_data_0".to_string()
                        } else {
                            mapto.as_ref().unwrap().value().clone()
                        };
                        ruletype.map(|ty| (param_name, ty))
                    } else {
                        None
                    };

                    Some(CustomSingleReduceAction {
                        body: body.clone(),
                        input_type,
                        input_location: location_mapto,
                        output_type,
                    })
                }
                Some(
                    ReduceAction::VecInit(_)
                    | ReduceAction::VecPush { .. }
                    | ReduceAction::VecConcat
                    | ReduceAction::VecCollect
                    | ReduceAction::VecEmpty
                    | ReduceAction::OptionSome(_)
                    | ReduceAction::OptionNone
                    | ReduceAction::Tuple(_),
                ) => {
                    // Do not eliminate unit productions with non-identity structured actions;
                    // removing the production would drop its container/wrapper construction.
                    continue;
                }
            };

            candidates[nonterm_id] = Some(UnitCandidate {
                totoken,
                pre_chains: rule.tokens[0].reduce_action_chains.clone(),
                custom_action,
                can_defer_action: true,
            });
        }

        if candidates.iter().all(Option::is_none) {
            return false;
        }
        self.guard_unit_candidates(&mut candidates);
        let mut resolved = vec![None; num_nonterms];
        for nonterm_id in 0..num_nonterms {
            if candidates[nonterm_id].is_some() {
                self.resolve_unit_chain(nonterm_id, &mut candidates, &mut resolved);
            }
        }
        let mut nonterm_replace = BTreeMap::new();
        for (id, state) in resolved.into_iter().enumerate() {
            if let Some(ResolveState::Resolved(symbol, chain)) = state {
                nonterm_replace.insert(id, (symbol, chain));
            }
        }

        if nonterm_replace.is_empty() {
            return false;
        }

        #[cfg(feature = "playground-bindings")]
        self.inline_lists(&nonterm_replace);

        // Replace all occurrences of eliminated non-terminals in remaining rules.
        for (nt_idx, nonterm) in self.nonterminals.iter_mut().enumerate() {
            if nonterm_replace.contains_key(&nt_idx) {
                continue;
            }
            for rule in &mut nonterm.rules {
                for token in &mut rule.tokens {
                    if let Symbol::NonTerminal(nonterm_id) = token.symbol {
                        if let Some((new_sym, custom_reduce_action)) =
                            nonterm_replace.get(&nonterm_id)
                        {
                            token.symbol = *new_sym;
                            let mut new_reduce_chain = custom_reduce_action.clone();
                            new_reduce_chain
                                .append(&mut std::mem::take(&mut token.reduce_action_chains));
                            token.reduce_action_chains = new_reduce_chain;
                        }
                    }
                }
            }
        }

        // Clear eliminated unit non-terminals and record diagnostics.
        for &nonterm_id in nonterm_replace.keys() {
            let nonterm = &mut self.nonterminals[nonterm_id];
            let rules = std::mem::take(&mut nonterm.rules);
            let rule = rules.into_iter().next().unwrap();
            if !nonterm.is_auto_generated() {
                self.infos.push(Info::UnitProductionEliminated {
                    nonterm_name: nonterm.name.clone(),
                    rule_location: rule.location(),
                });
            }
        }

        true
    }

    /// Remove `custom_reduce_actions` not referenced by any used rule and remap indices.
    pub(super) fn prune_dead_custom_reduce_actions(&mut self) {
        if self.custom_reduce_actions.is_empty() {
            return;
        }

        let mut used = vec![false; self.custom_reduce_actions.len()];
        for nonterm in &self.nonterminals {
            for rule in &nonterm.rules {
                if !rule.is_used {
                    continue;
                }
                for token in &rule.tokens {
                    for &idx in &token.reduce_action_chains {
                        used[idx] = true;
                    }
                }
            }
        }

        if used.iter().all(|&u| u) {
            return;
        }

        let mut remap = vec![0usize; self.custom_reduce_actions.len()];
        let mut new_actions = Vec::new();
        for (old_idx, action) in std::mem::take(&mut self.custom_reduce_actions)
            .into_iter()
            .enumerate()
        {
            if used[old_idx] {
                remap[old_idx] = new_actions.len();
                new_actions.push(action);
            }
        }
        self.custom_reduce_actions = new_actions;

        for nonterm in &mut self.nonterminals {
            for rule in &mut nonterm.rules {
                if !rule.is_used {
                    continue;
                }
                for token in &mut rule.tokens {
                    for idx in &mut token.reduce_action_chains {
                        *idx = remap[*idx];
                    }
                }
            }
        }
    }
}
