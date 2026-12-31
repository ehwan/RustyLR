//! GLR normalization. Always eliminate unsafe optional self-loops, then use the
//! validated automaton to guard optional repetition optimizations.

mod choices;

use std::collections::BTreeMap;

use rusty_lr_core::builder::{DiagnosticCollector, State};
use rusty_lr_core::parser::nonterminal::NonTerminalType::Optional;
use rusty_lr_core::production::ShiftReduceOrder;
use rusty_lr_core::{Symbol, TerminalSymbol};

use super::{Grammar, TerminalClass};
use crate::error::Info;
use crate::error::ParseError;
use crate::nonterminal_info::ReduceAction;
use crate::nonterminal_info::Rule;
use crate::parser::location::Location;
use crate::symbol::MappedSymbol;
use crate::utils;

impl Grammar {
    fn is_optional_epsilon_self_loop_candidate(
        &self,
        nonterm_idx: usize,
        local_rule_idx: usize,
    ) -> bool {
        let nonterm = &self.nonterminals[nonterm_idx];
        let rule = &nonterm.rules[local_rule_idx];

        // Only RustyLR-created optional symbols have known branch semantics; user-written
        // nullable productions may contain intentional actions and must not be rewritten.
        if nonterm.nonterm_type
            != Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Optional)
            || !nonterm.is_auto_generated()
            || nonterm.is_protected()
        {
            return false;
        }

        // The dangerous closure edge must come from the empty branch itself.  Non-empty
        // branches consume input and therefore cannot be the zero-progress cycle we are fixing.
        rule.tokens.is_empty()
    }

    fn rule_uses_positional_bison_variables(rule: &Rule) -> bool {
        // Expanding an optional occurrence changes token positions.  Named bindings remain stable,
        // but already-rewritten `$n` or `@n` identifiers would point at the wrong symbol.
        (0..rule.tokens.len()).any(|idx| {
            rule.reduce_action_contains_ident(&format!("__rustylr_data_{idx}"))
                || rule.reduce_action_contains_ident(&format!("__rustylr_location_{idx}"))
        })
    }

    fn can_expand_optional_occurrence(rule: &Rule, token_idx: usize) -> bool {
        let token = &rule.tokens[token_idx];

        // Existing reduce-action chains mean another optimization has semantic work attached to
        // this exact symbol occurrence, so leave it intact instead of guessing how to distribute it.
        if !token.reduce_action_chains.is_empty() {
            return false;
        }

        // Structured pattern actions reference RHS symbols by index; rewriting the RHS shape
        // would require remapping those indices, so keep this conservative pass focused on
        // custom/empty actions.
        if rule
            .reduce_action
            .as_ref()
            .is_some_and(ReduceAction::is_pure_pattern)
        {
            return false;
        }

        if Self::rule_uses_positional_bison_variables(rule) {
            return false;
        }

        if let Some(mapto) = &token.mapto {
            // If the optional's value or location is observed, replacing it with a present/absent
            // structural branch would change the user's reduce action contract.
            if rule.reduce_action_contains_ident(mapto.value().as_str())
                || rule.reduce_action_contains_ident(&utils::location_variable_name(
                    mapto.value().as_str(),
                ))
            {
                return false;
            }
        }

        true
    }

    fn mapped_symbol_pretty_name(&self, token: &MappedSymbol) -> String {
        match token.symbol {
            Symbol::Terminal(term) => self.class_pretty_name_list(term, 5),
            Symbol::NonTerminal(nonterm) => self.nonterm_pretty_name(nonterm),
        }
    }

    pub(super) fn production_pretty_name(
        &self,
        nonterm_idx: usize,
        tokens: &[MappedSymbol],
    ) -> String {
        // Keep this close to the generated grammar comment format so the diagnostic explains the
        // exact table-level rewrite without exposing internal rule ids.
        let lhs = self.nonterm_pretty_name(nonterm_idx);
        // Earlier expansions can leave several internal take markers.
        let rhs = tokens
            .iter()
            .filter_map(|token| match token.symbol {
                Symbol::NonTerminal(id) if Self::take_order(&self.nonterminals[id]).is_some() => {
                    None
                }
                _ => Some(self.mapped_symbol_pretty_name(token)),
            })
            .collect::<Vec<_>>();
        if rhs.is_empty() {
            format!("{lhs} ->")
        } else {
            format!("{lhs} -> {}", rhs.join(" "))
        }
    }

    // Once the empty alternative is expanded into the parent there is no
    // longer a reduction for "skip". Put a zero-width marker before the
    // present branch instead. Reducing now means "take", so reverse the
    // shift/reduce preference. The next symbol must still be consumed.
    fn optional_marker(&mut self, optional: usize) -> usize {
        use rusty_lr_core::parser::nonterminal::NonTerminalType;
        use rusty_lr_core::production::ShiftReduceOrder::{ReduceFirst, ShiftFirst};
        let index = self.nonterminals.len();
        let nt = &self.nonterminals[optional];
        let mut name = format!("__RustyLRTake{index}");
        while self.nonterminals_index.contains_key(&name) {
            name.push('_');
        }
        let mut marker = nt
            .rules
            .iter()
            .find(|rule| rule.tokens.is_empty())
            .unwrap()
            .clone();
        marker.shift_reduce_order = Some(match marker.shift_reduce_order {
            Some(ShiftFirst) => ReduceFirst,
            Some(ReduceFirst) => ShiftFirst,
            None => unreachable!("generated optional has no preference"),
        });
        marker.reduce_action = None;
        self.nonterminals_index.insert(name.clone(), index);
        self.nonterminals.push(super::NonTerminalInfo {
            name: super::Located::new(name, nt.name.location()),
            pretty_name: format!("take({})", nt.pretty_name),
            ruletype: None,
            ruletype_boxed: false,
            rules: vec![marker],
            root_location: nt.root_location,
            protected: false,
            nonterm_type: Some(NonTerminalType::Group),
        });
        index
    }

    // An empty prefix inside the item is fine if the item eventually
    // consumes a token. Reject a left corner that can return to this same
    // decision before that shift. Conflicts are checked on the trial table.
    fn can_mark_take(&self, optional: usize, item: &MappedSymbol) -> bool {
        let Symbol::NonTerminal(root) = item.symbol else {
            return matches!(item.symbol, Symbol::Terminal(TerminalSymbol::Terminal(_)));
        };
        let nullable = self.derivable(false);
        if nullable[root] {
            return false;
        }
        let mut pending = vec![root];
        let mut seen = vec![false; self.nonterminals.len()];
        while let Some(id) = pending.pop() {
            if id == optional {
                return false;
            }
            if std::mem::replace(&mut seen[id], true) {
                continue;
            }
            for rule in &self.nonterminals[id].rules {
                for token in &rule.tokens {
                    match token.symbol {
                        Symbol::Terminal(TerminalSymbol::Terminal(_)) => break,
                        Symbol::Terminal(_) => return false,
                        Symbol::NonTerminal(n) => {
                            pending.push(n);
                            if !nullable[n] {
                                break;
                            }
                        }
                    }
                }
            }
        }
        true
    }

    pub(super) fn take_order(nt: &super::NonTerminalInfo) -> Option<ShiftReduceOrder> {
        use rusty_lr_core::parser::nonterminal::NonTerminalType;
        let [rule] = nt.rules.as_slice() else {
            return None;
        };
        if nt.nonterm_type == Some(NonTerminalType::Group)
            && rule.tokens.is_empty()
            && nt.name.value().starts_with("__RustyLRTake")
        {
            rule.shift_reduce_order
        } else {
            None
        }
    }

    // The other path can start with a reduction instead of a shift, e.g.
    // N -> ε in E -> N '!' 't'. Keep all alternatives and their existing
    // order within each rank. The builder has already resolved precedence.
    pub(super) fn reduction_rank(&self, rule: usize) -> u8 {
        let prod = &self.builder.rules[rule];
        match Self::take_order(&self.nonterminals[prod.rule.lhs]) {
            Some(ShiftReduceOrder::ReduceFirst) => 1,
            Some(ShiftReduceOrder::ShiftFirst) => 3,
            None if prod.shift_reduce_order == Some(ShiftReduceOrder::ReduceFirst) => 0,
            None => 2,
        }
    }

    // Only rank cells containing a marker. Other cells use production
    // order, including when they have a native shift/reduce preference.
    pub(super) fn has_take(&self, mut rules: impl Iterator<Item = usize>) -> bool {
        rules.any(|id| {
            Self::take_order(&self.nonterminals[self.builder.rules[id].rule.lhs]).is_some()
        })
    }

    fn expand_optional_occurrences(&mut self, optional_idx: usize) -> bool {
        let Some(present_token) = self.nonterminals[optional_idx]
            .rules
            .iter()
            .find(|rule| rule.tokens.len() == 1)
            .map(|rule| rule.tokens[0].clone())
        else {
            return false;
        };

        // Unit elimination normally keeps this action on its own symbol.
        // Never let an unexpected delayed action run after a later sibling.
        if !present_token.reduce_action_chains.is_empty() {
            return false;
        }

        let count = self.nonterminals.len();
        let marker = self
            .can_mark_take(optional_idx, &present_token)
            .then(|| self.optional_marker(optional_idx));
        let mut changed = false;
        for nonterm_idx in 0..count {
            // A nested optional must retain one present rule and one
            // absent rule. Inlining a shared P? into (P?)? here would
            // make ε | P | ε. The next expansion would lose a success.
            if self.nonterminals[nonterm_idx].nonterm_type == Some(Optional) {
                continue;
            }

            let old_rules = std::mem::take(&mut self.nonterminals[nonterm_idx].rules);
            let mut new_rules = Vec::with_capacity(old_rules.len());
            for rule in old_rules {
                if !rule
                    .tokens
                    .iter()
                    .any(|token| token.symbol == Symbol::NonTerminal(optional_idx))
                {
                    new_rules.push(rule);
                    continue;
                }

                let mut variants = vec![Rule {
                    tokens: Vec::with_capacity(rule.tokens.len()),
                    ..rule.clone()
                }];
                #[cfg(feature = "playground-bindings")]
                variants[0]
                    .syntax
                    .prepare_optional(self, &rule, optional_idx);
                let mut expanded_this_rule = false;
                let mut can_keep_expanding = true;

                for (token_idx, token) in rule.tokens.iter().enumerate() {
                    if token.symbol != Symbol::NonTerminal(optional_idx) {
                        for variant in &mut variants {
                            variant.tokens.push(token.clone());
                        }
                        continue;
                    }

                    if !Self::can_expand_optional_occurrence(&rule, token_idx) {
                        for variant in &mut variants {
                            variant.tokens.push(token.clone());
                        }
                        can_keep_expanding = false;
                        continue;
                    }

                    // The synthetic marker contributes no location extent.
                    let mut present = present_token.clone();
                    present.mapto = None;
                    present.location = token.location;

                    let mut present_variants = variants.clone();
                    for variant in &mut present_variants {
                        if let Some(marker) = marker {
                            variant.tokens.push(MappedSymbol {
                                symbol: Symbol::NonTerminal(marker),
                                mapto: None,
                                location: token.location,
                                reduce_action_chains: Vec::new(),
                            });
                        }
                        variant.tokens.push(present.clone());
                    }
                    #[cfg(feature = "playground-bindings")]
                    for (absent, taken) in variants.iter_mut().zip(&mut present_variants) {
                        absent.syntax.expand(token.symbol, None);
                        taken.syntax.expand(token.symbol, Some(present.symbol));
                    }
                    variants.extend(present_variants);
                    expanded_this_rule = true;
                }

                if expanded_this_rule && can_keep_expanding {
                    changed = true;
                    self.infos.push(Info::GlrOptionalExpanded {
                        nonterm_name: self.nonterminals[nonterm_idx].name.clone(),
                        rule_location: rule.location(),
                        before: self.production_pretty_name(nonterm_idx, &rule.tokens),
                        after: variants
                            .iter()
                            .map(|variant| {
                                self.production_pretty_name(nonterm_idx, &variant.tokens)
                            })
                            .collect(),
                    });
                    new_rules.extend(variants);
                } else {
                    new_rules.push(rule);
                }
            }

            self.nonterminals[nonterm_idx].rules = new_rules;
        }

        if !changed {
            if marker.is_some() {
                let unused = self.nonterminals.pop().unwrap();
                self.nonterminals_index.remove(unused.name.value());
            }
            return false;
        }
        let still_referenced = self.nonterminals.iter().any(|nonterm| {
            nonterm.rules.iter().any(|rule| {
                rule.tokens
                    .iter()
                    .any(|token| token.symbol == Symbol::NonTerminal(optional_idx))
            })
        });
        if !still_referenced {
            // Once every occurrence has been structurally expanded, the generated helper has no
            // remaining parser role and can be left empty for the normal cleanup path.
            self.nonterminals[optional_idx].rules.clear();
        }

        changed
    }

    fn optional_expansion_error_context(
        &self,
        optional_idx: usize,
    ) -> Option<(Location, String, String)> {
        for nonterm in &self.nonterminals {
            for rule in &nonterm.rules {
                for (token_idx, token) in rule.tokens.iter().enumerate() {
                    if token.symbol != Symbol::NonTerminal(optional_idx) {
                        continue;
                    }

                    let production = self.production_pretty_name(
                        *self.nonterminals_index.get(nonterm.name.value()).unwrap(),
                        &rule.tokens,
                    );
                    let help = format!(
                        "Rewrite `{production}` explicitly into one production without the optional branch and one production with the optional branch present."
                    );

                    if !token.reduce_action_chains.is_empty() {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` has reduce-action chains attached to the optional occurrence"
                            ),
                            help,
                        ));
                    }
                    if matches!(rule.reduce_action, Some(ReduceAction::Identity(_))) {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` uses an identity reduce action whose positional result would change"
                            ),
                            help,
                        ));
                    }
                    if rule
                        .reduce_action
                        .as_ref()
                        .is_some_and(ReduceAction::is_pure_pattern)
                    {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` uses a structured pattern reduce action whose positional indices would change"
                            ),
                            help,
                        ));
                    }
                    if Self::rule_uses_positional_bison_variables(rule) {
                        return Some((
                            rule.location(),
                            format!(
                                "`{production}` uses positional `$n` or `@n` references, so expansion would change token numbering"
                            ),
                            help,
                        ));
                    }
                    if let Some(mapto) = &token.mapto {
                        if rule.reduce_action_contains_ident(mapto.value().as_str()) {
                            return Some((
                                rule.location(),
                                format!(
                                    "`{production}` reads the optional value `{}` in its reduce action",
                                    mapto.value()
                                ),
                                help,
                            ));
                        }
                        if rule.reduce_action_contains_ident(&utils::location_variable_name(
                            mapto.value().as_str(),
                        )) {
                            return Some((
                                rule.location(),
                                format!(
                                    "`{production}` reads the optional location `@{}` in its reduce action",
                                    mapto.value()
                                ),
                                help,
                            ));
                        }
                    }

                    if !Self::can_expand_optional_occurrence(rule, token_idx) {
                        return Some((
                            rule.location(),
                            format!("`{production}` cannot be expanded without changing semantics"),
                            help,
                        ));
                    }
                }
            }
        }
        None
    }

    fn glr_nullable_cycle_error(
        &self,
        state_idx: usize,
        nonterm_idx: usize,
        local_rule_idx: usize,
    ) -> ParseError {
        let nonterm = &self.nonterminals[nonterm_idx];
        let rule = &nonterm.rules[local_rule_idx];
        let nullable_rule = self.production_pretty_name(nonterm_idx, &rule.tokens);

        let default_location = nonterm.root_location.unwrap_or_else(|| rule.location());
        let (location, reason, help) = match nonterm.nonterm_type {
            Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Optional) => {
                self.optional_expansion_error_context(nonterm_idx).unwrap_or_else(|| {
                    (
                        default_location,
                        format!(
                            "`{}` is an optional helper, but no safe occurrence remained for automatic expansion",
                            nonterm.pretty_name
                        ),
                        "Rewrite the optional occurrence explicitly as separate absent and present productions.".to_string(),
                    )
                })
            }
            Some(rusty_lr_core::parser::nonterminal::NonTerminalType::Star) => (
                default_location,
                format!(
                    "`{}` is a zero-or-more repetition helper; `*` denotes an unbounded family of productions and cannot be expanded into a finite replacement here",
                    nonterm.pretty_name
                ),
                "Rewrite the grammar with an explicit non-empty list helper (`P+`) or factor the nullable repetition out of the left-recursive GLR position.".to_string(),
            ),
            _ if nonterm.is_auto_generated() => (
                default_location,
                format!(
                    "`{}` is an auto-generated nullable helper that RustyLR does not know how to expand safely",
                    nonterm.pretty_name
                ),
                "Rewrite the surrounding grammar manually so the nullable helper is not reduced back to the same GLR state without consuming input.".to_string(),
            ),
            _ => (
                rule.location(),
                format!(
                    "`{}` is a user-defined nullable production; RustyLR cannot remove or duplicate its semantic behavior automatically",
                    nullable_rule
                ),
                "Rewrite the grammar manually so this nullable production is not in a GLR reduce cycle, or make the recursive path consume a terminal before returning to the same state.".to_string(),
            ),
        };

        ParseError::GlrNullableReduceCycle {
            location,
            nullable_rule,
            state: state_idx,
            reason,
            help,
        }
    }

    // Check the surviving actions after precedence resolution on both the
    // original and trial tables. A single forced reduction can loop forever.
    fn find_glr_reduction_cycle(
        &self,
        states: &[rusty_lr_core::builder::State<
            rusty_lr_core::TerminalSymbol<super::TerminalClass>,
            usize,
        >],
    ) -> Option<ParseError> {
        for (state_idx, state) in states.iter().enumerate() {
            for reduce_rules in state.reduce_map.values() {
                for &rule_idx in reduce_rules {
                    let Some((nonterm_idx, local_rule_idx)) = self.rule_id_to_indices(rule_idx)
                    else {
                        continue;
                    };
                    if !self.nonterminals[nonterm_idx].rules[local_rule_idx]
                        .tokens
                        .is_empty()
                    {
                        continue;
                    }
                    if state
                        .shift_goto_map_nonterm
                        .get(&nonterm_idx)
                        .is_some_and(|target| *target == state_idx)
                    {
                        return Some(self.glr_nullable_cycle_error(
                            state_idx,
                            nonterm_idx,
                            local_rule_idx,
                        ));
                    }
                }
            }
        }
        self.reduction_cycle(states)
    }

    pub(super) fn normalize_glr_rules(&mut self) -> Result<(), ParseError> {
        #[cfg(feature = "verification")]
        let mut trace = self
            .checker
            .is_some()
            .then(|| super::verification::normalization::Trace::new(self));
        let first_marker = self.nonterminals.len();
        let augmented_idx = *self.nonterminals_index.get(utils::AUGMENTED_NAME).unwrap();
        let mut plain = None;
        // Each expansion handles all eligible uses outside optional
        // definitions. It can expose one inner optional, including one
        // already expanded elsewhere. Each of n initial helpers can thus
        // start a chain of at most n expansions. Allow one final LR build.
        let optionals = self
            .nonterminals
            .iter()
            .filter(|nt| nt.nonterm_type == Some(Optional))
            .count();
        for _ in 0..=optionals.saturating_mul(optionals) {
            let table = self.optional_table(
                augmented_idx,
                (self.nonterminals.len() > first_marker).then_some(first_marker),
            )?;
            let states = &table.states;
            let mut rewrite_target = None;
            'states: for (state_idx, state) in states.iter().enumerate() {
                for reduce_rules in state.reduce_map.values() {
                    for &rule_idx in reduce_rules {
                        let Some((nonterm_idx, local_rule_idx)) = self.rule_id_to_indices(rule_idx)
                        else {
                            continue;
                        };
                        if !self
                            .is_optional_epsilon_self_loop_candidate(nonterm_idx, local_rule_idx)
                        {
                            continue;
                        }
                        if state
                            .shift_goto_map_nonterm
                            .iter()
                            .any(|(nonterm, target)| {
                                *nonterm == nonterm_idx && *target == state_idx
                            })
                        {
                            rewrite_target = Some(nonterm_idx);
                            break 'states;
                        }
                    }
                }
            }

            let Some(optional_idx) = rewrite_target else {
                plain = Some(table);
                break;
            };
            if !self.expand_optional_occurrences(optional_idx) {
                break;
            }
            // The unmarked table owns the exact builder input before expansion.
            #[cfg(feature = "verification")]
            if let Some(trace) = &mut trace {
                trace.expansion(&table.builder, states, &table.collector);
            }
        }

        // A marker is only a search preference. It cannot rescue a cycle
        // or change the actions permitted by precedence or priority.
        let plain = match plain {
            Some(table) => table,
            None => {
                self.discard_takes(first_marker);
                self.optional_table(augmented_idx, None)?
            }
        };
        let choices::Table {
            builder,
            states,
            collector,
        } = if self.nonterminals.len() > first_marker {
            self.select_takes(
                augmented_idx,
                first_marker,
                plain,
                #[cfg(feature = "verification")]
                &mut trace,
            )?
        } else {
            plain
        };
        if let Some(err) = self.find_glr_reduction_cycle(&states) {
            return Err(err);
        }

        // Regrouping preserves source order and Location::join is associative.
        // Only rotate nonempty cores. Moving an empty base across an item
        // could move its start across a gap between tokens.
        if self.optimize {
            let mut blocked = Self::blocked_repetitions(&builder, &states, &collector);
            self.try_left_recursive_repetitions(augmented_idx, &builder, &mut blocked);
            #[cfg(feature = "verification")]
            if let Some(trace) = &mut trace {
                trace.before_rotation(self, &builder, &states, &collector);
            }
            // This set controls folds attached to terminal shifts. Nonterminal
            // lists must wait for the item action and the DFS ownership check.
            use rusty_lr_core::parser::nonterminal::NonTerminalType::{
                Optional, PlusLeft, PlusRight,
            };
            for (idx, nt) in self.nonterminals.iter().enumerate() {
                if !blocked.contains_key(&idx)
                    && nt.is_auto_generated()
                    && !nt.is_protected()
                    && matches!(nt.nonterm_type, Some(PlusLeft | Optional))
                    && nt.rules.iter().all(|r| {
                        r.tokens.iter().all(|t| {
                            matches!(t.symbol, Symbol::Terminal(TerminalSymbol::Terminal(_)))
                                || t.symbol == Symbol::NonTerminal(idx)
                        })
                    })
                {
                    self.glr_foldable.insert(idx);
                }
            }
            blocked.retain(|&idx, _| {
                matches!(
                    self.nonterminals[idx].nonterm_type,
                    Some(PlusLeft | PlusRight)
                )
            });
            self.repetition_barriers = blocked;
        }
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.finish(self);
        }
        Ok(())
    }

    fn blocked_repetitions(
        builder: &rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize>,
        states: &[State<TerminalSymbol<TerminalClass>, usize>],
        diagnostics: &DiagnosticCollector<TerminalSymbol<TerminalClass>>,
    ) -> BTreeMap<usize, &'static str> {
        // A conflicting state blocks every helper in its item set, even if a
        // different production participates in the competing actions.
        let mut blocked = BTreeMap::new();
        let lhs = |id: usize| builder.rules[id].rule.lhs;
        for state in states {
            if state.reduce_map.iter().any(|(term, reductions)| {
                reductions.len() > 1 || state.shift_goto_map_term.contains_key(term)
            }) {
                for item in &state.ruleset {
                    blocked.insert(
                        lhs(item.production_idx),
                        "conflicting actions in a repetition state",
                    );
                }
            } else if state
                .shift_goto_map_term
                .contains_key(&TerminalSymbol::Error)
                || state.reduce_map.contains_key(&TerminalSymbol::Error)
            {
                // Unwinding can stop here even after several more shifts. The
                // entry state (dot zero) remains below the whole repetition.
                for item in state.ruleset.iter().filter(|item| item.dot > 0) {
                    blocked.insert(
                        lhs(item.production_idx),
                        "error recovery inside the repetition",
                    );
                }
            }
        }
        // Precedence resolution can remove items before the final state scan.
        for ((_, shifts), (_, reductions)) in diagnostics
            .shift_reduce_resolved_shift
            .iter()
            .chain(&diagnostics.shift_reduce_resolved_reduce)
        {
            for id in shifts
                .iter()
                .map(|item| item.production_idx)
                .chain(reductions.keys().copied())
            {
                blocked.insert(lhs(id), "conflict resolved by precedence");
            }
        }
        for (_, kept, removed) in &diagnostics.reduce_reduce_resolved {
            for &id in kept.iter().chain(removed) {
                blocked.insert(lhs(id), "conflict resolved by priority");
            }
        }
        blocked
    }

    // An exit preference is observable only at a conflict. Check both automata:
    // moving the reduction earlier can introduce a new conflict on a shared prefix.
    fn try_left_recursive_repetitions(
        &mut self,
        augmented_idx: usize,
        original: &rusty_lr_core::builder::Grammar<TerminalSymbol<TerminalClass>, usize>,
        blocked: &mut BTreeMap<usize, &'static str>,
    ) {
        use rusty_lr_core::parser::nonterminal::NonTerminalType::{PlusLeft, PlusRight};
        let mut changed = Vec::new();
        for idx in 0..self.nonterminals.len() {
            let nt = &self.nonterminals[idx];
            if nt.nonterm_type != Some(PlusRight) || blocked.contains_key(&idx) {
                continue;
            }
            if nt.ruletype.is_some()
                || !nt.is_auto_generated()
                || nt.is_protected()
                || nt.rules.iter().any(|r| {
                    r.reduce_action.is_some()
                        || r.prec.is_some()
                        || r.dprec.is_some()
                        || r.tokens.iter().any(|s| !s.reduce_action_chains.is_empty())
                })
            {
                blocked.insert(idx, "protected rule, value, action or precedence");
                continue;
            }
            let [base, step] = nt.rules.as_slice() else {
                continue;
            };
            let ([item], [first, middle @ .., tail]) =
                (base.tokens.as_slice(), step.tokens.as_slice())
            else {
                continue;
            };
            if middle.len() > 1
                || middle
                    .iter()
                    .any(|s| !matches!(s.symbol, Symbol::Terminal(TerminalSymbol::Terminal(_))))
            {
                blocked.insert(idx, "regrouping requires at most one terminal separator");
                continue;
            }
            if first.symbol != item.symbol || tail.symbol != Symbol::NonTerminal(idx) {
                continue;
            }
            match item.symbol {
                Symbol::Terminal(TerminalSymbol::Terminal(_)) => {}
                // Discarding a value at this use site (Item!+) does not guarantee
                // that Item has no stored value. Reducing earlier would drop it
                // before the next action runs. Require progress even with a separator.
                Symbol::NonTerminal(n) if self.retains_value(n) => {
                    blocked.insert(idx, "item retains a semantic value");
                    continue;
                }
                Symbol::NonTerminal(n) if matches!(original.firsts.get(&n), Some((_, false))) => {}
                _ => {
                    blocked.insert(idx, "item is not guaranteed to consume input");
                    continue;
                }
            }
            let nt = &mut self.nonterminals[idx];
            changed.push((idx, nt.rules[0].shift_reduce_order.take()));
            nt.rules[1].tokens.reverse();
            #[cfg(feature = "playground-bindings")]
            nt.rules[1].syntax.reverse();
            nt.nonterm_type = Some(PlusLeft);
        }
        // Removing a candidate can change which items share a state. Recheck
        // the remaining batch once and fall back if it still conflicts.
        for attempt in 0..2 {
            if changed.is_empty() {
                return;
            }
            let mut builder = self.create_builder_from_current_rules();
            let mut trial = DiagnosticCollector::metadata_only();
            let result = if self.lalr {
                builder.build_lalr(augmented_idx, &mut trial)
            } else {
                builder.build(augmented_idx, &mut trial)
            };
            let trial_blocked = result
                .ok()
                .filter(|g| self.find_glr_reduction_cycle(&g.states).is_none())
                .map(|g| Self::blocked_repetitions(&builder, &g.states, &trial));
            if let Some(set) = &trial_blocked {
                if changed.iter().all(|(idx, _)| !set.contains_key(idx)) {
                    blocked.extend(set);
                    return;
                }
            }
            changed.retain(|&(idx, order)| {
                if attempt == 0
                    && trial_blocked
                        .as_ref()
                        .is_some_and(|set| !set.contains_key(&idx))
                {
                    return true;
                }
                // Rejected candidates revert to right recursion, so they
                // cannot participate in the terminal fold pass below.
                blocked.insert(idx, "left-recursive trial failed safety checks");
                let nt = &mut self.nonterminals[idx];
                nt.rules[0].shift_reduce_order = order;
                nt.rules[1].tokens.reverse();
                #[cfg(feature = "playground-bindings")]
                nt.rules[1].syntax.reverse();
                nt.nonterm_type = Some(PlusRight);
                false
            });
        }
    }
}
