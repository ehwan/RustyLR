use std::cmp::Ordering;
use std::collections::BTreeMap;
use std::collections::BTreeSet;
use std::collections::VecDeque;
use std::fmt::Debug;
use std::hash::Hash;
use std::vec::Vec;

use super::BuildError;
use super::DiagnosticCollector;
use super::State;
use super::States;
use super::counterexample::{
    Lr0Fallback, MAX_COUNTEREXAMPLES_PER_CONFLICT, StatePrefixes, analyze_resolved_reduce_reduce,
    analyze_resolved_shift_reduce, analyze_unresolved,
};
use crate::TerminalSymbol;
use crate::hash::HashMap;
use crate::production::*;
use crate::symbol::Symbol;

/// Lookaheads for one nonterminal in the closure of an origin nonterminal.
/// A nullable path also carries the origin's state-specific lookaheads.
#[derive(Debug, Clone)]
struct ExpandCache<Term> {
    lookaheads: BTreeSet<Term>,
    include_origin_lookaheads: bool,
}

enum ResolvedSite<Term> {
    ShiftReduceShift {
        state_id: usize,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        removed_reduces: Vec<usize>,
    },
    ShiftReduceReduce {
        state_id: usize,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        kept_reduces: Vec<usize>,
    },
    ReduceReduce {
        state_id: usize,
        term: Term,
        kept_rules: BTreeSet<usize>,
        deleted_rules: BTreeSet<usize>,
    },
}

#[derive(Debug, Clone)]
pub struct Rule<Term, NonTerm> {
    pub rule: Production<Term, NonTerm>,
    /// for reduce/reduce conflict resolving
    pub priority: usize,
    /// preferred shift/reduce exploration order for unresolved conflicts in DFS GLR
    pub shift_reduce_order: Option<ShiftReduceOrder>,
}

/// A struct for Context Free Grammar and DFA construction
#[derive(Debug, Clone)]
pub struct Grammar<Term, NonTerm> {
    /// set of production rules
    pub rules: Vec<Rule<Term, NonTerm>>,

    // A synthetic optional take stands for a path that used to start
    // with a shift. It must not participate in rule-priority pruning.
    optional_takes: BTreeSet<usize>,

    /// FIRST terminals and nullability for each nonterminal with productions,
    /// including those unreachable from the augmented start.
    pub firsts: HashMap<NonTerm, (BTreeSet<Term>, bool)>,

    /// rules for each nonterminals
    pub(crate) rules_map: HashMap<NonTerm, Vec<usize>>,

    expand_cache: HashMap<NonTerm, Vec<(NonTerm, ExpandCache<Term>)>>,

    /// Set to `Some(Vec::new())` to retain confirmed production pairs from
    /// unresolved conflict reports before display sampling. Replaced on each
    /// build. Missing evidence does not establish unambiguity.
    pub confirmed_ambiguities: Option<Vec<super::ConfirmedAmbiguity<Term>>>,
    /// Set to `Some(Default::default())` to retain every reduce/reduce
    /// lookahead with a confirmed ambiguity per diagnostic group, including
    /// confirmations omitted from the display sample. Replaced on each build.
    pub reduce_ambiguities: Option<super::ReduceAmbiguities<Term>>,

    /// precedence level for each terminal symbol
    pub precedence_levels: HashMap<Term, usize>,

    /// precedence type for each precedence level
    pub precedence_types: Vec<Option<Associativity>>,
}

impl<Term, NonTerm> Grammar<TerminalSymbol<Term>, NonTerm> {
    pub fn new() -> Self {
        Grammar {
            rules: Vec::new(),
            optional_takes: BTreeSet::new(),
            firsts: Default::default(),
            rules_map: Default::default(),
            expand_cache: Default::default(),
            confirmed_ambiguities: None,
            reduce_ambiguities: None,

            precedence_levels: Default::default(),
            precedence_types: Vec::new(),
        }
    }

    /// add new production rule for given nonterminal 'name'
    pub fn add_rule(
        &mut self,
        name: NonTerm,
        rule: Vec<Symbol<TerminalSymbol<Term>, NonTerm>>,
        precedence: Precedence,
        priority: usize,
    ) -> usize
    where
        NonTerm: Copy + Hash + Eq,
    {
        self.add_rule_with_shift_reduce_order(name, rule, precedence, priority, None)
    }

    /// add new production rule with an optional preferred shift/reduce exploration order for DFS GLR
    pub fn add_rule_with_shift_reduce_order(
        &mut self,
        name: NonTerm,
        rule: Vec<Symbol<TerminalSymbol<Term>, NonTerm>>,
        precedence: Precedence,
        priority: usize,
        shift_reduce_order: Option<ShiftReduceOrder>,
    ) -> usize
    where
        NonTerm: Copy + Hash + Eq,
    {
        let index = self.rules.len();
        self.rules_map.entry(name).or_default().push(index);
        let rule = Rule {
            rule: Production {
                lhs: name,
                rhs: rule,
                precedence,
            },
            priority,
            shift_reduce_order,
        };
        self.rules.push(rule);
        index
    }

    /// Add the empty decision before a present item during optional expansion.
    #[doc(hidden)]
    pub fn add_optional_take(&mut self, lhs: NonTerm, order: ShiftReduceOrder)
    where
        NonTerm: Copy + Hash + Eq,
    {
        let id = self.add_rule_with_shift_reduce_order(
            lhs,
            Vec::new(),
            Precedence::None,
            0,
            Some(order),
        );
        self.optional_takes.insert(id);
    }

    // Apply %dprec only to real reductions, in both LR and LALR tables.
    // Diagnostics name the winners and losers of that comparison only.
    fn apply_priority(
        &self,
        rules: &mut BTreeSet<usize>,
    ) -> Option<(usize, BTreeSet<usize>, BTreeSet<usize>)> {
        if rules.len() < 2 {
            return None;
        }
        let priority = rules
            .difference(&self.optional_takes)
            .map(|&id| self.rules[id].priority)
            .max()?;
        let deleted: BTreeSet<_> = rules
            .difference(&self.optional_takes)
            .filter(|&&id| self.rules[id].priority != priority)
            .copied()
            .collect();
        if deleted.is_empty() {
            return None;
        }
        rules.retain(|id| !deleted.contains(id));
        let kept = rules.difference(&self.optional_takes).copied().collect();
        Some((priority, kept, deleted))
    }

    // A synthetic take must not reverse a pre-existing shift/reduce
    // preference on the same token. Within each group ReduceFirst wins.
    fn resolve_shift_reduce_order(&self, reduce_rules: &BTreeSet<usize>) -> ShiftReduceOrder {
        let mut regular = None;
        let mut take = None;
        for &id in reduce_rules {
            let Some(order) = self.rules[id].shift_reduce_order else {
                continue;
            };
            let pref = if self.optional_takes.contains(&id) {
                &mut take
            } else {
                &mut regular
            };
            if pref.is_none() || order == ShiftReduceOrder::ReduceFirst {
                *pref = Some(order);
            }
        }
        regular.or(take).unwrap_or(ShiftReduceOrder::ReduceFirst)
    }

    fn populate_shift_reduce_orders(&self, states: &mut [State<TerminalSymbol<Term>, NonTerm>])
    where
        Term: Copy + Ord,
    {
        for state in states {
            state.shift_reduce_orders.clear();
            for (&term, reduce_rules) in &state.reduce_map {
                if state.shift_goto_map_term.contains_key(&term) {
                    let order = self.resolve_shift_reduce_order(reduce_rules);
                    state.shift_reduce_orders.insert(term, order);
                }
            }
        }
    }

    /// false if precedence already exists and different
    pub fn add_precedence(&mut self, term: TerminalSymbol<Term>, level: usize) -> bool
    where
        Term: Hash + Eq,
    {
        if let Some(old) = self.precedence_levels.insert(term, level) {
            if old != level {
                return false;
            }
        }
        true
    }

    /// error if different reduce type is assigned to same terminal symbol
    pub fn set_precedence_types(&mut self, types: Vec<Option<Associativity>>) {
        self.precedence_types = types;
    }

    /// search for every production rules with name 'name'
    fn search_rules(
        &self,
        name: NonTerm,
    ) -> Result<&[usize], BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        NonTerm: Hash + Eq,
    {
        match self.rules_map.get(&name) {
            Some(rules) => Ok(rules),
            None => Err(BuildError::RuleNotFound(name)),
        }
    }

    /// Compute FIRST and nullability for every production, including unreachable ones.
    fn calculate_first(&mut self)
    where
        Term: Copy + Ord,
        NonTerm: Hash + Eq + Copy,
    {
        // Only the prefix before the first terminal can contribute nonterminals.
        // Register potential dependencies even when nullability is still unknown.
        let mut users: HashMap<NonTerm, Vec<usize>> = HashMap::default();
        for (idx, rule) in self.rules.iter().enumerate() {
            for symbol in &rule.rule.rhs {
                let Symbol::NonTerminal(child) = symbol else {
                    break;
                };
                users.entry(*child).or_default().push(idx);
            }
        }

        let mut pending: VecDeque<_> = (0..self.rules.len()).collect();
        let mut queued = vec![true; self.rules.len()];
        while let Some(idx) = pending.pop_front() {
            queued[idx] = false;
            let rule = &self.rules[idx].rule;
            // Keep nullability visible to left recursion. Reading an empty
            // set for the LHS is safe because its union with itself adds nothing.
            let (terms, empty) = self.firsts.entry(rule.lhs).or_default();
            let mut first = std::mem::take(terms);
            let old_len = first.len();
            let was_nullable = *empty;
            // A referenced nonterminal may not have been visited yet. Stop
            // there until it contributes a terminal or becomes nullable.
            let nullable = self.extend_first(&rule.rhs, &mut first).unwrap_or(false);
            let changed = first.len() != old_len || (nullable && !was_nullable);
            self.firsts
                .insert(rule.lhs, (first, nullable || was_nullable));
            if changed && let Some(dependents) = users.get(&rule.lhs) {
                for &id in dependents {
                    if !queued[id] {
                        queued[id] = true;
                        pending.push_back(id);
                    }
                }
            }
        }
    }

    /// For each origin, propagate FIRST of the suffix after the leading
    /// nonterminal. All productions of the same nonterminal share these sets.
    fn calculate_expand_cache(&mut self) -> Result<(), BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Ord + Copy,
        NonTerm: Hash + Eq + Copy,
    {
        for (&origin, productions) in &self.rules_map {
            let mut closure = HashMap::default();
            closure.insert(
                origin,
                ExpandCache {
                    lookaheads: BTreeSet::new(),
                    include_origin_lookaheads: true,
                },
            );
            let mut pending: BTreeSet<_> = productions.iter().copied().collect();
            while !pending.is_empty() {
                for id in std::mem::take(&mut pending) {
                    let rule = &self.rules[id].rule;
                    let Some(Symbol::NonTerminal(child)) = rule.rhs.first() else {
                        continue;
                    };
                    let current = &closure[&rule.lhs];
                    let (lookaheads, nullable) =
                        self.lookahead(&rule.rhs[1..], &current.lookaheads)?;
                    let inherit = nullable && current.include_origin_lookaheads;
                    if let Some(target) = closure.get_mut(child) {
                        let before = target.lookaheads.len();
                        target.lookaheads.extend(lookaheads);
                        if before == target.lookaheads.len()
                            && (!inherit || target.include_origin_lookaheads)
                        {
                            continue;
                        }
                        target.include_origin_lookaheads |= inherit;
                    } else {
                        // Even an empty set needs a first visit for its own suffixes.
                        closure.insert(
                            *child,
                            ExpandCache {
                                lookaheads,
                                include_origin_lookaheads: inherit,
                            },
                        );
                    }
                    pending.extend(self.search_rules(*child)?);
                }
            }
            self.expand_cache
                .insert(origin, closure.into_iter().collect());
        }
        Ok(())
    }

    /// Add FIRST of a sequence to the destination and return its nullability.
    fn extend_first(
        &self,
        symbols: &[Symbol<TerminalSymbol<Term>, NonTerm>],
        terms: &mut BTreeSet<TerminalSymbol<Term>>,
    ) -> Result<bool, BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Ord + Copy,
        NonTerm: Copy + Hash + Eq,
    {
        for symbol in symbols {
            match symbol {
                Symbol::Terminal(term) => {
                    terms.insert(*term);
                    return Ok(false);
                }
                Symbol::NonTerminal(child) => {
                    let (first, nullable) = self
                        .firsts
                        .get(child)
                        .ok_or(BuildError::RuleNotFound(*child))?;
                    terms.extend(first);
                    if !nullable {
                        return Ok(false);
                    }
                }
            }
        }
        Ok(true)
    }

    /// Compute FIRST of a suffix followed by the incoming lookaheads.
    fn lookahead(
        &self,
        suffix: &[Symbol<TerminalSymbol<Term>, NonTerm>],
        incoming: &BTreeSet<TerminalSymbol<Term>>,
    ) -> Result<(BTreeSet<TerminalSymbol<Term>>, bool), BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Ord + Copy,
        NonTerm: Copy + Hash + Eq,
    {
        let mut terms = BTreeSet::new();
        let nullable = self.extend_first(suffix, &mut terms)?;
        if nullable {
            if terms.is_empty() {
                return Ok((incoming.clone(), true));
            }
            terms.extend(incoming);
        }
        Ok((terms, nullable))
    }

    /// Expand a kernel to its LR(1) closure.
    fn expand(
        &self,
        rules: &mut ItemSet<TerminalSymbol<Term>>,
    ) -> Result<(), BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Copy + Ord,
        NonTerm: Copy + Hash + Eq,
    {
        // FIRST(β L) distributes over unions of incoming lookaheads L.
        // Combine paths before copying the result to the dot-zero items.
        let mut predictions: HashMap<NonTerm, BTreeSet<_>> = HashMap::default();
        for (item, incoming) in &rules.items {
            let rule = &self.rules[item.production_idx].rule;
            if let Some(Symbol::NonTerminal(origin)) = rule.rhs.get(item.dot) {
                let (lookaheads, _) = self.lookahead(&rule.rhs[item.dot + 1..], incoming)?;
                for (child, cache) in &self.expand_cache[origin] {
                    // Building from sorted unions keeps large sets compact when
                    // they are cloned for every production and stored in states.
                    let mut terms = if cache.include_origin_lookaheads {
                        lookaheads.union(&cache.lookaheads).copied().collect()
                    } else {
                        cache.lookaheads.clone()
                    };
                    predictions.entry(*child).or_default().append(&mut terms);
                }
            }
        }
        for (child, lookaheads) in predictions {
            for &production_idx in &self.rules_map[&child] {
                rules.add(
                    LR0ItemRef {
                        production_idx,
                        dot: 0,
                    },
                    lookaheads.clone(),
                );
            }
        }
        Ok(())
    }

    /// in certain state (with ruleset),
    /// given a subset of ruleset (which is `rules`),
    /// add other rules in `ruleset` that is related to `rules`
    fn expand_backward(&self, rules: &mut Vec<LR0ItemRef>, ruleset: &BTreeSet<LR0ItemRef>)
    where
        Term: PartialEq + Copy,
        NonTerm: Copy + PartialEq + Ord,
    {
        let mut zero_shifted: BTreeSet<_> = rules
            .iter()
            .filter_map(|rule| {
                if rule.dot == 0 {
                    Some(self.rules[rule.production_idx].rule.lhs)
                } else {
                    None
                }
            })
            .collect();
        let mut next_zeros = BTreeSet::new();
        let mut inserted: BTreeSet<_> = rules.iter().copied().collect();
        loop {
            let mut changed = false;
            next_zeros.clear();
            for &nonterm in zero_shifted.iter() {
                // if rule is shifted = 0, which is newly added rule,
                // search for the rule that brings this rule to this state
                // and add that rule to the `rules`
                for &rule in ruleset.iter().filter(|&rule_ref| {
                    self.rules[rule_ref.production_idx]
                        .rule
                        .rhs
                        .get(rule_ref.dot)
                        == Some(&Symbol::NonTerminal(nonterm))
                }) {
                    if inserted.insert(rule) {
                        changed = true;
                        rules.push(rule);
                        if rule.dot == 0 {
                            next_zeros.insert(self.rules[rule.production_idx].rule.lhs);
                        }
                    }
                }
            }
            std::mem::swap(&mut zero_shifted, &mut next_zeros);
            if !changed {
                break;
            }
        }
    }

    /// Follows the representative predecessor path to the start of a reduction.
    /// An incomplete path cannot provide a diagnostic backtrace.
    fn reduction_backtrace(
        &self,
        production_idx: usize,
        mut state_id: usize,
        predecessors: &[usize],
        states: &[State<TerminalSymbol<Term>, NonTerm>],
    ) -> Vec<LR0ItemRef>
    where
        Term: PartialEq + Copy,
        NonTerm: Copy + PartialEq + Ord,
    {
        for _ in &self.rules[production_idx].rule.rhs {
            if state_id == usize::MAX {
                return Vec::new();
            }
            state_id = predecessors[state_id];
        }
        if state_id == usize::MAX {
            return Vec::new();
        }

        let mut backtrace = vec![LR0ItemRef {
            production_idx,
            dot: 0,
        }];
        self.expand_backward(&mut backtrace, &states[state_id].ruleset);
        backtrace
    }

    fn populate_resolved_counterexamples(
        &self,
        augmented_name: NonTerm,
        states: &[State<TerminalSymbol<Term>, NonTerm>],
        resolved_sites: &[ResolvedSite<TerminalSymbol<Term>>],
        diags: &mut DiagnosticCollector<TerminalSymbol<Term>, NonTerm>,
    ) where
        Term: Ord + Copy + Hash,
        NonTerm: Copy + Ord + Hash,
    {
        if !diags.enabled || !diags.collect_counterexamples || resolved_sites.is_empty() {
            return;
        }
        let prefixes = StatePrefixes::compute(states);
        let mut lr0 = Lr0Fallback::new(self, augmented_name);

        for site in resolved_sites {
            match site {
                ResolvedSite::ShiftReduceShift {
                    state_id,
                    term,
                    shift_rules,
                    removed_reduces,
                } => {
                    let key = (*term, shift_rules.clone());
                    if diags
                        .shift_reduce_resolved_shift_counterexamples
                        .get(&key)
                        .is_some_and(|v| v.len() >= MAX_COUNTEREXAMPLES_PER_CONFLICT)
                    {
                        continue;
                    }
                    let shift_rule_ids: Vec<usize> =
                        shift_rules.iter().map(|r| r.production_idx).collect();
                    let ces = analyze_resolved_shift_reduce(
                        self,
                        &mut lr0,
                        &prefixes,
                        augmented_name,
                        *state_id,
                        *term,
                        &shift_rule_ids,
                        removed_reduces,
                        true,
                    );
                    diags.add_shift_reduce_resolved_shift_counterexamples(
                        *term,
                        shift_rules.clone(),
                        ces,
                    );
                }
                ResolvedSite::ShiftReduceReduce {
                    state_id,
                    term,
                    shift_rules,
                    kept_reduces,
                } => {
                    let key = (*term, shift_rules.clone());
                    if diags
                        .shift_reduce_resolved_reduce_counterexamples
                        .get(&key)
                        .is_some_and(|v| v.len() >= MAX_COUNTEREXAMPLES_PER_CONFLICT)
                    {
                        continue;
                    }
                    let shift_rule_ids: Vec<usize> =
                        shift_rules.iter().map(|r| r.production_idx).collect();
                    let ces = analyze_resolved_shift_reduce(
                        self,
                        &mut lr0,
                        &prefixes,
                        augmented_name,
                        *state_id,
                        *term,
                        &shift_rule_ids,
                        kept_reduces,
                        false,
                    );
                    diags.add_shift_reduce_resolved_reduce_counterexamples(
                        *term,
                        shift_rules.clone(),
                        ces,
                    );
                }
                ResolvedSite::ReduceReduce {
                    state_id,
                    term,
                    kept_rules,
                    deleted_rules,
                } => {
                    let key = (kept_rules.clone(), deleted_rules.clone());
                    if diags
                        .reduce_reduce_resolved_counterexamples
                        .get(&key)
                        .is_some_and(|v| v.len() >= MAX_COUNTEREXAMPLES_PER_CONFLICT)
                    {
                        continue;
                    }
                    let kept_vec: Vec<usize> = kept_rules.iter().copied().collect();
                    let deleted_vec: Vec<usize> = deleted_rules.iter().copied().collect();
                    let ces = analyze_resolved_reduce_reduce(
                        self,
                        &mut lr0,
                        &prefixes,
                        augmented_name,
                        *state_id,
                        *term,
                        &kept_vec,
                        &deleted_vec,
                    );
                    diags.add_reduce_reduce_resolved_counterexamples(
                        kept_rules.clone(),
                        deleted_rules.clone(),
                        ces,
                    );
                }
            }
        }
    }

    /// check for any shift/reduce or reduce/reduce conflicts and report them to `diags`.
    fn check_conflicts(
        &mut self,
        augmented_name: NonTerm,
        states: &[State<TerminalSymbol<Term>, NonTerm>],
        conflicts_before_merge: &BTreeMap<usize, BTreeSet<TerminalSymbol<Term>>>,
        diags: &mut DiagnosticCollector<TerminalSymbol<Term>, NonTerm>,
    ) where
        Term: Ord + Copy + Hash,
        NonTerm: Copy + PartialEq + Ord + Hash,
    {
        if !diags.enabled {
            return;
        }
        let mut from = vec![usize::MAX; states.len()];
        for (state_id, state) in states.iter().enumerate() {
            for &next_state in state
                .shift_goto_map_term
                .values()
                .chain(state.shift_goto_map_nonterm.values())
            {
                from[next_state] = from[next_state].min(state_id);
            }
        }
        // A production pair may occur in several contexts. Suppression
        // previews need the full group key, without additional shift replays.
        let mut ambiguities = self.reduce_ambiguities.take();
        let mut analysis = super::counterexample::ConflictAnalysis::new(self, states);
        let mut prefixes: Option<StatePrefixes<TerminalSymbol<Term>, NonTerm>> = None;

        for (state_id, state) in states.iter().enumerate() {
            for (&term, reduce_rules) in state.reduce_map.iter() {
                // The map unions conflicts from every source state. Even one
                // original conflict on this token rules out a merge-only diagnosis.
                // A missing map entry means this state was never merged.
                let introduced = conflicts_before_merge
                    .get(&state_id)
                    .is_some_and(|original| !original.contains(&term));
                if let Some(&next_shift_state) = state.shift_goto_map_term.get(&term) {
                    // check if this can be resolved by operator precedence
                    if self.precedence_levels.contains_key(&term)
                        && reduce_rules
                            .iter()
                            .all(|&rule| self.rules[rule].rule.precedence.is_some())
                    {
                        continue;
                    }

                    if diags.suppressed_shifts.contains(&term) {
                        continue;
                    }
                    let shift_rules: Vec<_> =
                        states[next_shift_state].unshifted_ruleset().collect();
                    let mut shift_rules_backtrace = shift_rules.clone();
                    self.expand_backward(&mut shift_rules_backtrace, &states[state_id].ruleset);
                    let reduce_rule_ids: Vec<usize> = reduce_rules.iter().copied().collect();
                    let reduce_rules_bt = reduce_rules
                        .iter()
                        .map(|&rule| {
                            let backtrace = self.reduction_backtrace(rule, state_id, &from, states);
                            (rule, backtrace)
                        })
                        .collect();
                    let order = state
                        .shift_reduce_orders
                        .get(&term)
                        .copied()
                        .unwrap_or(ShiftReduceOrder::ReduceFirst);
                    diags.record_shift_reduce_order(term, shift_rules.clone(), order);

                    if diags.collect_counterexamples {
                        let evidence = diags
                            .shift_evidence
                            .entry((term, shift_rules.clone(), shift_rules_backtrace.clone()))
                            .or_default();
                        if evidence.shift_order.is_none() || order == ShiftReduceOrder::ReduceFirst
                        {
                            evidence.shift_order = Some(order);
                        }
                        let coverage = &mut evidence.coverage;
                        if introduced {
                            coverage.lalr_merge = true;
                        } else {
                            let pfx =
                                prefixes.get_or_insert_with(|| StatePrefixes::compute(states));
                            let shift_rule_ids: Vec<usize> =
                                shift_rules.iter().map(|r| r.production_idx).collect();
                            let ces = analyze_unresolved(
                                &mut analysis,
                                self,
                                states,
                                pfx,
                                augmented_name,
                                state_id,
                                term,
                                Some((&shift_rule_ids, order)),
                                &reduce_rule_ids,
                                coverage,
                            );
                            evidence.record(term, ces.clone());
                            diags.add_shift_reduce_counterexamples(term, shift_rules.clone(), ces);
                        }
                    }

                    diags.add_shift_reduce_conflict(
                        term,
                        shift_rules,
                        shift_rules_backtrace,
                        reduce_rules_bt,
                    );
                } else if reduce_rules.len() > 1 {
                    if diags.suppressed_reductions.contains(&term) {
                        continue;
                    }
                    let reduce_rule_ids: Vec<usize> = reduce_rules.iter().copied().collect();
                    let reduce_rules: Vec<_> = reduce_rules
                        .iter()
                        .map(|&rule| {
                            let backtrace = self.reduction_backtrace(rule, state_id, &from, states);
                            (rule, backtrace)
                        })
                        .collect();
                    if diags.collect_counterexamples {
                        let evidence = diags
                            .reduce_evidence
                            .entry(reduce_rules.clone())
                            .or_default();
                        let coverage = &mut evidence.coverage;
                        if introduced {
                            coverage.lalr_merge = true;
                        } else {
                            let pfx =
                                prefixes.get_or_insert_with(|| StatePrefixes::compute(states));
                            let ces = analyze_unresolved(
                                &mut analysis,
                                self,
                                states,
                                pfx,
                                augmented_name,
                                state_id,
                                term,
                                None,
                                &reduce_rule_ids,
                                coverage,
                            );
                            if evidence.record(term, ces.clone())
                                && let Some(groups) = &mut ambiguities
                            {
                                groups.entry(reduce_rules.clone()).or_default().insert(term);
                            }
                            diags.add_reduce_reduce_counterexamples(reduce_rule_ids, ces);
                        }
                    }

                    diags.update_reduce_reduce_conflict(reduce_rules, term);
                }
            }
        }
        self.confirmed_ambiguities = analysis.into_confirmed();
        self.reduce_ambiguities = ambiguities;
    }

    /// build full LR(1) parser table from given grammar
    fn build_full(
        &mut self,
        augmented_name: NonTerm,
        diags: &mut DiagnosticCollector<TerminalSymbol<Term>, NonTerm>,
    ) -> Result<States<TerminalSymbol<Term>, NonTerm>, BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Copy + Ord + Hash,
        NonTerm: Copy + Hash + Ord,
    {
        if let Some(confirmed) = &mut self.confirmed_ambiguities {
            confirmed.clear();
        }
        if let Some(groups) = &mut self.reduce_ambiguities {
            groups.clear();
        }
        self.calculate_first();
        self.calculate_expand_cache()?;

        // add main augmented rule
        let augmented_rule_set = {
            let augmented_rules = self.search_rules(augmented_name)?;

            if augmented_rules.is_empty() {
                return Err(BuildError::NoAugmented);
            }

            let mut augmented_rules_set = ItemSet::new();
            for rule in augmented_rules.iter() {
                augmented_rules_set.items.insert(
                    LR0ItemRef {
                        production_idx: *rule,
                        dot: 0,
                    },
                    BTreeSet::new(),
                );
            }
            augmented_rules_set
        };

        let mut states = Vec::new();
        let mut state_map = BTreeMap::new();
        let mut resolved_sites = Vec::new();
        let main_state = self.build_recursive(
            augmented_rule_set,
            &mut states,
            &mut state_map,
            diags,
            &mut resolved_sites,
        )?;
        if main_state != 0 {
            panic!("main state is not 0");
        }

        self.populate_shift_reduce_orders(&mut states);
        self.populate_resolved_counterexamples(augmented_name, &states, &resolved_sites, diags);

        Ok(States { states })
    }

    /// build minimal-LR(1) parser table from given grammar
    pub fn build(
        &mut self,
        augmented_name: NonTerm,
        diags: &mut DiagnosticCollector<TerminalSymbol<Term>, NonTerm>,
    ) -> Result<States<TerminalSymbol<Term>, NonTerm>, BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Copy + Ord + Hash,
        NonTerm: Copy + Hash + Ord,
    {
        // build full LR(1) parser table first
        let mut states = self.build_full(augmented_name, diags)?.states;

        // building minimal LR(1)
        // now merge some states into LALR form, but without conflicts
        let mut core_map: BTreeMap<_, Vec<_>> = BTreeMap::new();
        for (state_id, state) in states.iter().enumerate() {
            core_map
                .entry(state.ruleset.clone())
                .or_default()
                .push(state_id);
        }

        let mut merged_count = 0;
        loop {
            let mut merged = false;
            let mut merge_into = BTreeMap::new();
            for state_ids in core_map.values_mut() {
                /*
                mergeing states A and B
                state A and B can be merged if
                new conflicts are not created by merging them

                shift map
                A  AB  B

                reduce map
                a  ab  b

                AB must be equal
                ab must be equal

                B \cup a must be null )
                A \cup b must be null ) => merging must not make new conflict
                */
                for i in 0..state_ids.len() {
                    if state_ids[i] == usize::MAX {
                        continue;
                    }
                    for j in i + 1..state_ids.len() {
                        if state_ids[j] == usize::MAX {
                            continue;
                        }
                        let state_a = &states[state_ids[i]];
                        let state_b = &states[state_ids[j]];
                        let mut valid = true;

                        // check shift nonterm map
                        for (&shift_nonterm_a, &state_id_a) in state_a.shift_goto_map_nonterm.iter()
                        {
                            if let Some(&state_id_b) =
                                state_b.shift_goto_map_nonterm.get(&shift_nonterm_a)
                            {
                                // AB
                                if state_id_a != state_id_b {
                                    valid = false;
                                    break;
                                }
                            }
                        }

                        // check shift map
                        for (&shift_term_a, &state_id_a) in state_a.shift_goto_map_term.iter() {
                            if let Some(&state_id_b) =
                                state_b.shift_goto_map_term.get(&shift_term_a)
                            {
                                // AB
                                if state_id_a != state_id_b {
                                    valid = false;
                                    break;
                                }
                            } else {
                                // A
                                // check if term is in b but not in a
                                if state_b.reduce_map.contains_key(&shift_term_a) {
                                    if state_a.reduce_map.contains_key(&shift_term_a) {
                                        // continue
                                    } else {
                                        valid = false;
                                        break;
                                    }
                                } else {
                                    // continue
                                }
                            }
                        }
                        if !valid {
                            continue;
                        }
                        for (&reduce_term_a, state_ids_a) in state_a.reduce_map.iter() {
                            if let Some(state_ids_b) = state_b.reduce_map.get(&reduce_term_a) {
                                // ab
                                if state_ids_a != state_ids_b {
                                    valid = false;
                                    break;
                                }
                            } else {
                                // A
                                // check if term is in b but not in a
                                if state_b.shift_goto_map_term.contains_key(&reduce_term_a) {
                                    if state_a.shift_goto_map_term.contains_key(&reduce_term_a) {
                                        // continue
                                    } else {
                                        valid = false;
                                        break;
                                    }
                                } else {
                                    // continue
                                }
                            }
                        }
                        if valid {
                            merged_count += 1;
                            merge_into.insert(state_ids[j], state_ids[i]);
                            let mut state_b = std::mem::take(&mut states[state_ids[j]]);
                            state_ids[j] = usize::MAX;
                            let state_a = &mut states[state_ids[i]];
                            state_a
                                .shift_goto_map_term
                                .append(&mut state_b.shift_goto_map_term);
                            state_a
                                .shift_goto_map_nonterm
                                .append(&mut state_b.shift_goto_map_nonterm);
                            state_a.reduce_map.append(&mut state_b.reduce_map);
                            merged = true;
                        }
                    }
                }
                state_ids.retain(|&state_id| state_id != usize::MAX);
            }
            // update state ids
            if merged {
                for state in &mut states {
                    for next_state in state.shift_goto_map_term.values_mut() {
                        if let Some(&new_state) = merge_into.get(next_state) {
                            *next_state = new_state;
                        }
                    }
                    for next_state in state.shift_goto_map_nonterm.values_mut() {
                        if let Some(&new_state) = merge_into.get(next_state) {
                            *next_state = new_state;
                        }
                    }
                }
            } else {
                break;
            }
        }
        let mut new_states = Vec::with_capacity(states.len() - merged_count);
        let mut old_to_new = vec![0; states.len()];
        for (state_id, state) in states.into_iter().enumerate() {
            if state.ruleset.is_empty() {
                continue;
            }
            let new_state_id = new_states.len();
            new_states.push(state);
            old_to_new[state_id] = new_state_id;
        }

        for state in &mut new_states {
            for next_state in state.shift_goto_map_term.values_mut() {
                *next_state = old_to_new[*next_state];
            }
            for next_state in state.shift_goto_map_nonterm.values_mut() {
                *next_state = old_to_new[*next_state];
            }
        }

        states = new_states;
        self.populate_shift_reduce_orders(&mut states);
        self.check_conflicts(augmented_name, &states, &BTreeMap::new(), diags);

        Ok(States { states })
    }

    /// build LALR(1) parser table from given grammar
    pub fn build_lalr(
        &mut self,
        augmented_name: NonTerm,
        diags: &mut DiagnosticCollector<TerminalSymbol<Term>, NonTerm>,
    ) -> Result<States<TerminalSymbol<Term>, NonTerm>, BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Copy + Ord + Hash,
        NonTerm: Copy + Hash + Ord,
    {
        // build full LR(1) parser table first
        let mut states = self.build_full(augmented_name, diags)?.states;

        // building LALR(1)
        // merge every states with same core;
        // but we do have to check for resolving conflicts
        let mut core_map: BTreeMap<_, Vec<_>> = BTreeMap::new();
        for (state_id, state) in states.iter().enumerate() {
            core_map
                .entry(state.ruleset.clone())
                .or_default()
                .push(state_id);
        }

        let mut merge_into = BTreeMap::new();
        let mut conflicts_before_merge = BTreeMap::new();
        for merge_states in core_map.into_values() {
            // Reuse the full LR(1) states before their action sets are unioned.
            // A single pre-existing conflict on this token rules out attributing
            // the whole cell to LALR merging, even if it gains more actions.
            if diags.enabled && diags.collect_counterexamples && merge_states.len() > 1 {
                let mut original = BTreeSet::new();
                for &id in &merge_states {
                    let state = &states[id];
                    for (&term, rules) in &state.reduce_map {
                        if rules.len() > 1
                            || (!rules.is_empty() && state.shift_goto_map_term.contains_key(&term))
                        {
                            original.insert(term);
                        }
                    }
                }
                conflicts_before_merge.insert(merge_states[0], original);
            }
            let mut merge_states = merge_states.into_iter();
            let state_a = merge_states.next().unwrap();
            for state_b in merge_states {
                merge_into.insert(state_b, state_a);

                let mut state_b = std::mem::take(&mut states[state_b]);
                states[state_a]
                    .shift_goto_map_term
                    .append(&mut state_b.shift_goto_map_term);
                states[state_a]
                    .shift_goto_map_nonterm
                    .append(&mut state_b.shift_goto_map_nonterm);
                for (term, mut reduce_rules) in state_b.reduce_map {
                    states[state_a]
                        .reduce_map
                        .entry(term)
                        .or_default()
                        .append(&mut reduce_rules);
                }
            }
        }
        let mut new_states = Vec::with_capacity(states.len() - merge_into.len());
        let mut old_to_new = vec![0; states.len()];
        for (state_id, state) in states.into_iter().enumerate() {
            if merge_into.contains_key(&state_id) {
                continue;
            }
            let new_state_id = new_states.len();
            new_states.push(state);
            old_to_new[state_id] = new_state_id;
        }

        for state in &mut new_states {
            for next_state in state.shift_goto_map_term.values_mut() {
                if let Some(&new_state) = merge_into.get(next_state) {
                    *next_state = new_state;
                }
                *next_state = old_to_new[*next_state];
            }
            for next_state in state.shift_goto_map_nonterm.values_mut() {
                if let Some(&new_state) = merge_into.get(next_state) {
                    *next_state = new_state;
                }
                *next_state = old_to_new[*next_state];
            }
        }
        states = new_states;

        let mut lalr_resolved_sites = Vec::new();
        for (state_id, state) in states.iter_mut().enumerate() {
            // check reduce/reduce conflicts resolving by its priority
            for (&term, reduce_rules) in state.reduce_map.iter_mut() {
                let Some((max_priority, kept_rules, deleted_rules)) =
                    self.apply_priority(reduce_rules)
                else {
                    continue;
                };
                if diags.enabled {
                    lalr_resolved_sites.push(ResolvedSite::ReduceReduce {
                        state_id,
                        term,
                        kept_rules: kept_rules.clone(),
                        deleted_rules: deleted_rules.clone(),
                    });
                }
                diags.add_reduce_reduce_resolved(term, max_priority, kept_rules, deleted_rules);
            }

            // check shift/reduce conflicts resolving
            for (&term, reduce_rules) in state.reduce_map.iter_mut() {
                if !state.shift_goto_map_term.contains_key(&term) {
                    continue;
                };
                let Some(&shift_prec) = self.precedence_levels.get(&term) else {
                    // no precedence for this shift rule
                    continue;
                };

                let mut reduces = BTreeMap::new();
                let mut remove_reduces = BTreeMap::new();
                let mut remove_shift = true;

                for &reduce_rule in reduce_rules.iter() {
                    let reduce_op = self.rules[reduce_rule].rule.precedence;
                    let Precedence::Fixed(reduce_prec) = reduce_op else {
                        // no fixed operator precedence known at this time
                        remove_shift = false;
                        continue;
                    };

                    // compare precedence
                    match reduce_prec.cmp(&shift_prec) {
                        Ordering::Less => {
                            // reduce < shift => remove reduce
                            remove_reduces.insert(reduce_rule, reduce_prec);
                            remove_shift = false;
                        }
                        Ordering::Greater => {
                            // reduce > shift => remove shift, but check other reduce rules
                            reduces.insert(reduce_rule, reduce_prec);
                        }
                        Ordering::Equal => {
                            // reduce == shift => check reduce type
                            match self.precedence_types[reduce_prec] {
                                Some(Associativity::Left) => {
                                    // reduce first => remove shift
                                    reduces.insert(reduce_rule, reduce_prec);
                                }
                                Some(Associativity::Right) => {
                                    // shift first => remove reduce
                                    remove_reduces.insert(reduce_rule, reduce_prec);
                                    remove_shift = false;
                                }
                                None => {
                                    // no reduce type => conflict
                                    reduces.insert(reduce_rule, reduce_prec);
                                    remove_shift = false;
                                }
                            }
                        }
                    }
                }

                let shift_rules: Vec<LR0ItemRef> = state
                    .ruleset
                    .iter()
                    .filter_map(|rule_ref| {
                        if self.rules[rule_ref.production_idx]
                            .rule
                            .rhs
                            .get(rule_ref.dot)
                            == Some(&Symbol::Terminal(term))
                        {
                            Some(*rule_ref)
                        } else {
                            None
                        }
                    })
                    .collect();

                if remove_shift {
                    // remove rules that start with `term`
                    state.shift_goto_map_term.remove(&term);
                    state.ruleset.retain(|rule_ref| {
                        self.rules[rule_ref.production_idx]
                            .rule
                            .rhs
                            .get(rule_ref.dot)
                            != Some(&Symbol::Terminal(term))
                    });
                }

                // remove reduce rules
                for (&remove_reduce, _) in remove_reduces.iter() {
                    reduce_rules.remove(&remove_reduce);
                }

                if !remove_shift && remove_reduces.is_empty() {
                    continue;
                }

                if remove_shift {
                    if diags.enabled {
                        lalr_resolved_sites.push(ResolvedSite::ShiftReduceReduce {
                            state_id,
                            term,
                            shift_rules: shift_rules.clone(),
                            kept_reduces: reduces.keys().copied().collect(),
                        });
                    }
                    diags.add_shift_reduce_resolved_reduce(term, shift_rules, shift_prec, reduces);
                } else {
                    if diags.enabled {
                        lalr_resolved_sites.push(ResolvedSite::ShiftReduceShift {
                            state_id,
                            term,
                            shift_rules: shift_rules.clone(),
                            removed_reduces: remove_reduces.keys().copied().collect(),
                        });
                    }
                    diags.add_shift_reduce_resolved_shift(
                        term,
                        shift_rules,
                        shift_prec,
                        remove_reduces,
                    );
                }
            }
            state
                .reduce_map
                .retain(|_, reduce_rules| !reduce_rules.is_empty());
        }

        self.populate_shift_reduce_orders(&mut states);
        self.populate_resolved_counterexamples(
            augmented_name,
            &states,
            &lalr_resolved_sites,
            diags,
        );
        let conflicts_before_merge = conflicts_before_merge
            .into_iter()
            .map(|(id, terms)| (old_to_new[id], terms))
            .collect();
        self.check_conflicts(augmented_name, &states, &conflicts_before_merge, diags);

        Ok(States { states })
    }

    /// build new state with given production rules
    fn build_recursive(
        &self,
        mut rules: ItemSet<TerminalSymbol<Term>>,
        states: &mut Vec<State<TerminalSymbol<Term>, NonTerm>>,
        state_map: &mut BTreeMap<ItemSet<TerminalSymbol<Term>>, usize>,
        diags: &mut DiagnosticCollector<TerminalSymbol<Term>, NonTerm>,
        resolved_sites: &mut Vec<ResolvedSite<TerminalSymbol<Term>>>,
    ) -> Result<usize, BuildError<TerminalSymbol<Term>, NonTerm>>
    where
        Term: Hash + Ord + Copy,
        NonTerm: Hash + Ord + Copy,
    {
        // expand
        self.expand(&mut rules)?;

        // check if this set of production rules already exists
        if let Some(&state_id) = state_map.get(&rules) {
            return Ok(state_id);
        }

        // new state id
        let state_id = states.len();
        state_map.insert(rules.clone(), state_id);
        states.push(State::new());
        states[state_id].ruleset = rules.items.keys().copied().collect();

        // calculate next shifted rules and reduce rules
        // we don't care about the conflicts here
        let mut next_rules_term = BTreeMap::new();
        let mut next_rules_nonterm = BTreeMap::new();
        let mut reduce_map: BTreeMap<TerminalSymbol<Term>, BTreeSet<usize>> = BTreeMap::new();
        for (mut rule_ref, lookaheads) in rules.items.into_iter() {
            let rule = &self.rules[rule_ref.production_idx].rule;
            match rule.rhs.get(rule_ref.dot) {
                Some(Symbol::Terminal(term)) => {
                    rule_ref.dot += 1;
                    next_rules_term
                        .entry(*term)
                        .or_insert_with(ItemSet::new)
                        .add(rule_ref, lookaheads);
                    // Duplicated rule will be handled in reduce/reduce conflict
                }
                Some(Symbol::NonTerminal(nonterm)) => {
                    rule_ref.dot += 1;
                    next_rules_nonterm
                        .entry(*nonterm)
                        .or_insert_with(ItemSet::new)
                        .add(rule_ref, lookaheads);
                    // Duplicated rule will be handled in reduce/reduce conflict
                }
                None => {
                    for lookahead in lookaheads.into_iter() {
                        reduce_map
                            .entry(lookahead)
                            .or_default()
                            .insert(rule_ref.production_idx);
                    }
                }
            }
        }

        // remove reduce/reduce conflicts by its priority
        for (&term, reduce_rules) in reduce_map.iter_mut() {
            let Some((max_priority, kept_rules, deleted_rules)) = self.apply_priority(reduce_rules)
            else {
                continue;
            };
            if diags.enabled {
                resolved_sites.push(ResolvedSite::ReduceReduce {
                    state_id,
                    term,
                    kept_rules: kept_rules.clone(),
                    deleted_rules: deleted_rules.clone(),
                });
            }
            diags.add_reduce_reduce_resolved(term, max_priority, kept_rules, deleted_rules);
        }

        // check shift/reduce conflicts
        for (&term, reduce_rules) in reduce_map.iter_mut() {
            if !next_rules_term.contains_key(&term) {
                continue;
            };
            let Some(&shift_prec) = self.precedence_levels.get(&term) else {
                // no precedence for this shift rule
                continue;
            };

            // reduce_rule, reduce_prec map
            let mut reduces = BTreeMap::new();
            let mut remove_reduces = BTreeMap::new();
            let mut remove_shift = true;

            for &reduce_rule in reduce_rules.iter() {
                let reduce_op = self.rules[reduce_rule].rule.precedence;
                let Precedence::Fixed(reduce_prec) = reduce_op else {
                    // no fixed operator precedence known at this time
                    remove_shift = false;
                    continue;
                };

                // compare precedence
                match reduce_prec.cmp(&shift_prec) {
                    Ordering::Less => {
                        // reduce < shift => remove reduce
                        remove_reduces.insert(reduce_rule, reduce_prec);
                        remove_shift = false;
                    }
                    Ordering::Greater => {
                        // reduce > shift => remove shift, but check other reduce rules
                        reduces.insert(reduce_rule, reduce_prec);
                    }
                    Ordering::Equal => {
                        // reduce == shift => check reduce type
                        match self.precedence_types[reduce_prec] {
                            Some(Associativity::Left) => {
                                // reduce first => remove shift
                                reduces.insert(reduce_rule, reduce_prec);
                            }
                            Some(Associativity::Right) => {
                                // shift first => remove reduce
                                remove_reduces.insert(reduce_rule, reduce_prec);
                                remove_shift = false;
                            }
                            None => {
                                // no reduce type => conflict
                                reduces.insert(reduce_rule, reduce_prec);
                                remove_shift = false;
                            }
                        }
                    }
                }
            }

            let shift_rules: Vec<LR0ItemRef> = if remove_shift {
                // remove rules that start with `term`
                states[state_id].ruleset.retain(|rule_ref| {
                    self.rules[rule_ref.production_idx]
                        .rule
                        .rhs
                        .get(rule_ref.dot)
                        != Some(&Symbol::Terminal(term))
                });

                next_rules_term
                    .remove(&term)
                    .unwrap()
                    .items
                    .into_keys()
                    .collect()
            } else {
                next_rules_term
                    .get(&term)
                    .unwrap()
                    .items
                    .keys()
                    .copied()
                    .collect()
            };

            // remove reduce rules
            for (&remove_reduce, _) in remove_reduces.iter() {
                reduce_rules.remove(&remove_reduce);
            }

            if !remove_shift && remove_reduces.is_empty() {
                continue;
            }

            if remove_shift {
                if diags.enabled {
                    resolved_sites.push(ResolvedSite::ShiftReduceReduce {
                        state_id,
                        term,
                        shift_rules: shift_rules.clone(),
                        kept_reduces: reduces.keys().copied().collect(),
                    });
                }
                diags.add_shift_reduce_resolved_reduce(term, shift_rules, shift_prec, reduces);
            } else {
                if diags.enabled {
                    resolved_sites.push(ResolvedSite::ShiftReduceShift {
                        state_id,
                        term,
                        shift_rules: shift_rules.clone(),
                        removed_reduces: remove_reduces.keys().copied().collect(),
                    });
                }
                diags.add_shift_reduce_resolved_shift(
                    term,
                    shift_rules,
                    shift_prec,
                    remove_reduces,
                );
            }
        }
        reduce_map.retain(|_, reduce_rules| !reduce_rules.is_empty());

        states[state_id].reduce_map = reduce_map;

        // process next rules with token
        // add shift and goto action
        for (next_term, next_rule_set) in next_rules_term.into_iter() {
            let next_state_id =
                self.build_recursive(next_rule_set, states, state_map, diags, resolved_sites)?;

            states[state_id]
                .shift_goto_map_term
                .insert(next_term, next_state_id);
        }

        for (next_nonterm, next_rule_set) in next_rules_nonterm.into_iter() {
            let next_state_id =
                self.build_recursive(next_rule_set, states, state_map, diags, resolved_sites)?;

            states[state_id]
                .shift_goto_map_nonterm
                .insert(next_nonterm, next_state_id);
        }

        Ok(state_id)
    }
}

impl<Term, NonTerm> Default for Grammar<TerminalSymbol<Term>, NonTerm> {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn item(production_idx: usize, dot: usize) -> LR0ItemRef {
        LR0ItemRef {
            production_idx,
            dot,
        }
    }

    #[test]
    fn first_propagates_nullable_prefixes_and_recursive_dependencies() {
        use Symbol::{NonTerminal as N, Terminal as T};
        use TerminalSymbol::{Error, Terminal as Token, VirtualStart};

        let mut grammar = Grammar::new();
        for (lhs, rhs) in [
            ('S', vec![T(VirtualStart(0)), N('A')]),
            ('S', vec![T(VirtualStart(1)), N('B')]),
            ('A', vec![N('B'), N('B'), T(Error)]),
            ('B', vec![N('B'), T(Token('b'))]),
            ('B', vec![N('C')]),
            ('C', vec![N('B'), T(Token('c'))]),
            ('C', vec![]),
            ('U', vec![N('V')]),
            ('V', vec![]),
            ('D', vec![N('D')]),
        ] {
            grammar.add_rule(lhs, rhs, Precedence::None, 0);
        }
        grammar.calculate_first();
        let expected = HashMap::from_iter([
            (
                'S',
                (BTreeSet::from([VirtualStart(0), VirtualStart(1)]), false),
            ),
            (
                'A',
                (BTreeSet::from([Token('b'), Token('c'), Error]), false),
            ),
            ('B', (BTreeSet::from([Token('b'), Token('c')]), true)),
            ('C', (BTreeSet::from([Token('b'), Token('c')]), true)),
            ('U', (BTreeSet::new(), true)),
            ('V', (BTreeSet::new(), true)),
            ('D', (BTreeSet::new(), false)),
        ]);
        assert_eq!(grammar.firsts, expected);

        // A subsequent build may add a terminal without changing nullability.
        grammar.add_rule('C', vec![T(Token('d'))], Precedence::None, 0);
        grammar.calculate_first();
        assert!(grammar.firsts[&'A'].0.contains(&Token('d')));
    }

    #[test]
    fn expansion_combines_inherited_and_fixed_lookaheads_for_all_alternatives() {
        use Symbol::{NonTerminal as N, Terminal as T};
        use TerminalSymbol::{Eof, Error, Terminal as Token};

        let mut grammar = Grammar::new();
        let mut add = |lhs, rhs| grammar.add_rule(lhs, rhs, Precedence::None, 0);
        let s = add('S', vec![N('A')]);
        let t = add('T', vec![N('B'), T(Error)]);
        add('A', vec![N('B'), T(Token('x'))]);
        add('A', vec![N('C')]);
        add('C', vec![N('B'), N('Z')]);
        add('Z', vec![]);
        add('Z', vec![T(Token('z'))]);
        let b = add('B', vec![N('B'), T(Token('b'))]);
        let empty = add('B', vec![]);
        grammar.calculate_first();
        grammar.calculate_expand_cache().unwrap();

        let mut items = ItemSet::new();
        items.add(item(s, 0), BTreeSet::from([Eof]));
        items.add(item(t, 0), BTreeSet::from([Token('t')]));
        grammar.expand(&mut items).unwrap();
        let expected = BTreeSet::from([Token('b'), Token('x'), Token('z'), Error, Eof]);
        for id in [b, empty] {
            assert_eq!(items.items[&item(id, 0)], expected);
        }
    }

    #[test]
    fn missing_nonterminal_is_not_a_nullable_production() {
        let mut grammar = Grammar::<TerminalSymbol<char>, char>::new();
        grammar.add_rule('S', vec![Symbol::NonTerminal('X')], Precedence::None, 0);
        grammar.calculate_first();
        assert_eq!(grammar.firsts[&'S'], (BTreeSet::new(), false));
        assert!(!grammar.firsts.contains_key(&'X'));
        assert_eq!(
            grammar.calculate_expand_cache(),
            Err(BuildError::RuleNotFound('X'))
        );
    }

    #[test]
    fn conflicts_share_reduction_backtraces() {
        let mut grammar = Grammar::<TerminalSymbol<char>, char>::new();
        let terminal = TerminalSymbol::Terminal('a');
        let a = grammar.add_rule('A', vec![Symbol::Terminal(terminal)], Precedence::None, 0);
        let b = grammar.add_rule('B', vec![Symbol::Terminal(terminal)], Precedence::None, 0);
        let s = grammar.add_rule('S', vec![Symbol::NonTerminal('A')], Precedence::None, 0);
        let t = grammar.add_rule('T', vec![Symbol::NonTerminal('B')], Precedence::None, 0);
        let expected = vec![
            (a, vec![item(a, 0), item(s, 0)]),
            (b, vec![item(b, 0), item(t, 0)]),
        ];

        for has_shift in [false, true] {
            let mut states = vec![State::new(), State::new(), State::new()];
            states[0].ruleset = BTreeSet::from([item(s, 0), item(t, 0)]);
            states[0].shift_goto_map_term.insert(terminal, 1);
            states[1]
                .reduce_map
                .insert(terminal, BTreeSet::from([a, b]));
            if has_shift {
                states[1].shift_goto_map_term.insert(terminal, 2);
                states[2].ruleset.insert(item(a, 1));
            }
            let mut diagnostics = DiagnosticCollector::new(true);
            grammar.check_conflicts('S', &states, &Default::default(), &mut diagnostics);
            if has_shift {
                assert_eq!(diagnostics.shift_reduce_conflicts.len(), 1);
                assert_eq!(
                    diagnostics.shift_reduce_conflicts.values().next().unwrap(),
                    &expected.iter().cloned().collect()
                );
                assert!(diagnostics.reduce_reduce_conflicts.is_empty());
            } else {
                assert_eq!(
                    diagnostics.reduce_reduce_conflicts,
                    BTreeMap::from([(expected.clone(), BTreeSet::from([terminal]))])
                );
                assert!(diagnostics.shift_reduce_conflicts.is_empty());
            }
        }
    }

    #[test]
    fn reduction_backtrace_handles_empty_productions_and_incomplete_paths() {
        let mut grammar = Grammar::<TerminalSymbol<char>, char>::new();
        let empty = grammar.add_rule('E', vec![], Precedence::None, 0);
        let parent = grammar.add_rule('S', vec![Symbol::NonTerminal('E')], Precedence::None, 0);
        let long = grammar.add_rule('L', vec![Symbol::NonTerminal('S'); 2], Precedence::None, 0);
        let mut states = vec![State::new(), State::new()];
        states[0].ruleset.insert(item(parent, 0));
        let predecessors = [usize::MAX, 0];
        assert_eq!(
            grammar.reduction_backtrace(empty, 0, &predecessors, &states),
            vec![item(empty, 0), item(parent, 0)]
        );
        assert!(
            grammar
                .reduction_backtrace(parent, 0, &predecessors, &states)
                .is_empty()
        );
        assert!(
            grammar
                .reduction_backtrace(long, 0, &predecessors, &states)
                .is_empty()
        );
        assert!(
            grammar
                .reduction_backtrace(long, 1, &predecessors, &states)
                .is_empty()
        );
    }

    #[test]
    fn shift_first_terms_populated_for_lr1_and_lalr() {
        use crate::parser::nonterminal::NonTerminal;
        use crate::parser::table::{
            ArrayVec, DenseFlatTables, IntermediateTables, ParserTables, RuleInfo,
            SparseFlatTables, TermActionRef,
        };
        use crate::parser::terminalclass::TerminalClass;

        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        enum TestTerm {
            A,
            B,
            Error,
            Eof,
            Start,
        }

        impl TerminalClass for TestTerm {
            type Term = char;
            const ERROR: Self = TestTerm::Error;
            const EOF: Self = TestTerm::Eof;

            fn from_term(term: &Self::Term) -> Self {
                match term {
                    'a' => TestTerm::A,
                    'b' => TestTerm::B,
                    _ => TestTerm::Error,
                }
            }

            fn from_virtual_start(_branch_idx: u32) -> Self {
                TestTerm::Start
            }

            fn to_usize(&self) -> usize {
                *self as usize
            }

            fn as_str(&self) -> &'static str {
                match self {
                    TestTerm::A => "'a'",
                    TestTerm::B => "'b'",
                    TestTerm::Error => "error",
                    TestTerm::Eof => "eof",
                    TestTerm::Start => "start",
                }
            }
        }

        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        enum TestNonTerm {
            Aug,
            S,
            Rep,
            Alt,
        }

        impl NonTerminal for TestNonTerm {
            fn to_usize(&self) -> usize {
                *self as usize
            }

            fn as_str(&self) -> &'static str {
                match self {
                    TestNonTerm::Aug => "Aug",
                    TestNonTerm::S => "S",
                    TestNonTerm::Rep => "Rep",
                    TestNonTerm::Alt => "Alt",
                }
            }

            fn nonterm_type(&self) -> Option<crate::parser::nonterminal::NonTerminalType> {
                None
            }
        }

        let build_grammar = |rep_order: Option<ShiftReduceOrder>,
                             alt_order: Option<ShiftReduceOrder>| {
            let mut grammar = Grammar::<TerminalSymbol<char>, TestNonTerm>::new();
            let a = Symbol::Terminal(TerminalSymbol::Terminal('a'));
            let start = Symbol::Terminal(TerminalSymbol::VirtualStart(0));
            let eof = Symbol::Terminal(TerminalSymbol::Eof);

            grammar.add_rule(
                TestNonTerm::Aug,
                vec![start, Symbol::NonTerminal(TestNonTerm::S), eof],
                Precedence::None,
                0,
            );
            // S -> Rep 'a' | Alt 'a' | Rep 'b'
            grammar.add_rule(
                TestNonTerm::S,
                vec![Symbol::NonTerminal(TestNonTerm::Rep), a],
                Precedence::None,
                0,
            );
            grammar.add_rule(
                TestNonTerm::S,
                vec![Symbol::NonTerminal(TestNonTerm::Alt), a],
                Precedence::None,
                0,
            );
            // Rep -> 'a' | 'a' Rep  (shift/reduce conflict on 'a')
            grammar.add_rule_with_shift_reduce_order(
                TestNonTerm::Rep,
                vec![a],
                Precedence::None,
                0,
                rep_order,
            );
            grammar.add_rule(
                TestNonTerm::Rep,
                vec![a, Symbol::NonTerminal(TestNonTerm::Rep)],
                Precedence::None,
                0,
            );
            // Alt -> 'a' (shares state with Rep -> 'a' • on lookahead 'a')
            grammar.add_rule_with_shift_reduce_order(
                TestNonTerm::Alt,
                vec![a],
                Precedence::None,
                0,
                alt_order,
            );
            grammar
        };

        let cases = [
            (None, None, ShiftReduceOrder::ReduceFirst),
            (
                Some(ShiftReduceOrder::ShiftFirst),
                None,
                ShiftReduceOrder::ShiftFirst,
            ),
            (
                Some(ShiftReduceOrder::ShiftFirst),
                Some(ShiftReduceOrder::ReduceFirst),
                ShiftReduceOrder::ReduceFirst,
            ),
            (
                Some(ShiftReduceOrder::ShiftFirst),
                Some(ShiftReduceOrder::ShiftFirst),
                ShiftReduceOrder::ShiftFirst,
            ),
        ];

        for (rep_order, alt_order, expected_order) in cases {
            for use_lalr in [false, true] {
                let mut g = build_grammar(rep_order, alt_order);
                let mut diags = DiagnosticCollector::new(true);
                let states = if use_lalr {
                    g.build_lalr(TestNonTerm::Aug, &mut diags).unwrap().states
                } else {
                    g.build(TestNonTerm::Aug, &mut diags).unwrap().states
                };

                let conflict_state = states
                    .iter()
                    .position(|s| {
                        s.shift_goto_map_term
                            .contains_key(&TerminalSymbol::Terminal('a'))
                            && s.reduce_map.contains_key(&TerminalSymbol::Terminal('a'))
                    })
                    .expect("expected a shift/reduce conflict state on 'a'");

                assert_eq!(
                    states[conflict_state]
                        .shift_reduce_orders
                        .get(&TerminalSymbol::Terminal('a'))
                        .copied(),
                    Some(expected_order)
                );

                let map_term = |t: TerminalSymbol<char>| match t {
                    TerminalSymbol::Terminal('a') => TestTerm::A,
                    TerminalSymbol::Terminal('b') => TestTerm::B,
                    TerminalSymbol::Terminal(_) | TerminalSymbol::Error => TestTerm::Error,
                    TerminalSymbol::Eof => TestTerm::Eof,
                    TerminalSymbol::VirtualStart(_) => TestTerm::Start,
                };
                let intermediate_rows: Vec<_> = states
                    .iter()
                    .cloned()
                    .map(|s| {
                        let raw: crate::parser::state::IntermediateState<_, _> = s.into();
                        crate::parser::state::IntermediateState {
                            shift_goto_map_term: raw
                                .shift_goto_map_term
                                .into_iter()
                                .map(|(t, target)| (map_term(t), target))
                                .collect(),
                            shift_goto_map_nonterm: raw.shift_goto_map_nonterm,
                            reduce_map: raw
                                .reduce_map
                                .into_iter()
                                .map(|(t, rules)| (map_term(t), rules))
                                .collect(),
                            shift_first_terms: raw
                                .shift_first_terms
                                .into_iter()
                                .map(map_term)
                                .collect(),
                            chain: None,
                            ruleset: raw.ruleset,
                        }
                    })
                    .collect();
                let rules: Vec<_> = g
                    .rules
                    .iter()
                    .map(|r| RuleInfo {
                        lhs: r.rule.lhs,
                        len: r.rule.rhs.len(),
                    })
                    .collect();

                let sparse: SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8> =
                    IntermediateTables {
                        state_rows: intermediate_rows
                            .iter()
                            .map(|row| crate::parser::state::IntermediateState {
                                shift_goto_map_term: row.shift_goto_map_term.clone(),
                                shift_goto_map_nonterm: row.shift_goto_map_nonterm.clone(),
                                reduce_map: row.reduce_map.clone(),
                                shift_first_terms: row.shift_first_terms.clone(),
                                chain: row.chain.clone(),
                                ruleset: row.ruleset.clone(),
                            })
                            .collect(),
                        rules: rules.clone(),
                    }
                    .into();
                let dense: DenseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8> =
                    IntermediateTables {
                        state_rows: intermediate_rows,
                        rules,
                    }
                    .into();

                for action in [
                    sparse.term_action(conflict_state, TestTerm::A).unwrap(),
                    dense.term_action(conflict_state, TestTerm::A).unwrap(),
                ] {
                    assert_eq!(action.shift_reduce_order(), expected_order);
                    match expected_order {
                        ShiftReduceOrder::ShiftFirst => {
                            assert!(matches!(action, TermActionRef::ShiftThenReduce(_, _)));
                        }
                        ShiftReduceOrder::ReduceFirst => {
                            assert!(matches!(action, TermActionRef::ReduceThenShift(_, _)));
                        }
                    }
                }
            }
        }
    }

    #[test]
    fn flat_tables_ignore_shift_first_terms_for_non_conflict_entries() {
        use crate::parser::nonterminal::NonTerminal;
        use crate::parser::state::IntermediateState;
        use crate::parser::table::{
            ArrayVec, DenseFlatTables, IntermediateShift, IntermediateTables, ParserTables,
            RuleInfo, SparseFlatTables, TermActionRef,
        };
        use crate::parser::terminalclass::TerminalClass;

        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        enum T {
            A,
            B,
            C,
            Error,
            Eof,
            Start,
        }
        impl TerminalClass for T {
            type Term = char;
            const ERROR: Self = T::Error;
            const EOF: Self = T::Eof;
            fn from_term(term: &Self::Term) -> Self {
                match term {
                    'a' => T::A,
                    'b' => T::B,
                    'c' => T::C,
                    _ => T::Error,
                }
            }
            fn from_virtual_start(_: u32) -> Self {
                T::Start
            }
            fn to_usize(&self) -> usize {
                *self as usize
            }
            fn as_str(&self) -> &'static str {
                "t"
            }
        }

        #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
        enum NT {
            S,
        }
        impl NonTerminal for NT {
            fn to_usize(&self) -> usize {
                0
            }
            fn as_str(&self) -> &'static str {
                "S"
            }
            fn nonterm_type(&self) -> Option<crate::parser::nonterminal::NonTerminalType> {
                None
            }
        }

        // State 0 has:
        // - T::A: shift-only (even though listed in shift_first_terms)
        // - T::B: reduce-only (even though listed in shift_first_terms)
        // - T::C: genuine shift/reduce conflict listed in shift_first_terms
        let make_intermediate = || IntermediateTables {
            state_rows: vec![IntermediateState {
                shift_goto_map_term: vec![
                    (T::A, IntermediateShift::new(0, false)),
                    (T::C, IntermediateShift::new(0, false)),
                ],
                shift_goto_map_nonterm: vec![],
                reduce_map: vec![(T::B, vec![0]), (T::C, vec![0])],
                shift_first_terms: vec![T::A, T::B, T::C],
                chain: None,
                ruleset: vec![],
            }],
            rules: vec![RuleInfo { lhs: NT::S, len: 1 }],
        };

        let sparse: SparseFlatTables<T, NT, ArrayVec<u8, 2>, u8> = make_intermediate().into();
        let dense: DenseFlatTables<T, NT, ArrayVec<u8, 2>, u8> = make_intermediate().into();

        for (a, b, c) in [
            (
                sparse.term_action(0, T::A).unwrap(),
                sparse.term_action(0, T::B).unwrap(),
                sparse.term_action(0, T::C).unwrap(),
            ),
            (
                dense.term_action(0, T::A).unwrap(),
                dense.term_action(0, T::B).unwrap(),
                dense.term_action(0, T::C).unwrap(),
            ),
        ] {
            assert!(matches!(a, TermActionRef::Shift(_)));
            assert_eq!(a.shift_reduce_order(), ShiftReduceOrder::ReduceFirst);
            assert!(matches!(b, TermActionRef::Reduce(_)));
            assert_eq!(b.shift_reduce_order(), ShiftReduceOrder::ReduceFirst);
            assert!(matches!(c, TermActionRef::ShiftThenReduce(_, _)));
            assert_eq!(c.shift_reduce_order(), ShiftReduceOrder::ShiftFirst);
        }
    }
}
