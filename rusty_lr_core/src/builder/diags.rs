use crate::production::{LR0ItemRef, ShiftReduceOrder};

use std::collections::BTreeMap;
use std::collections::BTreeSet;

use super::counterexample::{ConflictCounterexample, MAX_COUNTEREXAMPLES_PER_CONFLICT};

/// Coverage across the table cells represented by a diagnostic group.
#[derive(Clone, Copy, Debug, Default)]
pub struct ConflictCoverage {
    pub(crate) attempts: usize,
    /// At least one pair could not be examined or had no representative example.
    pub incomplete: bool,
    /// At least one conflicting cell was conflict-free in every source state.
    pub lalr_merge: bool,
}

impl ConflictCoverage {
    /// No cell in this group required an ordinary pair search.
    pub fn merge_only(self) -> bool {
        self.lalr_merge && self.attempts == 0 && !self.incomplete
    }
}

pub struct DiagnosticCollector<Term, NonTerm = usize> {
    pub enabled: bool,
    /// Run example search and lookahead analysis for reported conflicts.
    pub collect_counterexamples: bool,
    pub reduce_reduce_resolved: BTreeSet<(usize, BTreeSet<usize>, BTreeSet<usize>)>,
    pub reduce_reduce_resolved_terms: BTreeMap<(BTreeSet<usize>, BTreeSet<usize>), BTreeSet<Term>>,
    pub shift_reduce_resolved_shift: BTreeMap<
        (Term, Vec<LR0ItemRef>),
        (
            usize, // shift precedence
            BTreeMap<usize, usize>,
            // (rule, reduce precedence)
        ),
    >,
    pub shift_reduce_resolved_reduce: BTreeMap<
        (Term, Vec<LR0ItemRef>),
        (
            usize, // shift precedence
            BTreeMap<usize, usize>,
            // (rule, reduce precedence)
        ),
    >,
    pub reduce_reduce_conflicts: BTreeMap<Vec<(usize, Vec<LR0ItemRef>)>, BTreeSet<Term>>,
    pub shift_reduce_conflicts:
        BTreeMap<(Term, Vec<LR0ItemRef>, Vec<LR0ItemRef>), BTreeMap<usize, Vec<LR0ItemRef>>>,

    /// DFS exploration order recorded for each unresolved Shift/Reduce conflict key `(term, shift_rules)`.
    pub shift_reduce_orders: BTreeMap<(Term, Vec<LR0ItemRef>), ShiftReduceOrder>,
    /// Counterexamples for unresolved Shift/Reduce conflicts, keyed by `(term, shift_rules)`.
    pub shift_reduce_counterexamples:
        BTreeMap<(Term, Vec<LR0ItemRef>), Vec<ConflictCounterexample<Term, NonTerm>>>,
    /// Counterexamples for unresolved Reduce/Reduce conflicts, keyed by sorted reduce rule indices.
    pub reduce_reduce_counterexamples:
        BTreeMap<Vec<usize>, Vec<ConflictCounterexample<Term, NonTerm>>>,
    pub shift_reduce_coverage: BTreeMap<(Term, Vec<LR0ItemRef>), ConflictCoverage>,
    pub reduce_reduce_coverage: BTreeMap<Vec<usize>, ConflictCoverage>,
    /// Counterexamples for resolved Shift/Reduce conflicts where Shift won.
    pub shift_reduce_resolved_shift_counterexamples:
        BTreeMap<(Term, Vec<LR0ItemRef>), Vec<ConflictCounterexample<Term, NonTerm>>>,
    /// Counterexamples for resolved Shift/Reduce conflicts where Reduce won.
    pub shift_reduce_resolved_reduce_counterexamples:
        BTreeMap<(Term, Vec<LR0ItemRef>), Vec<ConflictCounterexample<Term, NonTerm>>>,
    /// Counterexamples for resolved Reduce/Reduce conflicts (`%dprec`), keyed by `(kept_rules, deleted_rules)`.
    pub reduce_reduce_resolved_counterexamples:
        BTreeMap<(BTreeSet<usize>, BTreeSet<usize>), Vec<ConflictCounterexample<Term, NonTerm>>>,
}

fn push_unique_counterexamples<Term: Eq, NonTerm: Eq>(
    target: &mut Vec<ConflictCounterexample<Term, NonTerm>>,
    incoming: Vec<ConflictCounterexample<Term, NonTerm>>,
) {
    use ConflictCounterexample::*;
    // Retain discovery order unless a more informative example displaces
    // a weaker one. Apply the same limit across all cells in this group.
    let priority = |example: &ConflictCounterexample<Term, NonTerm>| match example {
        Ambiguous { .. } => 2,
        LookaheadConflict { bound: Some(_), .. } => 0,
        LookaheadConflict { .. } => 1,
    };
    for ce in incoming {
        if target.contains(&ce) {
            continue;
        }
        if target.len() == MAX_COUNTEREXAMPLES_PER_CONFLICT {
            let (index, weakest) = target
                .iter()
                .enumerate()
                .rev()
                .min_by_key(|(_, e)| priority(e))
                .unwrap();
            if priority(&ce) <= priority(weakest) {
                continue;
            }
            target.remove(index);
        }
        target.push(ce);
    }
}

impl<Term, NonTerm> DiagnosticCollector<Term, NonTerm> {
    pub fn new(collect: bool) -> Self {
        DiagnosticCollector {
            enabled: collect,
            collect_counterexamples: collect,
            reduce_reduce_resolved: BTreeSet::new(),
            reduce_reduce_resolved_terms: BTreeMap::new(),
            shift_reduce_resolved_shift: BTreeMap::new(),
            shift_reduce_resolved_reduce: BTreeMap::new(),
            shift_reduce_conflicts: BTreeMap::new(),
            reduce_reduce_conflicts: BTreeMap::new(),
            shift_reduce_orders: BTreeMap::new(),
            shift_reduce_coverage: BTreeMap::new(),
            reduce_reduce_coverage: BTreeMap::new(),
            shift_reduce_counterexamples: BTreeMap::new(),
            reduce_reduce_counterexamples: BTreeMap::new(),
            shift_reduce_resolved_shift_counterexamples: BTreeMap::new(),
            shift_reduce_resolved_reduce_counterexamples: BTreeMap::new(),
            reduce_reduce_resolved_counterexamples: BTreeMap::new(),
        }
    }

    /// Collect conflict metadata for trial tables without producing user diagnostics.
    pub fn metadata_only() -> Self {
        Self {
            collect_counterexamples: false,
            ..Self::new(true)
        }
    }

    pub fn add_reduce_reduce_resolved(
        &mut self,
        term: Term,
        max_priority: usize,
        reduce_rules: BTreeSet<usize>,
        removed_rules: BTreeSet<usize>,
    ) where
        Term: Ord,
    {
        if self.enabled {
            self.reduce_reduce_resolved_terms
                .entry((reduce_rules.clone(), removed_rules.clone()))
                .or_default()
                .insert(term);
            self.reduce_reduce_resolved
                .insert((max_priority, reduce_rules, removed_rules));
        }
    }

    pub fn add_shift_reduce_resolved_shift(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        shift_precedence: usize,
        mut reduce_rules: BTreeMap<usize, usize>,
    ) where
        Term: Ord,
    {
        if self.enabled {
            let value = self
                .shift_reduce_resolved_shift
                .entry((term, shift_rules))
                .or_default();
            value.0 = shift_precedence;
            value.1.append(&mut reduce_rules);
        }
    }

    pub fn add_shift_reduce_resolved_reduce(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        shift_precedence: usize,
        mut reduce_rules: BTreeMap<usize, usize>,
    ) where
        Term: Ord,
    {
        if self.enabled {
            let value = self
                .shift_reduce_resolved_reduce
                .entry((term, shift_rules))
                .or_default();
            value.0 = shift_precedence;
            value.1.append(&mut reduce_rules);
        }
    }

    pub fn add_shift_reduce_conflict(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        shift_rules_backtrace: Vec<LR0ItemRef>,
        mut reduce_rules: BTreeMap<usize, Vec<LR0ItemRef>>,
    ) where
        Term: Ord,
    {
        if self.enabled {
            self.shift_reduce_conflicts
                .entry((term, shift_rules, shift_rules_backtrace))
                .or_default()
                .append(&mut reduce_rules);
        }
    }

    pub fn update_reduce_reduce_conflict(
        &mut self,
        reduce_rules: Vec<(usize, Vec<LR0ItemRef>)>,
        term: Term,
    ) where
        Term: Ord,
    {
        if self.enabled {
            self.reduce_reduce_conflicts
                .entry(reduce_rules)
                .or_default()
                .insert(term);
        }
    }

    pub(crate) fn record_shift_reduce_order(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        order: ShiftReduceOrder,
    ) where
        Term: Ord,
    {
        if self.enabled {
            // Preserve ReduceFirst conservatively if the same conflict key appears in multiple states.
            let entry = self.shift_reduce_orders.entry((term, shift_rules));
            entry
                .and_modify(|existing| {
                    if order == ShiftReduceOrder::ReduceFirst {
                        *existing = ShiftReduceOrder::ReduceFirst;
                    }
                })
                .or_insert(order);
        }
    }

    pub(crate) fn add_shift_reduce_counterexamples(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        counterexamples: Vec<ConflictCounterexample<Term, NonTerm>>,
    ) where
        Term: Ord,
        NonTerm: Eq,
    {
        if self.enabled && !counterexamples.is_empty() {
            let target = self
                .shift_reduce_counterexamples
                .entry((term, shift_rules))
                .or_default();
            push_unique_counterexamples(target, counterexamples);
        }
    }

    pub(crate) fn add_reduce_reduce_counterexamples(
        &mut self,
        reduce_rule_ids: Vec<usize>,
        counterexamples: Vec<ConflictCounterexample<Term, NonTerm>>,
    ) where
        Term: Eq,
        NonTerm: Eq,
    {
        if self.enabled && !counterexamples.is_empty() {
            let target = self
                .reduce_reduce_counterexamples
                .entry(reduce_rule_ids)
                .or_default();
            push_unique_counterexamples(target, counterexamples);
        }
    }

    pub(crate) fn add_shift_reduce_resolved_shift_counterexamples(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        counterexamples: Vec<ConflictCounterexample<Term, NonTerm>>,
    ) where
        Term: Ord,
        NonTerm: Eq,
    {
        if self.enabled && !counterexamples.is_empty() {
            let target = self
                .shift_reduce_resolved_shift_counterexamples
                .entry((term, shift_rules))
                .or_default();
            push_unique_counterexamples(target, counterexamples);
        }
    }

    pub(crate) fn add_shift_reduce_resolved_reduce_counterexamples(
        &mut self,
        term: Term,
        shift_rules: Vec<LR0ItemRef>,
        counterexamples: Vec<ConflictCounterexample<Term, NonTerm>>,
    ) where
        Term: Ord,
        NonTerm: Eq,
    {
        if self.enabled && !counterexamples.is_empty() {
            let target = self
                .shift_reduce_resolved_reduce_counterexamples
                .entry((term, shift_rules))
                .or_default();
            push_unique_counterexamples(target, counterexamples);
        }
    }

    pub(crate) fn add_reduce_reduce_resolved_counterexamples(
        &mut self,
        kept_rules: BTreeSet<usize>,
        deleted_rules: BTreeSet<usize>,
        counterexamples: Vec<ConflictCounterexample<Term, NonTerm>>,
    ) where
        Term: Eq,
        NonTerm: Eq,
    {
        if self.enabled && !counterexamples.is_empty() {
            let target = self
                .reduce_reduce_resolved_counterexamples
                .entry((kept_rules, deleted_rules))
                .or_default();
            push_unique_counterexamples(target, counterexamples);
        }
    }
}
