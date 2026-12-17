//! Conservative lookahead bounds for one pair of actions in a table cell.
//! A finite bound requires complete coverage. The witness search can
//! discard alternatives because it only reports positive examples.

mod automaton;
mod witness;
use super::{ConflictAction, Grammar, State};
use crate::TerminalSymbol;
use automaton::Automaton;
use std::collections::BTreeSet;
pub use witness::LookaheadWitness;

type Stack = Vec<usize>;
type Frontier = BTreeSet<(Stack, Stack)>;

const TABLE_WORK: usize = 250_000;
const PAIR_WORK: usize = 16_384;
const MAX_STACK: usize = 128;
const MAX_TOKENS: usize = 64;
const SETUP_WORK: usize = 100_000;
const DEEP_TABLE_WORK: usize = 500_000;
const REFINEMENT_WORK: usize = 150_000;
const PROBE_WORK: usize = 2048;
const WITNESS_WORK: usize = 96_000;

enum Stop {
    NeedPredecessor,
    Unknown,
}

type Search<T> = Result<T, Stop>;

// Separate budgets keep deep diagnostics from starving the cheap bound
// pass. The automaton is built lazily and reused across the whole table.
struct Budget(usize);
impl Budget {
    fn charge(&mut self, n: usize) -> Search<()> {
        if n > self.0 {
            self.0 = 0;
            return Err(Stop::Unknown);
        }
        self.0 -= n;
        Ok(())
    }

    fn run<R>(&mut self, limit: usize, job: impl FnOnce(&mut Budget) -> Search<R>) -> Option<R> {
        let n = self.0.min(limit);
        if n == 0 {
            return None;
        }
        let mut local = Budget(n);
        let result = job(&mut local);
        self.0 -= n - local.0;
        result.ok()
    }
}

struct Site<'a, T> {
    state: usize,
    term: TerminalSymbol<T>,
    actions: [&'a ConflictAction; 2],
}

pub(super) struct Analysis<'a, T, N> {
    grammar: &'a Grammar<TerminalSymbol<T>, N>,
    states: &'a [State<TerminalSymbol<T>, N>],
    predecessors: Option<Vec<Vec<usize>>>,
    remaining: usize,
    extra: Budget,
    machine: Option<Automaton<T>>,
}

impl<'a, T: Copy + Ord, N: Copy + Ord> Analysis<'a, T, N> {
    pub(super) fn new(
        grammar: &'a Grammar<TerminalSymbol<T>, N>,
        states: &'a [State<TerminalSymbol<T>, N>],
    ) -> Self {
        Self {
            grammar,
            states,
            predecessors: None,
            remaining: TABLE_WORK,
            extra: Budget(DEEP_TABLE_WORK),
            machine: None,
        }
    }

    pub(super) fn diagnose(
        &mut self,
        state: usize,
        term: TerminalSymbol<T>,
        actions: [&ConflictAction; 2],
        augmented: N,
    ) -> (Option<usize>, Option<LookaheadWitness<TerminalSymbol<T>>>) {
        if let Some(k) = self.bound(state, term, actions) {
            return (Some(k), None);
        }
        if !term.is_term() || self.extra.0 == 0 {
            return (None, None);
        }
        if self.machine.is_none() {
            let mut setup = Budget(SETUP_WORK);
            if self.index_predecessors().is_none() {
                self.extra.0 = 0;
                return (None, None);
            }
            self.machine = Automaton::build(self, augmented, &mut setup).ok();
            if self.machine.is_none() {
                self.extra.0 = 0;
                return (None, None);
            }
        }
        let site = Site {
            state,
            term,
            actions,
        };
        let mut budget = Budget(std::mem::take(&mut self.extra.0));
        let mut machine = self.machine.take().unwrap();
        // A concrete loop often needs only a few shifts. Try it before
        // saturating a separate automaton for each longer prefix.
        let probe = budget.run(PROBE_WORK, |b| self.witness(&site, &machine, b));
        let mut bound = None;
        let mut witness = None;
        if let Some(Some(proof)) = probe {
            witness = Some(proof);
        } else {
            bound = budget
                .run(REFINEMENT_WORK, |b| machine.refine(self, &site, b))
                .flatten();
            // Only retry if the small probe ran out of work.
            if bound.is_none() && probe.is_none() {
                witness = budget
                    .run(WITNESS_WORK, |b| self.witness(&site, &machine, b))
                    .flatten();
            }
        }
        self.extra = budget;
        self.machine = Some(machine);
        (bound, witness)
    }

    // A next token may be shiftable but unable to reach EOF after
    // precedence pruning. Do not present it as a distinguishing token.
    pub(super) fn productive_terms(
        &mut self,
        terms: &mut Vec<TerminalSymbol<T>>,
        stacks: &[Stack],
    ) {
        let Some(machine) = self.machine.as_ref() else {
            return;
        };
        let result = self.extra.run(4096, |b| {
            let mut viable = Vec::new();
            for &t in terms.iter() {
                for stack in stacks {
                    if machine.accepts_next(stack, t, b)? {
                        viable.push(t);
                        break;
                    }
                }
            }
            Ok(viable)
        });
        *terms = result.unwrap_or_default();
    }

    fn index_predecessors(&mut self) -> Option<()> {
        if self.predecessors.is_some() {
            return Some(());
        }
        self.remaining = self.remaining.saturating_sub(self.states.len());
        if self.remaining == 0 {
            return None;
        }
        let mut predecessors = vec![Vec::new(); self.states.len()];
        for (from, state) in self.states.iter().enumerate() {
            for &to in state
                .shift_goto_map_term
                .values()
                .chain(state.shift_goto_map_nonterm.values())
            {
                self.remaining = self.remaining.checked_sub(1)?;
                if predecessors[to].last() != Some(&from) {
                    predecessors[to].push(from);
                }
            }
        }
        self.predecessors = Some(predecessors);
        Some(())
    }

    pub(super) fn bound(
        &mut self,
        state: usize,
        term: TerminalSymbol<T>,
        actions: [&ConflictAction; 2],
    ) -> Option<usize> {
        if !term.is_term() || self.remaining == 0 {
            return None;
        }
        let mut work = PAIR_WORK.min(self.remaining);
        let mut pending = vec![vec![state]];
        let mut bound = 1;
        while let Some(stack) = pending.pop() {
            let before = work;
            let result = self.common_prefix(&stack, term, actions, &mut work);
            self.remaining -= before - work;
            match result {
                Ok(k) => bound = bound.max(k),
                Err(Stop::Unknown) => return None,
                Err(Stop::NeedPredecessor) => {
                    // Any real stack is a path in the goto graph. Extend the *same*
                    // suffix on both sides, then replay, retaining even spurious paths.
                    if stack.len() >= MAX_STACK || stack[0] == 0 {
                        return None;
                    }
                    self.index_predecessors()?;
                    work = work.min(self.remaining);
                    let parents = &self.predecessors.as_ref()?[stack[0]];
                    if parents.is_empty() {
                        return None;
                    }
                    work = work.checked_sub(parents.len())?;
                    self.remaining -= parents.len();
                    for &parent in parents {
                        let mut longer = Vec::with_capacity(stack.len() + 1);
                        longer.push(parent);
                        longer.extend_from_slice(&stack);
                        pending.push(longer);
                    }
                }
            }
        }
        (bound > 1).then_some(bound)
    }

    fn common_prefix(
        &self,
        stack: &Stack,
        term: TerminalSymbol<T>,
        actions: [&ConflictAction; 2],
        work: &mut usize,
    ) -> Search<usize> {
        let mut frontier = Frontier::new();
        let left = self.advance(stack, term, Some(actions[0]), work)?;
        let right = self.advance(stack, term, Some(actions[1]), work)?;
        cross(&mut frontier, &left, &right, work)?;

        // Layer d contains all pairs still able to shift the same d terminals.
        // Deduplicate within a layer only. Reaching a pair at a greater depth
        // matters for the bound, even when the pair has been seen before.
        for k in 1..=MAX_TOKENS {
            if frontier.is_empty() {
                return Ok(k);
            }
            let mut next = Frontier::new();
            for (a, b) in frontier {
                let sa = &self.states[*a.last().unwrap()];
                let sb = &self.states[*b.last().unwrap()];
                for &t in sa.shift_goto_map_term.keys().chain(sa.reduce_map.keys()) {
                    spend(work)?;
                    if !sb.shift_goto_map_term.contains_key(&t) && !sb.reduce_map.contains_key(&t) {
                        continue;
                    }
                    // Shared EOF could accept on both sides. Recovery is outside this analysis.
                    if !t.is_term() {
                        return Err(Stop::Unknown);
                    }
                    let left = self.advance(&a, t, None, work)?;
                    let right = self.advance(&b, t, None, work)?;
                    cross(&mut next, &left, &right, work)?;
                }
            }
            frontier = next;
        }
        Err(Stop::Unknown)
    }

    // Hold the terminal fixed through all reductions. Only the very first
    // action is forced; nested conflicts must explore every alternative.
    fn advance(
        &self,
        stack: &Stack,
        term: TerminalSymbol<T>,
        action: Option<&ConflictAction>,
        work: &mut usize,
    ) -> Search<BTreeSet<Stack>> {
        let mut pending = vec![(stack.clone(), action)];
        let mut visited = BTreeSet::new();
        let mut shifted = BTreeSet::new();
        while let Some((stack, forced)) = pending.pop() {
            spend(work)?;
            if stack.len() >= MAX_STACK {
                return Err(Stop::Unknown);
            }
            if forced.is_none() && !visited.insert(stack.clone()) {
                continue;
            }
            let state = &self.states[*stack.last().unwrap()];
            if !matches!(forced, Some(ConflictAction::Reduce { .. })) {
                if let Some(&target) = state.shift_goto_map_term.get(&term) {
                    let mut next = stack.clone();
                    next.push(target);
                    shifted.insert(next);
                }
            }
            if matches!(forced, Some(ConflictAction::Shift { .. })) {
                continue;
            }
            for &idx in state.reduce_map.get(&term).into_iter().flatten() {
                spend(work)?;
                if matches!(forced, Some(ConflictAction::Reduce { production_idx }) if idx != *production_idx)
                {
                    continue;
                }
                let rule = &self.grammar.rules[idx].rule;
                if rule.rhs.len() >= stack.len() {
                    return Err(Stop::NeedPredecessor);
                }
                let base = stack.len() - rule.rhs.len();
                let target = self.states[stack[base - 1]]
                    .shift_goto_map_nonterm
                    .get(&rule.lhs)
                    .ok_or(Stop::Unknown)?;
                let mut next = stack[..base].to_vec();
                next.push(*target);
                pending.push((next, None));
            }
        }
        Ok(shifted)
    }
}

fn spend(work: &mut usize) -> Search<()> {
    *work = work.checked_sub(1).ok_or(Stop::Unknown)?;
    Ok(())
}

fn cross(
    out: &mut Frontier,
    left: &BTreeSet<Stack>,
    right: &BTreeSet<Stack>,
    work: &mut usize,
) -> Search<()> {
    for a in left {
        for b in right {
            spend(work)?;
            out.insert((a.clone(), b.clone()));
        }
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::production::Precedence;

    #[test]
    fn failed_probes_charge_the_table_and_cannot_restart_after_exhaustion() {
        let mut table = Budget(8);
        assert_eq!(table.run(5, |b| b.charge(6)), None);
        assert_eq!(table.0, 3);
        assert_eq!(table.run(5, |b| b.charge(3)), Some(()));
        assert_eq!(
            table.run(5, |_| -> Search<()> { panic!("no work left") }),
            None
        );
    }

    #[test]
    fn exhausting_budget_or_sharing_eof_cannot_prove_separation() {
        let mut grammar = Grammar::new();
        grammar.add_rule('A', vec![], Precedence::None, 0);
        let mut states = vec![State::new(); 5];
        let t = TerminalSymbol::Terminal('b');
        states[0].shift_goto_map_term.insert(t, 1);
        states[0].reduce_map.entry(t).or_default().insert(0);
        states[0].shift_goto_map_nonterm.insert('A', 2);
        states[2].shift_goto_map_term.insert(t, 3);
        states[1].shift_goto_map_term.insert(TerminalSymbol::Eof, 4);
        states[3]
            .shift_goto_map_term
            .insert(TerminalSymbol::Terminal('x'), 4);
        let shift = ConflictAction::Shift {
            shift_rules: vec![],
        };
        let reduce = ConflictAction::Reduce { production_idx: 0 };
        let mut analysis = Analysis::new(&grammar, &states);
        assert_eq!(analysis.bound(0, t, [&shift, &reduce]), Some(2));
        analysis.remaining = 2;
        assert_eq!(analysis.bound(0, t, [&shift, &reduce]), None);
        assert_eq!(analysis.remaining, 0);
        states[3].shift_goto_map_term.insert(TerminalSymbol::Eof, 4);
        assert_eq!(
            Analysis::new(&grammar, &states).bound(0, t, [&shift, &reduce]),
            None
        );
    }
}
