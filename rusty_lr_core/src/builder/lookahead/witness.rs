//! Constructive lower bounds. Only reachable stacks and repeatable,
//! productive paths are evidence. Missing a path here is inconclusive.

use super::automaton::Automaton;
use super::{Analysis, Budget, ConflictAction, Search, Site, Stack, Stop};
use crate::TerminalSymbol as Token;
use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::rc::Rc;

/// Evidence of arbitrarily long common prefixes, local to one action pair.
/// The two infinite words head[i] cycle[i]^ω agree. Each finite prefix
/// has an accepting extension on both sides for a common entry history.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct LookaheadWitness<T> {
    /// State before runtime table compression.
    pub state: usize,
    /// Concrete input before the conflict, excluding the virtual start.
    pub entry: Vec<T>,
    /// When present, repeat this nonempty half-open interval of entry
    /// one or more times to increase the stack depth before the conflict.
    pub repeat_entry: Option<(usize, usize)>,
    /// Includes the token at the conflict.
    pub head: [Vec<T>; 2],
    /// Nonempty periods in the same order as the two conflict actions.
    pub cycle: [Vec<T>; 2],
}

const ENTRY_DEPTH: usize = 640;
const FUTURE_DEPTH: usize = 96;
const MAX_HISTORY: usize = 12;
const MAX_TRACES: usize = 2048;

#[derive(Clone)]
struct Step<T> {
    stack: Rc<[usize]>,
    floor: usize, // minimum depth immediately after a pop, before goto
    term: Token<T>,
    reductions: Rc<[usize]>,
}
type Trace<T> = Vec<Step<T>>;
type Steps<T> = VecDeque<Trace<T>>;

struct History {
    cut: (usize, usize),
    base: usize,
    grown: usize,
}
struct Cycle<T> {
    history: Option<(usize, usize)>,
    head: Vec<Token<T>>,
    unit: Vec<Token<T>>,
}
impl<T: Copy + Ord> Cycle<T> {
    fn compatible(&self, other: &Self, b: &mut Budget) -> Search<bool> {
        if self.history != other.history {
            return Ok(false);
        }
        // Once both heads are consumed, the pair of phases repeats
        // within the product of the two periods, even for unequal rates.
        let len = self.head.len().max(other.head.len()) + self.unit.len() * other.unit.len();
        b.charge(len)?;
        let a = self.head.iter().chain(self.unit.iter().cycle());
        let c = other.head.iter().chain(other.unit.iter().cycle());
        Ok(a.zip(c).take(len).all(|(x, y)| x == y))
    }
}

// A guarded segment maps B V to B U V. It never reads below the top of
// B, which equals the top of B U, so it also works on B U^n V.
fn insertion(old: &[usize], new: &[usize], floor: usize) -> Option<usize> {
    if new.len() <= old.len() || floor == 0 || floor > old.len() {
        return None;
    }
    let grown = floor + new.len() - old.len();
    (new[..floor] == old[..floor]
        && new[grown..] == old[floor..]
        && old[floor - 1] == new[grown - 1])
        .then_some(grown)
}

fn histories<T>(path: &[Step<T>], root_floor: usize, b: &mut Budget) -> Search<Vec<History>> {
    let mut out = Vec::new();
    let mut positions = BTreeMap::<usize, Vec<usize>>::new();
    for (i, step) in path.iter().enumerate() {
        b.charge(1)?;
        positions
            .entry(*step.stack.last().unwrap())
            .or_default()
            .push(i);
    }
    let mut after = root_floor;
    for j in (1..path.len()).rev() {
        let new = &path[j].stack;
        // A guarded insertion must restore the exposed LR state. Only
        // examine previous occurrences of that state on this entry path.
        let indices = positions.get_mut(new.last().unwrap()).unwrap();
        indices.pop();
        let mut floor = new.len();
        let mut last = j;
        for &i in indices.iter().rev() {
            b.charge(last - i + 1)?;
            for step in &path[i + 1..=last] {
                floor = floor.min(step.floor);
            }
            last = i;
            if let Some(grown) = insertion(&path[i].stack, new, floor) {
                if after >= grown {
                    out.push(History {
                        cut: (i, j),
                        base: floor,
                        grown,
                    });
                    if out.len() == MAX_HISTORY {
                        return Ok(out);
                    }
                }
            }
        }
        after = after.min(path[j].floor);
    }
    Ok(out)
}

fn terms<T: Copy>(path: &[Step<T>]) -> Vec<Token<T>> {
    path.iter().map(|s| s.term).collect()
}

impl<T: Copy + Ord, N: Copy + Ord> Analysis<'_, T, N> {
    fn reduce(&self, stack: &[usize], idx: usize) -> Search<(Stack, usize)> {
        let r = &self.grammar.rules[idx].rule;
        if r.rhs.len() >= stack.len() {
            return Err(Stop::Unknown);
        }
        let depth = stack.len() - r.rhs.len();
        let mut y = stack[..depth].to_vec();
        y.push(
            *self.states[y[depth - 1]]
                .shift_goto_map_nonterm
                .get(&r.lhs)
                .ok_or(Stop::Unknown)?,
        );
        Ok((y, depth))
    }

    // Consume one token, or stop just before taking the site action.
    // The caller may force the *first* action of the reduction closure.
    fn steps(
        &self,
        stack: &[usize],
        t: Token<T>,
        forced: Option<&ConflictAction>,
        stop: Option<usize>,
        b: &mut Budget,
    ) -> Search<Vec<Step<T>>> {
        if stop.is_some()
            && stop != stack.last().copied()
            && !self.states[*stack.last().unwrap()]
                .reduce_map
                .contains_key(&t)
        {
            return Ok(Vec::new());
        }
        let mut todo = vec![(stack.to_vec(), stack.len(), Vec::new())];
        let mut seen = BTreeSet::new();
        let mut out = Vec::new();
        while let Some((s, floor, rs)) = todo.pop() {
            b.charge(1 + s.len() / 16)?;
            if s.len() > 1024 || rs.len() > 256 {
                return Err(Stop::Unknown);
            }
            let force = if rs.is_empty() { forced } else { None };
            if force.is_none() && !seen.insert(s.clone()) {
                continue;
            }
            let q = *s.last().unwrap();
            let state = &self.states[q];
            if stop == Some(q) {
                out.push(Step {
                    stack: s.clone().into(),
                    floor,
                    term: t,
                    reductions: rs.clone().into(),
                });
                continue;
            }
            if stop.is_none() && !matches!(force, Some(ConflictAction::Reduce { .. })) {
                if let Some(&z) = state.shift_goto_map_term.get(&t) {
                    let mut y = s.clone();
                    y.push(z);
                    out.push(Step {
                        stack: y.into(),
                        floor,
                        term: t,
                        reductions: rs.clone().into(),
                    });
                }
            }
            if matches!(force, Some(ConflictAction::Shift { .. })) {
                continue;
            }
            for &r in state.reduce_map.get(&t).into_iter().flatten() {
                b.charge(1 + (s.len() + rs.len()) / 16)?;
                if matches!(force, Some(ConflictAction::Reduce { production_idx }) if *production_idx != r)
                {
                    continue;
                }
                let (next, h) = self.reduce(&s, r)?;
                let mut path = rs.clone();
                path.push(r);
                todo.push((next, floor.min(h), path));
            }
        }
        Ok(out)
    }

    // Materialize one common continuation for Lean, preserving the token
    // already tested at the merge. Keep this work off the diagnostic budget.
    #[cfg(any(test, feature = "verification-tests"))]
    pub(super) fn completion(
        &self,
        stack: &[usize],
        follow: Token<T>,
        mut budget: Budget,
    ) -> Option<Vec<(Token<T>, Vec<usize>)>> {
        let mut queue = Steps::new();
        let mut seen = BTreeSet::new();
        for step in self.steps(stack, follow, None, None, &mut budget).ok()? {
            queue.push_back(vec![step]);
        }
        while let Some(mut path) = queue.pop_front() {
            let last = path.last()?;
            if !last.term.is_eof() {
                if !seen.insert(last.stack.clone()) {
                    continue;
                }
                let mut ends = self
                    .steps(&last.stack, Token::Eof, None, None, &mut budget)
                    .ok()?;
                let Some(end) = ends.pop() else {
                    self.extend_trace(&path, &mut queue, &mut budget).ok()?;
                    continue;
                };
                path.push(end);
            }
            return Some(
                path.into_iter()
                    .map(|s| (s.term, s.reductions.to_vec()))
                    .collect(),
            );
        }
        None
    }

    fn extend_trace(&self, path: &[Step<T>], queue: &mut Steps<T>, b: &mut Budget) -> Search<()> {
        let top = &path.last().unwrap().stack;
        let state = &self.states[*top.last().unwrap()];
        for &t in state.shift_goto_map_term.keys().chain(
            state
                .reduce_map
                .keys()
                .filter(|t| !state.shift_goto_map_term.contains_key(t)),
        ) {
            b.charge(1)?;
            if !t.is_term() {
                continue;
            }
            for step in self.steps(top, t, None, None, b)? {
                b.charge(1 + path.len() / 8)?;
                if queue.len() >= MAX_TRACES {
                    return Err(Stop::Unknown);
                }
                let mut next = Vec::with_capacity(path.len() + 1);
                next.extend_from_slice(path);
                next.push(step);
                queue.push_back(next);
            }
        }
        Ok(())
    }

    // One branch can drain a history block using reductions only, then
    // pump a future loop independently of the number of history copies.
    fn drains_without_shift(
        &self,
        root: &[usize],
        prefix: &[Step<T>],
        hist: &History,
        b: &mut Budget,
    ) -> Search<bool> {
        let (h, l) = (hist.base, hist.grown);
        let mut stack = root.to_vec();
        for step in prefix {
            let mut targets = BTreeSet::new();
            for &r in step.reductions.iter() {
                b.charge(1 + stack.len() / 8)?;
                if stack.len() < l {
                    return Ok(false);
                }
                let mut target = stack[..h].to_vec();
                target.extend_from_slice(&stack[l..]);
                targets.insert(target);
                let (next, floor) = self.reduce(&stack, r)?;
                if floor < h {
                    return Ok(false);
                }
                if targets.contains(&next) {
                    return Ok(true);
                }
                if floor < l {
                    return Ok(false);
                }
                stack = next;
            }
            stack = step.stack.to_vec();
        }
        Ok(false)
    }

    fn cycles(
        &self,
        root: &Step<T>,
        act: &ConflictAction,
        histories: &[History],
        machine: &Automaton<T>,
        b: &mut Budget,
        mut accept: impl FnMut(Cycle<T>, &mut Budget) -> Search<bool>,
    ) -> Search<()> {
        let mut todo = Steps::new();
        for step in self.steps(&root.stack, root.term, Some(act), None, b)? {
            todo.push_back(vec![step]);
        }
        let mut seen = BTreeSet::new();
        while let Some(path) = todo.pop_front() {
            let end = &path.last().unwrap().stack;
            let mut floor = end.len();
            let mut found = false;
            for k in (1..path.len()).rev() {
                b.charge(1 + end.len() / 16)?;
                floor = floor.min(path[k].floor);
                let old = &path[k - 1].stack;
                let future = if old == end {
                    machine.live(end, b)?
                } else if let Some(l) = insertion(old, end, floor) {
                    machine.live_repetitions(&old[..floor], &end[floor..l], &old[floor..], b)?
                } else {
                    false
                };
                let cycle = |history| Cycle {
                    history,
                    head: terms(&path[..k]),
                    unit: terms(&path[k..]),
                };
                if future {
                    found = true;
                    if accept(cycle(None), b)? {
                        return Ok(());
                    }
                }
                for hist in histories {
                    b.charge(1 + k)?;
                    let (h, l) = (hist.base, hist.grown);
                    // The bridge keeps B U intact, then the loop takes
                    // B U V to B V. Repeat once for each inserted U.
                    let unwind = floor >= h
                        && old.len() >= l
                        && end.len() >= h
                        && path[..k].iter().all(|s| s.floor >= l)
                        && old[l..] == end[h..]
                        && machine.live(end, b)?;
                    if unwind
                        || (future
                            && self.drains_without_shift(&root.stack, &path[..k], hist, b)?)
                    {
                        found = true;
                        if accept(cycle(Some(hist.cut)), b)? {
                            return Ok(());
                        }
                    }
                }
                if found {
                    break;
                }
            }
            // The same stack reached by different words can match different
            // loops on the other branch. Keep their initial tokens distinct.
            if !found
                && path.len() < FUTURE_DEPTH
                && seen.insert((end.clone(), terms(&path[..path.len().min(4)])))
            {
                self.extend_trace(&path, &mut todo, b)?;
            }
        }
        Ok(())
    }

    pub(super) fn witness(
        &self,
        site: &Site<T>,
        machine: &Automaton<T>,
        b: &mut Budget,
    ) -> Search<Option<LookaheadWitness<Token<T>>>> {
        let mut todo = Steps::new();
        for start in &machine.starts {
            // Path index zero denotes the boundary before the first user token.
            todo.push_back(vec![Step {
                stack: start.clone().into(),
                floor: 0,
                term: site.term,
                reductions: Rc::from([]),
            }]);
        }
        let mut seen = BTreeSet::new();
        while let Some(path) = todo.pop_front() {
            let s = &path.last().unwrap().stack;
            if !seen.insert(s.clone()) {
                continue;
            }
            for root in self.steps(s, site.term, None, Some(site.state), b)? {
                let histories = histories(&path, root.floor, b)?;
                let mut left = Vec::new();
                self.cycles(
                    &root,
                    site.actions[0],
                    &histories,
                    machine,
                    b,
                    |cycle, _| {
                        left.push(cycle);
                        Ok(left.len() >= 128)
                    },
                )?;
                if left.is_empty() {
                    continue;
                }
                let mut result = None;
                self.cycles(
                    &root,
                    site.actions[1],
                    &histories,
                    machine,
                    b,
                    |right, b| {
                        for first in &left {
                            b.charge(1)?;
                            if first.compatible(&right, b)? {
                                result = Some(LookaheadWitness {
                                    state: site.state,
                                    entry: terms(&path[1..]),
                                    repeat_entry: first.history,
                                    head: [first.head.clone(), right.head.clone()],
                                    cycle: [first.unit.clone(), right.unit.clone()],
                                });
                                return Ok(true);
                            }
                        }
                        Ok(false)
                    },
                )?;
                if result.is_some() {
                    return Ok(result);
                }
            }
            if path.len() <= ENTRY_DEPTH {
                self.extend_trace(&path, &mut todo, b)?;
            }
        }
        Ok(None)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn completion_holds_the_follow_and_never_returns_a_partial_trace() {
        use crate::builder::{Grammar, State};
        let grammar = Grammar::<Token<char>, char>::new();
        let mut rows = vec![State::new(); 3];
        let x = Token::Terminal('x');
        rows[0].shift_goto_map_term.insert(Token::Eof, 2);
        rows[0].shift_goto_map_term.insert(x, 1);
        rows[1].shift_goto_map_term.insert(Token::Eof, 2);
        let lr = Analysis::new(&grammar, &rows);
        let before = lr.replay_budget.0;
        assert_eq!(lr.completion(&[0], x, Budget(1)), None);
        assert_eq!(
            lr.completion(&[0], x, Budget(32)),
            Some(vec![(x, vec![]), (Token::Eof, vec![])])
        );
        assert_eq!(lr.replay_budget.0, before);
    }

    #[test]
    fn insertion_requires_a_preserved_boundary() {
        let old = &[0, 1, 2];
        assert_eq!(insertion(old, &[0, 1, 3, 1, 2], 2), Some(4));
        assert_eq!(insertion(old, &[0, 1, 3, 1, 2], 1), None);
        assert_eq!(insertion(old, &[0, 1, 3, 4, 2], 2), None);
        assert_eq!(insertion(old, &[0, 1, 3, 1, 4], 2), None);
    }

    #[test]
    fn matching_loops_need_the_same_history_and_phase() {
        let a = Token::Terminal('a');
        let b = Token::Terminal('b');
        let x = Cycle {
            history: None,
            head: vec![b],
            unit: vec![a, b],
        };
        let mut y = Cycle {
            history: None,
            head: vec![b, a],
            unit: vec![b, a, b, a],
        };
        let mut fuel = Budget(100);
        assert!(matches!(x.compatible(&y, &mut fuel), Ok(true)));
        y.history = Some((1, 2));
        assert!(matches!(x.compatible(&y, &mut fuel), Ok(false)));
        y.history = None;
        y.unit.pop();
        assert!(matches!(x.compatible(&y, &mut fuel), Ok(false)));
    }
}
