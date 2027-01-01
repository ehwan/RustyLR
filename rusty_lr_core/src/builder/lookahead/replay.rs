//! A shared goto on a nonterminal is only a candidate. A warning requires
//! two distinct runs on the same input after precedence and priority pruning.

use super::{Analysis, Budget, Search, Stack, Stop};
use crate::builder::DerivationTree;
use crate::{Symbol, TerminalSymbol as Token};
use std::collections::BTreeMap;

pub(super) const REPLAY_WORK: usize = 250_000;
const CANDIDATE_WORK: usize = 8192;

#[derive(PartialEq)]
enum Action<T> {
    Shift(Token<T>),
    Reduce(usize),
}

enum Pending<'a, T, N> {
    Tree(&'a DerivationTree<Token<T>, N>),
    Leaf(Symbol<Token<T>, N>),
    Reduce(usize),
}

impl<T: Copy + Ord, N: Copy + Ord> Analysis<'_, T, N> {
    // One acyclic derivation per placeholder. Failure to realize this
    // particular choice is inconclusive, never evidence of disjointness.
    fn representatives(&self, b: &mut Budget) -> Search<BTreeMap<N, usize>> {
        let mut rules = BTreeMap::new();
        loop {
            let before = rules.len();
            for (i, rule) in self.grammar.rules.iter().enumerate() {
                b.charge(1)?;
                if rules.contains_key(&rule.rule.lhs) {
                    continue;
                }
                b.charge(rule.rule.rhs.len())?;
                if rule.rule.rhs.iter().all(|sym| match sym {
                    Symbol::Terminal(t) => t.is_term(),
                    Symbol::NonTerminal(n) => rules.contains_key(n),
                }) {
                    rules.insert(rule.rule.lhs, i);
                }
            }
            if rules.len() == before {
                return Ok(rules);
            }
        }
    }

    fn actions<'t>(
        &mut self,
        trees: impl DoubleEndedIterator<Item = &'t DerivationTree<Token<T>, N>>,
        b: &mut Budget,
    ) -> Search<Vec<Action<T>>>
    where
        T: 't,
        N: 't,
    {
        use Pending::*;
        let mut todo: Vec<_> = trees.rev().map(Tree).collect();
        let mut result = Vec::new();
        while let Some(item) = todo.pop() {
            b.charge(1)?;
            match item {
                Tree(DerivationTree::Symbol(s)) => todo.push(Leaf(*s)),
                Tree(DerivationTree::Reduced {
                    production_idx,
                    children,
                    ..
                }) => {
                    b.charge(children.len())?;
                    todo.push(Reduce(*production_idx));
                    todo.extend(children.iter().rev().map(Tree));
                }
                Leaf(Symbol::Terminal(t)) if t.is_term() || t.is_virtual_start() => {
                    result.push(Action::Shift(t))
                }
                Leaf(Symbol::Terminal(_)) => return Err(Stop::Unknown),
                Leaf(Symbol::NonTerminal(n)) => {
                    if self.representatives.is_none() {
                        self.representatives = Some(self.representatives(b)?);
                    }
                    let i = *self
                        .representatives
                        .as_ref()
                        .unwrap()
                        .get(&n)
                        .ok_or(Stop::Unknown)?;
                    let rhs = &self.grammar.rules[i].rule.rhs;
                    b.charge(rhs.len())?;
                    todo.push(Reduce(i));
                    todo.extend(rhs.iter().rev().copied().map(Leaf));
                }
                Reduce(i) => result.push(Action::Reduce(i)),
            }
        }
        Ok(result)
    }

    fn replay_actions(&self, actions: &[Action<T>], follow: Token<T>) -> Option<Stack> {
        let mut stack = vec![0];
        let mut terms = actions
            .iter()
            .filter_map(|op| match op {
                Action::Shift(t) => Some(*t),
                _ => None,
            })
            .chain([follow]);
        let mut t = terms.next()?;
        for op in actions {
            let state = &self.states[*stack.last()?];
            match op {
                Action::Shift(_) => {
                    stack.push(*state.shift_goto_map_term.get(&t)?);
                    t = terms.next()?;
                }
                Action::Reduce(i) => {
                    if !state.reduce_map.get(&t)?.contains(i) {
                        return None;
                    }
                    let rule = &self.grammar.rules[*i].rule;
                    stack.truncate(stack.len().checked_sub(rule.rhs.len())?);
                    stack.push(
                        *self.states[*stack.last()?]
                            .shift_goto_map_nonterm
                            .get(&rule.lhs)?,
                    );
                }
            }
        }
        Some(stack)
    }

    pub(in crate::builder) fn confirm_merge<'t>(
        &mut self,
        augmented: N,
        stack: &Stack,
        #[cfg(feature = "verification-tests")] mut evidence: Option<
            &mut crate::builder::AmbiguityEvidence<Token<T>>,
        >,
        [left, right]: [impl DoubleEndedIterator<Item = &'t DerivationTree<Token<T>, N>>; 2],
        allowed: impl Fn(Token<T>) -> bool,
        mut capture: impl FnMut(Vec<Token<T>>, [Vec<Option<usize>>; 2], usize),
    ) -> bool
    where
        T: 't,
        N: 't,
    {
        let mut budget = std::mem::take(&mut self.replay_budget);
        let result = budget.run(CANDIDATE_WORK, |b| {
            b.charge(stack.len())?;
            let a = self.actions(left, b)?;
            let c = self.actions(right, b)?;
            let word = |op: &Action<T>| match op {
                Action::Shift(t) => Some(*t),
                _ => None,
            };
            if a == c || !a.iter().filter_map(word).eq(c.iter().filter_map(word)) {
                return Ok(false);
            }
            let Some(state) = self.states.get(*stack.last().ok_or(Stop::Unknown)?) else {
                return Ok(false);
            };
            let follows = state
                .shift_goto_map_term
                .keys()
                .chain(state.reduce_map.keys())
                .copied();
            for t in std::iter::once(Token::Eof).chain(follows.filter(Token::is_term)) {
                b.charge(1)?;
                if !allowed(t) {
                    continue;
                }
                b.charge(a.len() + c.len())?;
                if self.replay_actions(&a, t).as_ref() != Some(stack)
                    || self.replay_actions(&c, t).as_ref() != Some(stack)
                {
                    continue;
                }
                // Retain context only after a successful proof. Bound the optional
                // work separately so display limits cannot affect the search.
                let mut save = |this: &Self| {
                    let path = |actions: &[Action<T>]| {
                        actions
                            .iter()
                            .map(|act| match act {
                                Action::Shift(_) => None,
                                Action::Reduce(id) => Some(*id),
                            })
                            .collect::<Vec<_>>()
                    };
                    #[cfg(feature = "verification-tests")]
                    if let Some(out) = &mut evidence
                        && let Some(suffix) = this.completion(stack, t, Budget(CANDIDATE_WORK))
                    {
                        let mut input: Vec<_> = a.iter().filter_map(word).collect();
                        let mut paths = [path(&a), path(&c)];
                        for (token, ids) in suffix {
                            input.push(token);
                            for branch in &mut paths {
                                branch.extend(ids.iter().copied().map(Some));
                                branch.push(None);
                            }
                        }
                        out.runs.push((input, paths));
                    }
                    if !cfg!(feature = "diagnostic-replay") || a.len() + c.len() > 2048 {
                        return;
                    }
                    let common = a.iter().zip(&c).take_while(|(x, y)| x == y).count();
                    let mut input: Vec<_> = a.iter().filter_map(word).collect();
                    if !t.is_eof() {
                        input.push(t);
                    }
                    if input.len() > 257 {
                        return;
                    }
                    let pos = a[..common].iter().filter_map(word).count();
                    let Some(prefix) = this.replay_actions(
                        &a[..common],
                        input.get(pos).copied().unwrap_or(Token::Eof),
                    ) else {
                        return;
                    };
                    capture(input, [path(&a), path(&c)], *prefix.last().unwrap());
                };
                // Most examples can end immediately after the merge.
                if t.is_eof() {
                    if !self.advance(stack, t, None, &mut b.0)?.is_empty() {
                        save(self);
                        return Ok(true);
                    }
                } else if self.ensure_machine(augmented)
                    && self.machine.as_ref().unwrap().accepts_next(stack, t, b)?
                {
                    save(self);
                    return Ok(true);
                }
            }
            Ok(false)
        });
        self.replay_budget = budget;
        result == Some(true)
    }
}
