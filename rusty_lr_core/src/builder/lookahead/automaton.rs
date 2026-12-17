//! Regular sets of stacks from which a successful continuation exists.
//! The automaton reads LR states from top to bottom. READY may choose the
//! next token. A token control must keep that lookahead until a shift.
//! See Carayol & Hague, "Saturation algorithms for model-checking pushdown
//! systems", section 3 (Pre*).

use super::{Analysis, Budget, ConflictAction, Search, Stop};
use crate::{Symbol, TerminalSymbol as Token};
use std::collections::{BTreeMap, BTreeSet};

type Control = usize;
type Key = (Control, usize);
const READY: Control = 0;
const FINAL: Control = 1;
const MAX_EDGES: usize = 16_384;
const MAX_CONTROLS: usize = 16_384;
const REFINE_DEPTH: usize = 12;

pub(super) struct Automaton<T> {
    // Reading any state in a pop control removes one pending RHS frame.
    pop: Vec<Option<Control>>,
    edges: BTreeMap<Key, BTreeSet<Control>>,
    count: usize,
    // (token, control after shift) -> control before this token
    words: BTreeMap<(Token<T>, Control), Control>,
    reductions: BTreeMap<(Control, usize), Control>,
    alphabet: Vec<Token<T>>,
    pub(super) starts: Vec<Vec<usize>>,
}

// To derive a transition at dst, read the replacement stack (one or
// two symbols) from src. A two-symbol rule always retains the old top.
struct Rule {
    dst: Key,
    src: Key,
    retain: bool,
}

impl<T: Copy + Ord> Automaton<T> {
    fn fresh(&mut self, pop: Option<Control>) -> Search<Control> {
        if self.pop.len() >= MAX_CONTROLS {
            return Err(Stop::Unknown);
        }
        self.pop.push(pop);
        Ok(self.pop.len() - 1)
    }

    fn add(&mut self, key: Key, end: Control) -> Search<bool> {
        if self.count >= MAX_EDGES {
            return Err(Stop::Unknown);
        }
        if !self.edges.entry(key).or_default().insert(end) {
            return Ok(false);
        }
        self.count += 1;
        Ok(true)
    }

    fn read(&self, key: Key, b: &mut Budget) -> Search<Vec<Control>> {
        b.charge(1)?;
        if let Some(p) = self.pop[key.0] {
            return Ok(vec![p]);
        }
        let Some(v) = self.edges.get(&key) else {
            return Ok(Vec::new());
        };
        b.charge(v.len())?;
        Ok(v.iter().copied().collect())
    }

    fn path(&self, from: Control, stack: &[usize], b: &mut Budget) -> Search<BTreeSet<Control>> {
        let mut set = BTreeSet::from([from]);
        self.extend(&mut set, stack, b)?;
        Ok(set)
    }

    fn extend(&self, set: &mut BTreeSet<Control>, stack: &[usize], b: &mut Budget) -> Search<()> {
        for &q in stack.iter().rev() {
            if set.is_empty() {
                break;
            }
            for p in std::mem::take(set) {
                set.extend(self.read((p, q), b)?);
            }
        }
        Ok(())
    }

    pub(super) fn accepts_next(
        &self,
        stack: &[usize],
        term: Token<T>,
        b: &mut Budget,
    ) -> Search<bool> {
        let control = *self.words.get(&(term, READY)).ok_or(Stop::Unknown)?;
        Ok(self.path(control, stack, b)?.contains(&FINAL))
    }

    pub(super) fn live(&self, stack: &[usize], b: &mut Budget) -> Search<bool> {
        Ok(self.path(READY, stack, b)?.contains(&FINAL))
    }

    // For stacks B U^n V the residual after reading V and n copies of U
    // is ultimately periodic. Only an accepting position *on* the cycle
    // proves that arbitrarily many copies can still lead to acceptance.
    pub(super) fn live_repetitions(
        &self,
        base: &[usize],
        unit: &[usize],
        suffix: &[usize],
        b: &mut Budget,
    ) -> Search<bool> {
        let mut set = self.path(READY, suffix, b)?;
        let mut seen = BTreeMap::new();
        let mut last_live = None;
        while !set.is_empty() {
            b.charge(1 + set.len())?;
            let n = seen.len();
            if let Some(&first) = seen.get(&set) {
                return Ok(last_live.is_some_and(|hit| hit >= first));
            }
            seen.insert(set.clone(), n);
            let mut end = set.clone();
            self.extend(&mut end, base, b)?;
            if end.contains(&FINAL) {
                last_live = Some(n);
            }
            self.extend(&mut set, unit, b)?;
        }
        Ok(false)
    }

    fn saturate(&mut self, rules: Vec<Rule>, b: &mut Budget) -> Search<()> {
        let mut join = BTreeMap::<Key, Vec<Key>>::new();
        let mut copy = BTreeMap::<Key, BTreeSet<Key>>::new();
        let mut links = Vec::new();
        let mut queue = Vec::new();
        for Rule { src, dst, retain } in rules {
            b.charge(1)?;
            if retain {
                join.entry(src).or_default().push(dst);
                for mid in self.read(src, b)? {
                    links.push(((mid, dst.1), dst));
                }
            } else {
                links.push((src, dst));
            }
        }
        loop {
            // Installing a dependency also forwards any targets already known.
            while let Some((src, dst)) = links.pop() {
                b.charge(1)?;
                if !copy.entry(src).or_default().insert(dst) {
                    continue;
                }
                for end in self.read(src, b)? {
                    if self.add(dst, end)? {
                        queue.push((dst, end));
                    }
                }
            }
            let Some((key, end)) = queue.pop() else {
                return Ok(());
            };
            for &dst in copy.get(&key).into_iter().flatten() {
                b.charge(1)?;
                if self.add(dst, end)? {
                    queue.push((dst, end));
                }
            }
            for &dst in join.get(&key).into_iter().flatten() {
                b.charge(1)?;
                links.push(((end, dst.1), dst));
            }
        }
    }

    pub(super) fn build<N: Copy + Ord>(
        lr: &Analysis<T, N>,
        augmented: N,
        b: &mut Budget,
    ) -> Search<Self> {
        let mut a = Self {
            pop: vec![None, None],
            edges: BTreeMap::new(),
            count: 0,
            words: BTreeMap::new(),
            reductions: BTreeMap::new(),
            alphabet: Vec::new(),
            starts: Vec::new(),
        };
        let mut alphabet = BTreeSet::new();
        for state in lr.states {
            b.charge(1 + state.shift_goto_map_term.len() + state.reduce_map.len())?;
            alphabet.extend(
                state
                    .shift_goto_map_term
                    .keys()
                    .chain(state.reduce_map.keys())
                    .copied()
                    .filter(Token::is_term),
            );
        }
        a.alphabet = alphabet.into_iter().collect();
        let eof = a.fresh(None)?;
        // Require the precise augmented stack at EOF. Unsupported start
        // conventions must not give a vacuous finite proof.
        for rule in &lr.grammar.rules {
            b.charge(1)?;
            if rule.rule.lhs != augmented {
                continue;
            }
            let mut stack = vec![0];
            let start = match rule.rule.rhs.as_slice() {
                [
                    Symbol::Terminal(t @ Token::VirtualStart(_)),
                    Symbol::NonTerminal(s),
                    Symbol::Terminal(Token::Eof),
                ] => {
                    stack.push(
                        *lr.states[0]
                            .shift_goto_map_term
                            .get(t)
                            .ok_or(Stop::Unknown)?,
                    );
                    s
                }
                [Symbol::NonTerminal(s), Symbol::Terminal(Token::Eof)] => s,
                _ => return Err(Stop::Unknown),
            };
            let q = lr.states[*stack.last().unwrap()]
                .shift_goto_map_nonterm
                .get(start)
                .copied()
                .ok_or(Stop::Unknown)?;
            if !lr.states[q].shift_goto_map_term.contains_key(&Token::Eof) {
                return Err(Stop::Unknown);
            }
            a.starts.push(stack.clone());
            let mut end = FINAL;
            for s in stack {
                let p = a.fresh(None)?;
                a.add((p, s), end)?;
                end = p;
            }
            a.add((eof, q), end)?;
        }
        if a.starts.is_empty() {
            return Err(Stop::Unknown);
        }
        let mut rules = Vec::new();
        for t in a.alphabet.clone().into_iter().chain([Token::Eof]) {
            let p = if t == Token::Eof { eof } else { a.fresh(None)? };
            a.token_rules(lr, t, p, READY, &mut rules, b)?;
            a.words.insert((t, READY), p);
        }
        a.saturate(rules, b)?;
        Ok(a)
    }

    fn token_rules<N: Copy + Ord>(
        &mut self,
        lr: &Analysis<T, N>,
        t: Token<T>,
        p: Control,
        tail: Control,
        rules: &mut Vec<Rule>,
        b: &mut Budget,
    ) -> Search<()> {
        b.charge(lr.states.len())?;
        for (q, s) in lr.states.iter().enumerate() {
            let shift = s.shift_goto_map_term.get(&t);
            let reductions = s.reduce_map.get(&t);
            if shift.is_none() && reductions.is_none() {
                continue;
            }
            if tail == READY {
                rules.push(Rule {
                    dst: (READY, q),
                    src: (p, q),
                    retain: false,
                });
            }
            if let Some(&z) = shift {
                if t.is_term() {
                    rules.push(Rule {
                        dst: (p, q),
                        src: (tail, z),
                        retain: true,
                    });
                }
            }
            for &r in reductions.into_iter().flatten() {
                b.charge(1)?;
                let rule = &lr.grammar.rules[r].rule;
                let n = rule.rhs.len();
                if n == 0 {
                    if let Some(&z) = s.shift_goto_map_nonterm.get(&rule.lhs) {
                        rules.push(Rule {
                            dst: (p, q),
                            src: (p, z),
                            retain: true,
                        });
                    }
                    continue;
                }
                // Read one state now, pop n-1 more, then consult goto on
                // the exposed state without consuming the lookahead.
                let pop = if let Some(&pop) = self.reductions.get(&(p, r)) {
                    pop
                } else {
                    b.charge(n + lr.states.len())?;
                    let mut pop = self.fresh(None)?;
                    for (x, state) in lr.states.iter().enumerate() {
                        if let Some(&z) = state.shift_goto_map_nonterm.get(&rule.lhs) {
                            rules.push(Rule {
                                dst: (pop, x),
                                src: (p, z),
                                retain: true,
                            });
                        }
                    }
                    for _ in 1..n {
                        pop = self.fresh(Some(pop))?;
                    }
                    self.reductions.insert((p, r), pop);
                    pop
                };
                self.add((p, q), pop)?;
            }
        }
        Ok(())
    }

    // Prepend a required terminal to a previously saturated suffix. Only
    // publish the new control after its entire fixed point has been computed.
    fn prepend<N: Copy + Ord>(
        &mut self,
        lr: &Analysis<T, N>,
        t: Token<T>,
        tail: Control,
        b: &mut Budget,
    ) -> Search<Control> {
        if let Some(&p) = self.words.get(&(t, tail)) {
            return Ok(p);
        }
        let p = self.fresh(None)?;
        let mut rules = Vec::new();
        self.token_rules(lr, t, p, tail, &mut rules, b)?;
        self.saturate(rules, b)?;
        self.words.insert((t, tail), p);
        Ok(p)
    }

    fn common<N: Copy + Ord>(
        &mut self,
        lr: &Analysis<T, N>,
        site: &super::Site<T>,
        word: &[Token<T>],
        b: &mut Budget,
    ) -> Search<bool> {
        let (q, t) = (site.state, site.term);
        let mut tail = READY;
        for &u in word.iter().rev() {
            tail = self.prepend(lr, u, tail, b)?;
        }
        let p = self.prepend(lr, t, tail, b)?;
        let forced = |action: &ConflictAction, b: &mut Budget| -> Search<BTreeSet<Control>> {
            let (start, z) = match action {
                ConflictAction::Shift { .. } => (tail, lr.states[q].shift_goto_map_term[&t]),
                ConflictAction::Reduce { production_idx: r } => {
                    let rule = &lr.grammar.rules[*r].rule;
                    if !rule.rhs.is_empty() {
                        return Ok(BTreeSet::from([*self
                            .reductions
                            .get(&(p, *r))
                            .ok_or(Stop::Unknown)?]));
                    }
                    (
                        p,
                        *lr.states[q]
                            .shift_goto_map_nonterm
                            .get(&rule.lhs)
                            .ok_or(Stop::Unknown)?,
                    )
                }
            };
            self.path(start, &[q, z], b)
        };
        let left = forced(site.actions[0], b)?;
        let right = forced(site.actions[1], b)?;
        // Read the same stack on both sides, intersecting with reverse LR
        // paths. Spurious paths can prevent a proof but cannot create one.
        let mut seen = BTreeSet::new();
        let mut todo = Vec::new();
        for x in left {
            for &y in &right {
                b.charge(1)?;
                seen.insert((q, x, y));
                todo.push((q, x, y));
            }
        }
        let rev = lr.predecessors.as_ref().ok_or(Stop::Unknown)?;
        while let Some((s, x, y)) = todo.pop() {
            if (s, x, y) == (0, FINAL, FINAL) {
                return Ok(true);
            }
            for &u in &rev[s] {
                let xs = self.read((x, u), b)?;
                let ys = self.read((y, u), b)?;
                for &a in &xs {
                    for &v in &ys {
                        b.charge(1)?;
                        if seen.insert((u, a, v)) {
                            todo.push((u, a, v));
                        }
                    }
                }
            }
        }
        Ok(false)
    }

    pub(super) fn refine<N: Copy + Ord>(
        &mut self,
        lr: &Analysis<T, N>,
        site: &super::Site<T>,
        b: &mut Budget,
    ) -> Search<Option<usize>> {
        let mut frontier = vec![Vec::new()];
        for k in 2..=REFINE_DEPTH {
            let mut next = Vec::new();
            for mut w in frontier {
                w.push(Token::Eof);
                if self.common(lr, site, &w, b)? {
                    return Ok(None);
                }
                for i in 0..self.alphabet.len() {
                    b.charge(1)?;
                    *w.last_mut().unwrap() = self.alphabet[i];
                    if self.common(lr, site, &w, b)? {
                        next.push(w.clone());
                    }
                }
            }
            if next.is_empty() {
                return Ok(Some(k));
            }
            frontier = next;
        }
        Ok(None)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builder::{DiagnosticCollector, Grammar};
    use crate::production::Precedence;

    #[test]
    fn partial_saturation_cannot_be_used_as_a_negative_answer() {
        let mut grammar = Grammar::new();
        let a = Token::Terminal('a');
        let z = Token::Terminal('z');
        let s = Symbol::NonTerminal('S');
        grammar.add_rule(
            'G',
            vec![s, Symbol::Terminal(Token::Eof)],
            Precedence::None,
            0,
        );
        grammar.add_rule(
            'S',
            vec![Symbol::Terminal(a), s, Symbol::Terminal(z)],
            Precedence::None,
            0,
        );
        grammar.add_rule('S', vec![], Precedence::None, 0);
        let table = grammar
            .build('G', &mut DiagnosticCollector::new(false))
            .unwrap();
        let lr = Analysis::new(&grammar, &table.states);
        let mut b = Budget(100_000);
        let mut m = Automaton::build(&lr, 'G', &mut b).ok().unwrap();
        let tail = m.words[&(z, READY)];
        assert!(
            m.prepend(&lr, a, tail, &mut Budget(table.states.len()))
                .is_err()
        );
        assert!(!m.words.contains_key(&(a, tail)));
        let p = m.prepend(&lr, a, tail, &mut b).ok().unwrap();
        assert!(m.path(p, &[0], &mut b).ok().unwrap().contains(&FINAL));
        assert!(matches!(m.accepts_next(&[0], z, &mut b), Ok(false)));
    }
}
