//! Entry point validation and reductions that can repeat on a single lookahead.
use std::collections::{BTreeMap, BTreeSet};

use rusty_lr_core::builder::State;
use rusty_lr_core::{Symbol, TerminalSymbol};

use super::{Grammar, TerminalClass};
use crate::error::ParseError;

type Term = TerminalSymbol<TerminalClass>;

// A goto from a particular stack base, with the lookahead held fixed.
type Goto = (usize, usize, Term);

pub(super) struct CycleCandidates {
    pub(super) preserve_units: Vec<bool>,
    pub(super) nullable_prefix: bool,
}

struct Reduction {
    target: Goto,
    first: Option<Goto>,
    rule: usize,
    pending: usize,
}

impl Grammar {
    pub(super) fn table_error(
        &self,
        err: rusty_lr_core::builder::BuildError<Term, usize>,
    ) -> ParseError {
        ParseError::TableConstruction {
            location: self.start_rule_names[0].location(),
            reason: format!("{err:?}"),
        }
    }

    // LSP hover and completion also construct Grammar for unfinished rules.
    // Require productivity only when preparing to generate a parser.
    pub(super) fn validate_starts(&self) -> Result<(), ParseError> {
        let productive = self.productive_nonterminals();
        for start in &self.start_rule_names {
            if !productive[self.nonterminals_index[start.value()]] {
                return Err(ParseError::UnproductiveStart {
                    location: start.location(),
                    name: start.value().clone(),
                });
            }
        }
        Ok(())
    }

    pub(super) fn productive_nonterminals(&self) -> Vec<bool> {
        self.derivable(true)
    }

    // Count unresolved occurrences, including repeated occurrences of the same symbol.
    fn derivable(&self, allow_terminals: bool) -> Vec<bool> {
        let mut result = vec![false; self.nonterminals.len()];
        let mut uses = vec![Vec::new(); result.len()];
        let mut remaining = Vec::new();
        let mut ready = Vec::new();
        for (lhs, nt) in self.nonterminals.iter().enumerate() {
            for rule in &nt.rules {
                let mut count = 0;
                for token in &rule.tokens {
                    match token.symbol {
                        Symbol::NonTerminal(n) => {
                            uses[n].push((lhs, remaining.len()));
                            count += 1;
                        }
                        Symbol::Terminal(_) if !allow_terminals => count += 1,
                        _ => {}
                    }
                }
                remaining.push(count);
                if count == 0 {
                    ready.push(lhs);
                }
            }
        }
        while let Some(n) = ready.pop() {
            if std::mem::replace(&mut result[n], true) {
                continue;
            }
            for &(lhs, rule) in &uses[n] {
                remaining[rule] -= 1;
                if remaining[rule] == 0 {
                    ready.push(lhs);
                }
            }
        }
        result
    }

    // Keep original unit productions on paths to nullable-context cycles.
    // Inlining B in A -> B | x, B -> A would hide B and its source location.
    pub(super) fn cycle_candidates(&self) -> CycleCandidates {
        let mut nullable_prefix = false;
        let nullable = self.derivable(false);
        let mut parents = vec![Vec::new(); nullable.len()];
        let mut degree = vec![0usize; nullable.len()];
        for (lhs, nt) in self.nonterminals.iter().enumerate() {
            for rule in &nt.rules {
                // Prefix recursion like X -> A X t, A -> epsilon can grow
                // the stack forever even though the suffix contains a terminal.
                if let [first, second, ..] = rule.tokens.as_slice() {
                    nullable_prefix |= matches!(first.symbol, Symbol::NonTerminal(n) if nullable[n])
                        && matches!(second.symbol, Symbol::NonTerminal(_));
                }
                let nonempty = rule
                    .tokens
                    .iter()
                    .filter(|tok| !matches!(tok.symbol, Symbol::NonTerminal(n) if nullable[n]))
                    .count();
                if nonempty > 1 {
                    continue;
                }
                for tok in &rule.tokens {
                    if let Symbol::NonTerminal(n) = tok.symbol {
                        if nonempty == 0 || !nullable[n] {
                            parents[n].push(lhs);
                            degree[lhs] += 1;
                        }
                    }
                }
            }
        }
        let mut sinks: Vec<_> = (0..degree.len()).filter(|&i| degree[i] == 0).collect();
        while let Some(n) = sinks.pop() {
            for &parent in &parents[n] {
                degree[parent] -= 1;
                if degree[parent] == 0 {
                    sinks.push(parent);
                }
            }
        }
        CycleCandidates {
            preserve_units: degree.into_iter().map(|d| d != 0).collect(),
            nullable_prefix,
        }
    }

    pub(super) fn needs_cycle_check(&self) -> bool {
        let candidates = self.cycle_candidates();
        candidates.nullable_prefix || candidates.preserve_units.contains(&true)
    }

    pub(super) fn reduction_cycle(&self, states: &[State<Term, usize>]) -> Option<ParseError> {
        let nullable = self.derivable(false);
        // A reduction can replace a single stack symbol X by Y iff Y -> X beta
        // and beta can be built above X without shifting. A terminal X can never
        // be recreated by reductions. Only consider nonterminal first symbols.
        // With %nooptim, gotos for unproductive symbols may remain in the
        // automaton, but no finite reduction sequence can put them on a stack.
        let productive = self.productive_nonterminals();
        let mut candidates = vec![Vec::new(); nullable.len()];
        let mut id = 0;
        for (lhs, nt) in self.nonterminals.iter().enumerate() {
            for rule in &nt.rules {
                if rule.tokens.iter().enumerate().all(|(i, tok)| {
                    matches!(tok.symbol, Symbol::NonTerminal(n) if (i == 0 && productive[n]) || nullable[n])
                }) {
                    candidates[lhs].push((id, rule));
                }
                id += 1;
            }
        }

        let mut reductions = Vec::new();
        let mut waiting = BTreeMap::<Goto, Vec<usize>>::new();
        let mut ready = Vec::new();
        for (base, state) in states.iter().enumerate() {
            for &lhs in state.shift_goto_map_nonterm.keys() {
                'rules: for &(rule_id, rule) in &candidates[lhs] {
                    let mut q = base;
                    let mut path = Vec::new();
                    for token in &rule.tokens {
                        let Symbol::NonTerminal(n) = token.symbol else {
                            unreachable!()
                        };
                        path.push((q, n));
                        let Some(&next) = states[q].shift_goto_map_nonterm.get(&n) else {
                            continue 'rules;
                        };
                        q = next;
                    }
                    // Use the actions that survived precedence resolution, even in
                    // cells without conflicts. A sole remaining action can loop.
                    for (&t, actions) in &states[q].reduce_map {
                        if !actions.contains(&rule_id) {
                            continue;
                        }
                        let i = reductions.len();
                        let first = path.first().map(|&(q, n)| (q, n, t));
                        let count = path.len().saturating_sub(1);
                        reductions.push(Reduction {
                            target: (base, lhs, t),
                            first,
                            rule: rule_id,
                            pending: count,
                        });
                        if count == 0 {
                            ready.push(i);
                        }
                        for &(q, n) in path.iter().skip(1) {
                            waiting.entry((q, n, t)).or_default().push(i);
                        }
                    }
                }
            }
        }

        // Two ways to run forever: replace the top symbol cyclically at
        // the same depth, or keep pushing nullable symbols at increasing depths.
        let mut replace = BTreeMap::new();
        let mut push = BTreeMap::new();
        let mut empty = BTreeSet::new();
        while let Some(i) = ready.pop() {
            let Reduction {
                target,
                first,
                rule,
                ..
            } = reductions[i];
            let (q, n, t) = target;
            if let Some(src) = first {
                replace
                    .entry(src)
                    .or_insert_with(Vec::new)
                    .push((target, rule));
                if !empty.contains(&src) {
                    // The suffix is ready. Wait for X itself before treating Y as nullable.
                    reductions[i].pending = 1;
                    waiting.entry(src).or_default().push(i);
                    reductions[i].first = None;
                    continue;
                }
            }
            if empty.insert(target) {
                let to = states[q].shift_goto_map_nonterm[&n];
                push.entry((q, t))
                    .or_insert_with(Vec::new)
                    .push(((to, t), rule));
                for w in waiting.remove(&target).unwrap_or_default() {
                    reductions[w].pending -= 1;
                    if reductions[w].pending == 0 {
                        ready.push(w);
                    }
                }
            }
        }
        let (ids, t) = cycle(&replace)
            .map(|(id, src)| (id, src.2))
            .or_else(|| cycle(&push).map(|(id, src)| (id, src.1)))?;
        let (lhs, local) = self.rule_id_to_indices(ids[0])?;
        let productions = ids
            .iter()
            .take(6)
            .map(|&id| {
                let (lhs, local) = self.rule_id_to_indices(id).unwrap();
                self.production_pretty_name(lhs, &self.nonterminals[lhs].rules[local].tokens)
            })
            .collect::<Vec<_>>();
        let rule = &self.nonterminals[lhs].rules[local];
        Some(ParseError::ReductionCycle {
            location: rule.location(),
            productions,
            lookahead: self.format_terminal_prose(t),
        })
    }
}

// Iterative DFS avoids overflowing the generator's stack on long unit chains.
fn cycle<K: Copy + Ord>(edges: &BTreeMap<K, Vec<(K, usize)>>) -> Option<(Vec<usize>, K)> {
    let mut visited = BTreeSet::new();
    let mut active = BTreeSet::new();
    for &root in edges.keys() {
        if !visited.insert(root) {
            continue;
        }
        active.insert(root);
        let mut stack = vec![(root, edges[&root].iter())];
        let mut path = Vec::new();
        while let Some((node, children)) = stack.last_mut() {
            let Some(&(next, rule)) = children.next() else {
                active.remove(node);
                stack.pop();
                path.pop();
                continue;
            };
            if active.contains(&next) {
                let start = stack.iter().position(|&(n, _)| n == next).unwrap();
                path.push(rule);
                return Some((path.split_off(start), next));
            }
            if visited.insert(next) {
                if let Some(children) = edges.get(&next) {
                    active.insert(next);
                    path.push(rule);
                    stack.push((next, children.iter()));
                }
            }
        }
    }
    None
}
