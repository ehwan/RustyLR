//! Compare the actions that remain on each production path when inserting
//! an empty decision before an optional item. Splitting a shared shift can
//! change a conflict several symbols later, including in another production.

mod recovery;

use std::collections::{BTreeMap, BTreeSet};

use rusty_lr_core::builder::{DiagnosticCollector, State};
use rusty_lr_core::{Symbol, TerminalSymbol};

#[cfg(feature = "verification")]
use super::super::verification::normalization::Trace;
use super::{Grammar, ParseError, TerminalClass};
use crate::symbol::MappedSymbol;

type Term = TerminalSymbol<TerminalClass>;
type Row = State<Term, usize>;
type Builder = rusty_lr_core::builder::Grammar<Term, usize>;
type Firsts = rusty_lr_core::hash::HashMap<usize, (BTreeSet<Term>, bool)>;

pub(super) struct Table {
    pub(super) builder: Builder,
    pub(super) states: Vec<Row>,
    pub(super) collector: DiagnosticCollector<Term, usize>,
}

// Identify a change by its position in the *plain* table. Trial state
// numbers can change every time we add or remove a decision.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
enum Change {
    Shift(usize, Term),
    Reduce(usize, Term, usize),
    MissingGoto(usize, usize),
    MissingTake(usize, usize),
    Cycle,
    Build,
}

// A call pairs entry rows and fixes the lookahead on which its child
// must finish. An earlier reduction may also have fixed the next input
// token. A shift releases that constraint.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Call {
    rows: (usize, usize),
    nt: usize,
    input: Option<Term>,
    follow: Option<Term>,
}

#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
struct Cursor {
    call: Call,
    rule: usize,
    dot: usize,
    rows: (usize, usize),
    input: Option<Term>,
}

impl Call {
    fn enter(self, rules: &[Vec<usize>], pending: &mut Vec<Cursor>) {
        pending.extend(rules[self.nt].iter().map(|&rule| Cursor {
            call: self,
            rule,
            dot: 0,
            rows: self.rows,
            input: self.input,
        }));
    }
}

impl Table {
    fn resolved(&self) -> bool {
        let d = &self.collector;
        !d.reduce_reduce_resolved.is_empty()
            || !d.shift_reduce_resolved_shift.is_empty()
            || !d.shift_reduce_resolved_reduce.is_empty()
    }

    // FIRST(suffix · lookahead) for the production we are about to enter.
    // A row can contain lookaheads from other callers, so comparing its
    // entire reduction set would reject harmless splits.
    fn following(
        firsts: &Firsts,
        suffix: &[Symbol<Term, usize>],
        lookahead: Option<Term>,
        out: &mut BTreeSet<Term>,
    ) {
        out.clear();
        for symbol in suffix {
            match symbol {
                Symbol::Terminal(t) => {
                    out.insert(*t);
                    return;
                }
                Symbol::NonTerminal(n) => {
                    let (first, nullable) = &firsts[n];
                    out.extend(first);
                    if !nullable {
                        return;
                    }
                }
            }
        }
        out.extend(lookahead);
    }

    // With optimization disabled, a production can have a terminal
    // prefix but no finite continuation. Exclude it from FIRST as well as
    // the walk. Nullability is unchanged: an empty derivation is finite.
    // Keep the actual LR rows, since a dead rule can still prune a live one.
    fn productive_firsts(&self, rules: &[Vec<usize>]) -> Firsts {
        let mut firsts = self.builder.firsts.clone();
        for (terms, _) in firsts.values_mut() {
            terms.clear();
        }
        let mut terms = BTreeSet::new();
        loop {
            let mut changed = false;
            for &id in rules.iter().flatten() {
                let rule = &self.builder.rules[id].rule;
                Self::following(&firsts, &rule.rhs, None, &mut terms);
                let current = &mut firsts.get_mut(&rule.lhs).unwrap().0;
                let before = current.len();
                current.append(&mut terms);
                changed |= before != current.len();
            }
            if !changed {
                return firsts;
            }
        }
    }

    // Walk each production in both tables. Resume a caller only once a
    // common child derivation has actually reduced on its lookahead. A
    // syntactic goto can exist even when %dprec removed the only way to
    // reach it on this token. Sharing waiters handles left recursion.
    fn changes(
        &self,
        plain: &Table,
        start: usize,
        first_marker: usize,
        grammar: &Grammar,
    ) -> BTreeSet<Change> {
        let mut changes = BTreeSet::new();
        if !self.resolved() && !plain.resolved() {
            return changes;
        }
        let productive = grammar.productive_nonterminals();
        let mut rules = vec![Vec::new(); productive.len()];
        let mut pruned = false;
        for (id, rule) in self.builder.rules.iter().enumerate() {
            if rule
                .rule
                .rhs
                .iter()
                .any(|x| matches!(*x, Symbol::NonTerminal(n) if !productive[n]))
            {
                pruned = true;
            } else {
                rules[rule.rule.lhs].push(id);
            }
        }
        let filtered = pruned.then(|| self.productive_firsts(&rules));
        let firsts = filtered.as_ref().unwrap_or(&self.builder.firsts);
        let mut pending = Vec::new();
        let mut seen = BTreeSet::new();
        let mut waiting = BTreeMap::<Call, Vec<Cursor>>::new();
        let mut complete = BTreeSet::new();
        let mut follow = BTreeSet::new();
        Call {
            rows: (0, 0),
            nt: start,
            input: None,
            follow: None,
        }
        .enter(&rules, &mut pending);
        while let Some(cursor) = pending.pop() {
            if !seen.insert(cursor) {
                continue;
            }
            let (a, b) = cursor.rows;
            let row = &plain.states[a];
            let trial = &self.states[b];
            let call = cursor.call;
            let rhs = &self.builder.rules[cursor.rule].rule.rhs;
            let accepts = |t| cursor.input.is_none_or(|input| input == t);
            let Some(&symbol) = rhs.get(cursor.dot) else {
                let Some(t) = call.follow.filter(|&t| accepts(t)) else {
                    continue;
                };
                let reduces = |s: &Row| {
                    s.reduce_map
                        .get(&t)
                        .is_some_and(|rs| rs.contains(&cursor.rule))
                };
                if reduces(row) != reduces(trial) {
                    changes.insert(Change::Reduce(a, t, cursor.rule));
                } else if reduces(row) && complete.insert(call) {
                    pending.extend(waiting.remove(&call).unwrap_or_default());
                }
                continue;
            };
            let next = Cursor {
                dot: cursor.dot + 1,
                ..cursor
            };
            match symbol {
                Symbol::Terminal(t) => {
                    if !accepts(t) {
                        continue;
                    }
                    match (
                        row.shift_goto_map_term.get(&t),
                        trial.shift_goto_map_term.get(&t),
                    ) {
                        (Some(&x), Some(&y)) => pending.push(Cursor {
                            rows: (x, y),
                            input: None,
                            ..next
                        }),
                        (None, None) => {}
                        _ => {
                            changes.insert(Change::Shift(a, t));
                        }
                    }
                }
                Symbol::NonTerminal(n) => {
                    let Some(&y) = trial.shift_goto_map_nonterm.get(&n) else {
                        changes.insert(Change::MissingGoto(a, n));
                        continue;
                    };
                    Self::following(firsts, &rhs[next.dot..], call.follow, &mut follow);
                    if n >= first_marker {
                        // Only the trial consumes this internal empty rule.
                        // Its reduction must exist on every possible next token.
                        follow.retain(|&t| accepts(t));
                        if follow.is_empty() {
                            continue;
                        }
                        let [take] = rules[n].as_slice() else {
                            changes.insert(Change::MissingTake(a, n));
                            continue;
                        };
                        if follow
                            .iter()
                            .all(|t| trial.reduce_map.get(t).is_some_and(|rs| rs.contains(take)))
                        {
                            pending.push(Cursor {
                                rows: (a, y),
                                ..next
                            });
                        } else {
                            changes.insert(Change::MissingTake(a, n));
                        }
                        continue;
                    }
                    let Some(&x) = row.shift_goto_map_nonterm.get(&n) else {
                        changes.insert(Change::MissingGoto(a, n));
                        continue;
                    };
                    let (first, nullable) = &firsts[&n];
                    for &t in &follow {
                        if let Some(input) = cursor.input
                            && !first.contains(&input)
                            && !(*nullable && input == t)
                        {
                            continue;
                        }
                        let child = Call {
                            rows: cursor.rows,
                            nt: n,
                            input: cursor.input,
                            follow: Some(t),
                        };
                        let resume = Cursor {
                            rows: (x, y),
                            input: Some(t),
                            ..next
                        };
                        if complete.contains(&child) {
                            pending.push(resume);
                        } else {
                            let callers = waiting.entry(child).or_default();
                            if callers.is_empty() {
                                child.enter(&rules, &mut pending);
                            }
                            callers.push(resume);
                        }
                    }
                }
            }
        }
        changes
    }
}

impl Grammar {
    pub(super) fn optional_table(
        &self,
        start: usize,
        plain_from: Option<usize>,
    ) -> Result<Table, ParseError> {
        let mut builder = self.create_builder_from_current_rules();
        if let Some(first) = plain_from {
            // Keep definitions unreachable so production IDs stay aligned.
            for rule in &mut builder.rules {
                rule.rule
                    .rhs
                    .retain(|s| !matches!(*s, Symbol::NonTerminal(id) if id >= first));
            }
        }
        let mut collector = DiagnosticCollector::metadata_only();
        let states = if self.lalr {
            builder.build_lalr(start, &mut collector)
        } else {
            builder.build(start, &mut collector)
        }
        .map_err(|err| self.table_error(err))?
        .states;
        Ok(Table {
            builder,
            states,
            collector,
        })
    }

    fn try_takes(
        &self,
        plain: &Table,
        start: usize,
        first: usize,
        #[cfg(feature = "verification")] trace: &mut Option<Trace>,
    ) -> Result<Table, BTreeSet<Change>> {
        let trial = self
            .optional_table(start, None)
            .map_err(|_| BTreeSet::from([Change::Build]))?;
        // The replay needs all attempted grammars, including rejected prefixes.
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.attempt(&trial.builder, &trial.states, &trial.collector);
        }
        let mut changes = trial.changes(plain, start, first, self);
        if self.find_glr_reduction_cycle(&trial.states).is_some() {
            changes.insert(Change::Cycle);
        }
        if changes.is_empty() {
            Ok(trial)
        } else {
            Err(changes)
        }
    }

    // Prefer all decisions together. Two prefixes that share a conflict
    // can be safe together even when either one alone changes the language.
    pub(super) fn select_takes(
        &mut self,
        start: usize,
        first: usize,
        plain: Table,
        #[cfg(feature = "verification")] trace: &mut Option<Trace>,
    ) -> Result<Table, ParseError> {
        #[cfg(feature = "verification")]
        if let Some(trace) = trace {
            trace.plain(&plain.builder, &plain.states, &plain.collector);
        }
        self.guard_recovery(&plain, first);
        let mut changes = match self.try_takes(
            &plain,
            start,
            first,
            #[cfg(feature = "verification")]
            trace,
        ) {
            Ok(table) => return Ok(table),
            Err(changes) => changes,
        };

        let mut sources = Vec::new();
        let mut count = 0;
        for (n, nt) in self.nonterminals[..first].iter().enumerate() {
            for (r, rule) in nt.rules.iter().enumerate() {
                let takes = rule.tokens.iter().filter(|t| is_take(t, first)).count();
                if takes > 0 {
                    sources.push((n, r, rule.tokens.clone()));
                    count += takes;
                }
            }
        }
        let restore = |grammar: &mut Grammar, prefix: &[bool]| {
            let mut flags = prefix.iter().copied();
            for (n, r, original) in &sources {
                let tokens = &mut grammar.nonterminals[*n].rules[*r].tokens;
                tokens.clear();
                tokens.extend(
                    original
                        .iter()
                        .filter(|t| !is_take(t, first) || flags.next().unwrap_or(false))
                        .cloned(),
                );
            }
        };
        let mut enabled = vec![true; count];
        while let Some(&change) = changes.first() {
            // Find adjacent prefixes where this particular change appears.
            // The empty prefix is the plain table and the full one fails.
            // Other changes are irrelevant to this search. We only need
            // one such boundary, so validity need not be monotone.
            let (mut good, mut bad) = (0, count);
            while bad - good > 1 {
                let mid = good + (bad - good) / 2;
                restore(self, &enabled[..mid]);
                if self
                    .try_takes(
                        &plain,
                        start,
                        first,
                        #[cfg(feature = "verification")]
                        trace,
                    )
                    .is_err_and(|observed| observed.contains(&change))
                {
                    bad = mid;
                } else {
                    good = mid;
                }
            }
            // Remove just that occurrence and recheck the whole grammar.
            // A rejected choice cannot disable an unrelated use of the
            // same helper, even when the two start in the same state.
            if good == count || !enabled[good] {
                self.discard_takes(first);
                return self.optional_table(start, None);
            }
            enabled[good] = false;
            restore(self, &enabled);
            match self.try_takes(
                &plain,
                start,
                first,
                #[cfg(feature = "verification")]
                trace,
            ) {
                Ok(_) => break,
                Err(next) => changes = next,
            }
        }
        self.compact_takes(first);
        if let Ok(table) = self.try_takes(
            &plain,
            start,
            first,
            #[cfg(feature = "verification")]
            trace,
        ) {
            return Ok(table);
        }
        // Compaction only renumbers synthetic symbols. Fail closed even
        // if a future builder starts making decisions based on their IDs.
        self.discard_takes(first);
        self.optional_table(start, None)
    }

    pub(super) fn discard_takes(&mut self, first: usize) {
        for nt in &mut self.nonterminals[..first] {
            for rule in &mut nt.rules {
                rule.tokens.retain(|t| !is_take(t, first));
            }
        }
        self.compact_takes(first);
    }

    // Only the appended synthetic nonterminals can move. No original
    // production, start symbol or user binding is renumbered.
    fn compact_takes(&mut self, first: usize) {
        let mut live = vec![false; self.nonterminals.len() - first];
        for nt in &self.nonterminals[..first] {
            for token in nt.rules.iter().flat_map(|rule| &rule.tokens) {
                if let Symbol::NonTerminal(n) = token.symbol
                    && n >= first
                {
                    live[n - first] = true;
                }
            }
        }
        let mut remap = Vec::new();
        for (nt, keep) in self.nonterminals.split_off(first).into_iter().zip(live) {
            let new = self.nonterminals.len();
            remap.push(new);
            if keep {
                *self.nonterminals_index.get_mut(nt.name.value()).unwrap() = new;
                self.nonterminals.push(nt);
            } else {
                self.nonterminals_index.remove(nt.name.value());
            }
        }
        for nt in &mut self.nonterminals[..first] {
            for token in nt.rules.iter_mut().flat_map(|rule| &mut rule.tokens) {
                if let Symbol::NonTerminal(n) = &mut token.symbol
                    && *n >= first
                {
                    *n = remap[*n - first];
                }
            }
        }
    }
}

fn is_take(token: &MappedSymbol, first: usize) -> bool {
    matches!(token.symbol, Symbol::NonTerminal(id) if id >= first)
}
