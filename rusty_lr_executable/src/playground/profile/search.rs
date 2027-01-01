//! Bounded witness search for unresolved shift/reduce cells. LR gotos
//! supply inexpensive prefix guesses. Only complete replays count as evidence.
use super::super::timeline::{Action, Event, actions, classify, entry, goto};
use super::{Project, Reading, reading};
use rusty_lr_core::{Symbol, TerminalSymbol};
use rusty_lr_parser::grammar::Grammar;
use serde::Serialize;
use std::cmp::Reverse;
use std::collections::{BTreeMap, BTreeSet, BinaryHeap};

type Term = TerminalSymbol<usize>;
type Word = Vec<usize>;
type Stack = Vec<usize>;

const MAX_TOKENS: usize = 48;
const MAX_EXAMPLES: usize = 16;
const MAX_CHECKS: usize = 128;
const MAX_CONTEXTS: usize = 3;
const MAX_PENDING: usize = 4096;

#[derive(Serialize)]
pub struct Search {
    /// Number of shift/reduce cells in the final none table, across starts.
    pub cells: usize,
    pub explored: usize,
    pub checked: usize,
    pub incomplete: usize,
    pub max_tokens: usize,
}

// Pick a concrete representative for each class. Prefer readable literals
// and handle the implicit fallback by taking a gap in the declared ranges.
fn alphabet(g: &Grammar) -> Vec<Option<Vec<u8>>> {
    g.terminal_classes
        .iter()
        .enumerate()
        .map(|(id, class)| {
            if !g.is_char && !g.is_u8 {
                let terminal = class
                    .terminals
                    .iter()
                    .find(|&&t| t != g.other_terminal_index);
                return terminal
                    .map(|&t| g.term_pretty_name(t).into_bytes())
                    .or_else(|| (id == g.other_terminal_class_id).then(|| b"<Others>".to_vec()));
            }
            let mut ranges = class.ranges.clone();
            if id == g.other_terminal_class_id {
                let mut start = 0;
                let end = if g.is_u8 { 256 } else { 0x110000 };
                for (lo, hi) in g.range_resolver.iter().chain([(end, end)]) {
                    if start < lo {
                        ranges.push((start, lo - 1));
                    }
                    start = hi + 1;
                }
            }
            let value = "axi0A_ "
                .chars()
                .map(u32::from)
                .chain(33..=126)
                .find(|v| ranges.iter().any(|&(lo, hi)| lo <= *v && *v <= hi))
                .or_else(|| {
                    ranges.iter().find_map(|&(lo, hi)| {
                        let ch = if (0xd800..=0xdfff).contains(&lo) {
                            0xe000
                        } else {
                            lo
                        };
                        (ch <= hi).then_some(ch)
                    })
                })?;
            if g.is_u8 {
                Some(vec![u8::try_from(value).ok()?])
            } else {
                Some(char::from_u32(value)?.to_string().into_bytes())
            }
        })
        .collect()
}

fn render(g: &Grammar, letters: &[Option<Vec<u8>>], word: &[usize]) -> Option<String> {
    let mut bytes = vec![];
    for &id in word {
        if !bytes.is_empty() && !g.is_char && !g.is_u8 {
            bytes.push(b' ');
        }
        bytes.extend_from_slice(letters[id].as_ref()?);
    }
    // The input API accepts UTF-8, even for byte grammars. Never replace
    // invalid sequences with a token that can take a different action.
    let text = String::from_utf8(bytes).ok()?;
    let classes = classify(g, &text).ok()?;
    classes
        .iter()
        .map(|c| c.0)
        .eq(word.iter().copied())
        .then_some(text)
}

fn expand(rhs: &[Symbol<Term, usize>], words: &[Option<Word>]) -> Option<Word> {
    let mut word = vec![];
    for sym in rhs {
        match *sym {
            Symbol::Terminal(Term::Terminal(t)) => word.push(t),
            Symbol::NonTerminal(n) => word.extend_from_slice(words[n].as_ref()?),
            _ => return None,
        }
        if word.len() > MAX_TOKENS {
            return None;
        }
    }
    Some(word)
}

// Minimize terminal yield length, including epsilon. Error and virtual
// symbols cannot appear in a concrete example.
fn shortest(g: &Grammar, alphabet: &[Option<Vec<u8>>]) -> Vec<Option<Word>> {
    let length = |word: &Word| {
        let bytes: usize = word
            .iter()
            .map(|&id| alphabet[id].as_ref().map_or(1024, Vec::len))
            .sum();
        (word.len(), bytes)
    };
    let mut words = vec![None::<Word>; g.nonterminals.len()];
    for _ in 0..=MAX_TOKENS {
        let mut changed = false;
        for production in &g.builder.rules {
            let rule = &production.rule;
            let Some(word) = expand(&rule.rhs, &words) else {
                continue;
            };
            if words[rule.lhs]
                .as_ref()
                .is_none_or(|old| length(&word) < length(old))
            {
                words[rule.lhs] = Some(word);
                changed = true;
            }
        }
        if !changed {
            break;
        }
    }
    words
}

// A state number alone loses the caller. Keep a few distinct incoming
// stacks, ordered by concrete prefix length, from the requested start.
fn prefixes(g: &Grammar, initial: usize, words: &[Option<Word>]) -> Vec<Vec<(Word, Stack)>> {
    let mut paths = vec![vec![]; g.states.len()];
    let mut todo = BinaryHeap::from([Reverse((0, vec![], vec![initial]))]);
    let mut budget = 50_000;
    while let Some(Reverse((_, prefix, stack))) = todo.pop() {
        let s = *stack.last().unwrap();
        if paths[s].len() >= MAX_CONTEXTS || stack.len() > 96 {
            continue;
        }
        paths[s].push((prefix.clone(), stack.clone()));
        let row = &g.states[s];
        let mut push = |dest: usize, part: &[usize]| {
            if paths[dest].len() == MAX_CONTEXTS
                || prefix.len() + part.len() >= MAX_TOKENS
                || budget == 0
                || todo.len() >= MAX_PENDING
            {
                return;
            }
            budget -= 1;
            let mut next = stack.clone();
            next.push(dest);
            let mut word = prefix.clone();
            word.extend_from_slice(part);
            todo.push(Reverse((word.len(), word, next)));
        };
        for (term, edge) in &row.shift_goto_map_term {
            if let Term::Terminal(id) = *term {
                push(edge.state, &[id]);
            }
        }
        for &(n, ref edge) in &row.shift_goto_map_nonterm {
            if let Some(word) = &words[n] {
                push(edge.state, word);
            }
        }
    }
    paths
}

// Consume exactly one candidate lookahead. Reductions keep that lookahead
// and update the actual LR stack. A completion must shift EOF, not merely
// reach a row containing some reduction.
fn advance(g: &Grammar, stack: &Stack, term: Term, fuel: &mut usize, mut shift: impl FnMut(Stack)) {
    let mut todo = vec![stack.clone()];
    let mut seen = BTreeSet::new();
    while let Some(states) = todo.pop() {
        if *fuel == 0 {
            break;
        }
        *fuel -= 1;
        if states.len() > 160 || !seen.insert(states.clone()) {
            continue;
        }
        let state = *states.last().unwrap();
        for a in actions(g, state, term) {
            match a {
                Action::Shift { target, .. } => {
                    let mut next = states.clone();
                    next.push(target);
                    shift(next);
                }
                Action::Reduce { id } => {
                    let rule = &g.builder.rules[id].rule;
                    if rule.rhs.len() >= states.len() || todo.len() >= MAX_PENDING {
                        continue;
                    }
                    let mut next = states[..states.len() - rule.rhs.len()].to_vec();
                    if let Ok(dest) = goto(g, *next.last().unwrap(), rule.lhs) {
                        next.push(dest);
                        todo.push(next);
                    }
                }
            }
        }
    }
}

struct Finder<'a> {
    project: &'a Project,
    start: &'a str,
    alphabet: Vec<Option<Vec<u8>>>,
    summary: Search,
    examples: Vec<String>,
    checked: BTreeSet<Word>,
    covered: BTreeMap<(usize, usize, Reading), (usize, usize, usize)>,
    seeds: BTreeMap<(usize, usize), (Word, usize)>,
}

impl Finder<'_> {
    fn done(&self) -> bool {
        self.examples.len() >= MAX_EXAMPLES || self.summary.checked >= MAX_CHECKS
    }

    fn covered(&self, state: usize, id: usize) -> bool {
        [Reading::ShiftOnly, Reading::ReduceOnly, Reading::Both]
            .into_iter()
            .all(|category| self.covered.contains_key(&(state, id, category)))
    }

    fn verify(&mut self, word: &Word) {
        if !self.checked.insert(word.clone()) {
            return;
        }
        self.summary.checked += 1;
        let Some(input) = render(&self.project.grammar, &self.alphabet, word) else {
            self.summary.incomplete += 1;
            return;
        };
        let Ok(trace) = self.project.parse(&input, Some(self.start)) else {
            // In particular, a branch or trace limit must never turn
            // "both" into an apparent one-sided example.
            self.summary.incomplete += 1;
            return;
        };
        let mut adds_coverage = false;
        for (i, step) in trace.steps.iter().enumerate() {
            if matches!(step.event, Event::Fork { .. })
                && let Some(&id) = word.get(step.pos)
                && let Some(kind) = reading(&trace, i)
                && kind != Reading::Neither
            {
                // Only credit the actual cell and visit in the replay, even
                // when a guessed prefix went through a different production.
                self.seeds
                    .entry((step.state, id))
                    .or_insert_with(|| (word.clone(), step.pos));
                let key = (step.state, id, kind);
                let score = (word.len(), trace.branches.len(), self.examples.len());
                if self.covered.get(&key).is_none_or(|prior| score < *prior) {
                    self.covered.insert(key, score);
                    adds_coverage = true;
                }
            }
        }
        if adds_coverage {
            self.examples.push(input);
        }
    }

    // Reuse a successful outer context. Repeating the lookahead or inserting
    // a short production that contains it can distinguish a list item from
    // a nested declarator without rediscovering the entire closing suffix.
    fn extend(&mut self, state: usize, id: usize, words: &[Option<Word>]) {
        let Some((seed, pos)) = self.seeds.remove(&(state, id)) else {
            return;
        };
        let mut candidates = BTreeSet::from([(0, vec![id])]);
        for rule in &self.project.grammar.builder.rules {
            if let Some(part) = expand(&rule.rule.rhs, words)
                && (2..=5).contains(&part.len())
                && part.contains(&id)
            {
                let inner = part[1..part.len() - 1].contains(&id);
                candidates.insert((if inner { 1 } else { 2 }, part));
            }
        }
        for (_, part) in candidates.into_iter().take(12) {
            if self.done() || self.covered(state, id) {
                break;
            }
            if seed.len() + part.len() > MAX_TOKENS {
                continue;
            }
            let mut candidate = seed.clone();
            candidate.splice(pos + 1..pos + 1, part);
            self.verify(&candidate);
        }
    }

    fn complete(&mut self, prefix: &Word, stack: &Stack, id: usize, favor_shallow: bool) {
        let g = &self.project.grammar;
        let state = *stack.last().unwrap();
        let mut fuel = 24_000;
        // Favor continuations that reduce the stack. Breadth-first expansion
        // alone spends the budget on new declarations before closing a struct.
        let rank = |tokens: usize, depth: usize| {
            if favor_shallow {
                tokens + depth
            } else {
                tokens
            }
        };
        let mut pending = BinaryHeap::new();
        let mut word = prefix.clone();
        word.push(id);
        advance(g, stack, Term::Terminal(id), &mut fuel, |next| {
            pending.push(Reverse((rank(word.len(), next.len()), word.clone(), next)));
        });
        let mut seen = BTreeSet::new();
        let initial = self.summary.checked;
        while let Some(Reverse((_, word, states))) = pending.pop() {
            if fuel == 0
                || self.done()
                || self.covered(state, id)
                || self.summary.checked - initial >= 20
            {
                break;
            }
            if !seen.insert((word.clone(), states.clone())) {
                continue;
            }
            let mut accepts = false;
            advance(g, &states, Term::Eof, &mut fuel, |_| accepts = true);
            if accepts {
                self.verify(&word);
                if self.done() || self.covered(state, id) {
                    break;
                }
            }
            if word.len() >= MAX_TOKENS {
                continue;
            }
            let row = &g.states[*states.last().unwrap()];
            let terms = row
                .shift_goto_map_term
                .iter()
                .map(|p| p.0)
                .chain(row.reduce_map.iter().map(|p| p.0))
                .filter_map(Term::into_term)
                .collect::<BTreeSet<_>>();
            for t in terms {
                if fuel == 0 || pending.len() >= MAX_PENDING {
                    break;
                }
                advance(g, &states, Term::Terminal(t), &mut fuel, |next| {
                    if pending.len() < MAX_PENDING {
                        let mut extended = word.clone();
                        extended.push(t);
                        pending.push(Reverse((rank(extended.len(), next.len()), extended, next)));
                    }
                });
            }
        }
    }
}

pub(super) fn find(project: &Project, start: &str) -> Result<(Vec<String>, Search), String> {
    let g = &project.grammar;
    let (entry, _) = entry(g, Some(start))?;
    let [
        Action::Shift {
            target: initial, ..
        },
    ] = actions(g, 0, Term::VirtualStart(entry))[..]
    else {
        return Err("Missing start transition.".into());
    };
    let mut cells = vec![];
    for (state, row) in g.states.iter().enumerate() {
        for &(term, _) in &row.shift_goto_map_term {
            if let Term::Terminal(id) = term
                && row.reduce_map.binary_search_by_key(&term, |p| p.0).is_ok()
            {
                cells.push((state, id));
            }
        }
    }
    let mut finder = Finder {
        project,
        start,
        alphabet: alphabet(g),
        summary: Search {
            cells: cells.len(),
            explored: 0,
            checked: 0,
            incomplete: 0,
            max_tokens: MAX_TOKENS,
        },
        examples: vec![],
        checked: BTreeSet::new(),
        covered: BTreeMap::new(),
        seeds: BTreeMap::new(),
    };
    if !cells.is_empty() {
        let words = shortest(g, &finder.alphabet);
        let paths = prefixes(g, initial, &words);
        cells.sort_by_key(|&(state, _)| paths[state].first().map_or(usize::MAX, |p| p.0.len()));
        // Try one caller of each cell before trying additional contexts.
        let mut jobs = 0;
        for index in 0..MAX_CONTEXTS {
            for &(state, id) in &cells {
                if finder.done() || jobs >= 48 {
                    break;
                }
                if let Some((prefix, stack)) = paths[state].get(index)
                    && !finder.covered(state, id)
                {
                    if index == 0 {
                        finder.summary.explored += 1;
                    }
                    jobs += 1;
                    finder.complete(prefix, stack, id, true);
                    if !finder.done() && !finder.covered(state, id) {
                        finder.extend(state, id, &words);
                    }
                    if !finder.done() && !finder.covered(state, id) {
                        finder.complete(prefix, stack, id, false);
                    }
                }
            }
        }
    }
    let keep: BTreeSet<_> = finder.covered.values().map(|score| score.2).collect();
    let examples = finder
        .examples
        .into_iter()
        .enumerate()
        .filter_map(|(i, example)| keep.contains(&i).then_some(example))
        .collect();
    Ok((examples, finder.summary))
}

#[cfg(test)]
mod tests {
    use crate::playground::profile::{Reading, analyze};

    // Replaying the generated text through the public manual path must
    // reach the same fork with the same complete descendant outcomes.
    fn three(source: &str, start: Option<&str>) {
        let report = analyze(source, vec![], start, None).unwrap();
        let site = report
            .sites
            .iter()
            .find(|s| {
                s.examples.as_ref().is_some_and(|e| {
                    e.shift_only.is_some() && e.reduce_only.is_some() && e.both.is_some()
                })
            })
            .expect("all three witnesses for one cell");
        assert!(report.samples.iter().all(|s| s.weight.is_none()));
        assert!(site.weighted_first.is_none());
        let examples = site.examples.as_ref().unwrap();
        for (index, expected) in [
            (examples.shift_only, Reading::ShiftOnly),
            (examples.reduce_only, Reading::ReduceOnly),
            (examples.both, Reading::Both),
        ] {
            let visit = &site.visits[index.unwrap()];
            let sample = &report.samples[visit.sample];
            let check = analyze(source, vec![sample.input.clone()], start, None).unwrap();
            assert!(check.search.is_none());
            let s = check
                .sites
                .iter()
                .find(|s| s.state == site.state && s.lookahead == site.lookahead)
                .unwrap();
            let v = s.visits.iter().find(|v| v.fork == visit.fork).unwrap();
            assert_eq!(v.reading, Some(expected));
            assert_eq!(v.position, visit.position);
            assert!(v.outcomes.iter().any(|o| o.successes > 0));
        }
    }

    #[test]
    fn profile_generates_concrete_examples_across_token_domains() {
        three(
            "%start Root; Root: 'a' 'b' | P 'a' 'c' | 'a' | P 'a'; P: ;",
            None,
        );
        three(
            "%start Root; Root: '🦀' ('λ' 'b' | P 'λ' 'c' | 'λ' | P 'λ'); P: ;",
            None,
        );
        three(
            "%tokentype u8; %start S; S: b'a' b'b' | P b'a' b'c' | b'a' | P b'a'; P: ;",
            None,
        );
        three(
            "%tokentype T; %token key T::Key; %token alt T::Alt; %token end T::End; %start S; S: key alt | P key end | key | P key; P: ;",
            None,
        );
        three(
            "%start S; S: X+? Tail; X: 'a' | 'i'; Tail: 'b' | 'a' 'c' | 'a' | ;",
            None,
        );
    }

    #[test]
    fn profile_groups_multiple_reductions_and_skips_incomplete_walks() {
        // On 'a' one of the two reductions fails, but the other accepts.
        three(
            "%start S; S: 'a' | 'a' 'x' | P 'a' 'y' | Q 'a'; P: ; Q: ;",
            None,
        );
        // A walk with too many successes on the shift side never gets
        // far enough to decide whether the reduction could also succeed.
        let source =
            "%start S; S: 'a' X X X X X X X | P 'a' X X X X X X X | P 'a' 'y'; P: ; X: 'b' | 'b';";
        let report = analyze(source, vec![], None, None).unwrap();
        assert!(report.search.unwrap().incomplete > 0);
        assert_eq!(report.samples.len(), 1);
        assert_eq!(report.samples[0].input, "ay");
        let examples = report.sites[0].examples.as_ref().unwrap();
        assert!(examples.shift_only.is_none() && examples.both.is_none());
        assert!(examples.reduce_only.is_some());
    }

    #[test]
    fn profile_search_respects_start_precedence_and_empty_input() {
        let source =
            "%start Plain; %start Fork; Plain: 'z'; Fork: 'a' 'b' | P 'a' 'c' | 'a' | P 'a'; P: ;";
        three(source, Some("Fork"));
        assert!(
            analyze(source, vec![], Some("Plain"), None)
                .unwrap()
                .samples
                .is_empty()
        );
        assert!(analyze(source, vec![], None, None).is_err());
        assert!(analyze(source, vec![], Some("Fork"), Some(&[1])).is_err());
        let empty = analyze(source, vec![String::new()], Some("Fork"), None).unwrap();
        assert_eq!(empty.samples[0].accepted, 0);
        assert!(empty.search.is_none());
        let fixed = analyze("%start E; %left '+'; E: E '+' E | 'v';", vec![], None, None).unwrap();
        assert_eq!(fixed.search.unwrap().cells, 0);
        assert!(fixed.samples.is_empty());
    }

    #[test]
    fn profile_only_counts_acceptance_below_one_visit() {
        let s = "%start S; S: 'a' 'x' | P 'a' 'y' | 'a' 'x'; P: ;";
        let report = analyze(s, vec![], None, None).unwrap();
        let site = &report.sites[0];
        let examples = site.examples.as_ref().unwrap();
        assert!(examples.both.is_none());
        let shifted = &site.visits[examples.shift_only.unwrap()];
        assert_eq!(report.samples[shifted.sample].accepted, 2);
        assert_eq!(
            report.samples[site.visits[examples.reduce_only.unwrap()].sample].input,
            "ay"
        );
        let long = format!("%start S; S: 'a' \"{}\" | P 'a' 'y'; P: ;", "x".repeat(60));
        let report = analyze(&long, vec![], None, None).unwrap();
        assert!(
            report.sites[0]
                .examples
                .as_ref()
                .unwrap()
                .shift_only
                .is_none()
        );
        assert_eq!(report.search.unwrap().max_tokens, 48);
    }
}
