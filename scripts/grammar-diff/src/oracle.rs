use std::{collections::BTreeMap, ops::Range};

use crate::grammar::{self, Production, Symbol};
use crate::{Actions, Failure, Observation, Success, TerminalSymbol};

type Derivations = BTreeMap<String, Vec<Actions>>;

// Expand the finite grammar directly. Each derivation emits its children's
// actions left to right, then its own action over the entire byte range.
// A literal in a production has no action, unlike the same literal via N0.
fn derivations(seed: u64, retained: impl Fn(u8) -> bool) -> Derivations {
    let base = vec![("a".into(), vec![(0, 0..1)]), ("β".into(), vec![(0, 0..2)])];
    let mut levels: Vec<Vec<Success>> = vec![base];
    for (i, alternatives) in (1..).zip(grammar::levels(seed)) {
        let expand = |symbol| match symbol {
            Symbol::Terminal(ch) => vec![(ch.to_string(), vec![])],
            Symbol::Nonterminal(i) => levels[i].clone(),
        };
        let mut words = Vec::new();
        for (id, production) in [2 * i + 4, 2 * i + 5].into_iter().zip(alternatives) {
            if !retained(id) {
                continue;
            }
            let mut reduce = |word: String, mut actions: Actions| {
                actions.push((id, 0..word.len()));
                words.push((word, actions));
            };
            match production {
                Production::Empty => reduce(String::new(), vec![]),
                Production::One(x) => {
                    for (word, actions) in expand(x) {
                        reduce(word, actions);
                    }
                }
                Production::Pair(x, y) => {
                    let right = expand(y);
                    for (prefix, left) in expand(x) {
                        for (suffix, actions) in &right {
                            let mut trace = left.clone();
                            trace.extend(shift(actions, prefix.len()));
                            reduce(format!("{prefix}{suffix}"), trace);
                        }
                    }
                }
            }
        }
        levels.push(words);
    }
    let mut result = Derivations::new();
    for (word, actions) in levels.pop().unwrap() {
        result.entry(word).or_default().push(actions);
    }
    result
}

fn shift(
    actions: &[(u8, Range<usize>)],
    offset: usize,
) -> impl Iterator<Item = (u8, Range<usize>)> {
    actions
        .iter()
        .map(move |(id, span)| (*id, span.start + offset..span.end + offset))
}

// Match complete alternatives, including their actions, in seed order. Like
// minimize.py, this only understands the generator's single-line actions.
fn productions(source: &str) -> (&str, impl Iterator<Item = (&str, &str)>) {
    let (header, rules) = source.split_once("\n\n").unwrap();
    let items = rules.split_terminator(";\n").flat_map(|rule| {
        let (lhs, rhs) = rule.split_once(':').unwrap();
        rhs.split('|').map(move |alt| (lhs.trim(), alt.trim()))
    });
    (header, items)
}

pub struct Oracle {
    // Include purely syntactic continuations of Reject in the prefix
    // language. An empty result list denotes an exclusively rejecting word.
    words: BTreeMap<String, Vec<Success>>,
    recovery: bool,
}

impl Oracle {
    pub fn new(seed: u64, source: &str) -> Self {
        let template = grammar::source(seed);
        let (header, mut allowed) = productions(&template);
        let (actual, items) = productions(source);
        assert_eq!(header, actual, "unexpected oracle grammar header");
        let items: Vec<_> = items.collect();
        for item in &items {
            assert!(
                allowed.any(|p| p == *item),
                "not a seed production: {item:?}"
            );
        }
        let root = |rhs| {
            items
                .iter()
                .any(|&(lhs, alt)| lhs == "Root(Success)" && alt.split_once(" {").unwrap().0 == rhs)
        };
        // Deletions keep the original action IDs, even if an entire level
        // becomes unreachable or the second alternative becomes the first.
        let traces = derivations(seed, |id| source.contains(&format!("node.1.push(({id},")));
        let mut words: BTreeMap<String, Vec<Success>> = BTreeMap::new();
        for (word, traces) in traces {
            if root("Reject N4") {
                for prefix in ['x', 'y'] {
                    words.entry(format!("{prefix}{word}")).or_default();
                }
            }
            // Group x parses by prefix action without imposing an LR
            // search order on the derivations within each group.
            for (rhs, id) in [("Left N4", 2), ("Right N4", 3)] {
                if root(rhs) {
                    let results = words.entry(format!("x{word}")).or_default();
                    for trace in &traces {
                        let mut actions = vec![(id, 0..1)];
                        actions.extend(shift(trace, 1));
                        results.push((word.clone(), actions));
                    }
                }
            }
            if root("'(' N4 ')'") {
                let results = words.entry(format!("({word})")).or_default();
                for trace in &traces {
                    let mut actions: Actions = shift(trace, 1).collect();
                    actions.push((4, 0..word.len() + 2));
                    results.push((word.clone(), actions));
                }
            }
            if root("N4") {
                words.insert(
                    word.clone(),
                    traces.into_iter().map(|t| (word.clone(), t)).collect(),
                );
            }
        }
        Self {
            words,
            recovery: root("'(' error ')'"),
        }
    }

    fn expected(&self, prefix: &str) -> String {
        let mut next = String::new();
        for word in self.words.keys() {
            if let Some(suffix) = word.strip_prefix(prefix) {
                next.push(suffix.chars().next().unwrap_or('$'));
            }
        }
        if self.recovery {
            match prefix {
                "" => next.push('('),
                "(" => next.push('#'),
                _ => {}
            }
        }
        "aβxy()!$#"
            .chars()
            .filter(|&ch| next.contains(ch))
            .collect()
    }

    pub fn predict(&self, input: &str) -> Observation {
        let mut prefixes = Vec::new();
        let mut recovering = false;
        let mut chars = input.char_indices();
        let results = loop {
            let lookahead = chars.next();
            let pos = lookahead.map_or(input.len(), |(i, _)| i);
            let prefix = &input[..pos];
            let expected = if recovering {
                if prefix.ends_with(')') {
                    "$".into()
                } else {
                    ")".into()
                }
            } else {
                self.expected(prefix)
            };
            let viable = match lookahead {
                None => expected.contains('$'),
                Some((_, ch)) => !matches!(ch, '#' | '$') && expected.contains(ch),
            };
            let index = prefixes.len();
            prefixes.push(expected.clone());

            // Only real tokens trigger recovery. Unwind to the opening
            // parenthesis and retry the same token as a possible delimiter.
            if !viable && lookahead.is_some() && self.recovery && prefix.starts_with('(') {
                recovering = true;
                continue;
            }
            // Reject reduces only on a viable N4 lookahead (possibly EOF).
            // A surviving Left or Right consumes the same lookaheads.
            let rejected = viable
                && matches!(prefix, "x" | "y")
                && self
                    .words
                    .iter()
                    .all(|(word, parses)| !word.starts_with(prefix) || parses.is_empty());
            if !viable || rejected {
                let (token, end) = match lookahead {
                    Some((_, ch)) => (TerminalSymbol::Terminal(ch), pos + ch.len_utf8()),
                    None => (TerminalSymbol::Eof, pos),
                };
                break Err(Failure {
                    token,
                    index,
                    span: pos..end,
                    expected: (!rejected).then(|| expected.replace('#', "")),
                    // NoAction stacks and their prior reductions are LR-specific.
                    branches: if rejected {
                        vec![(Some("rejected"), vec![(1, 0..1)])]
                    } else {
                        vec![(None, vec![])]
                    },
                });
            }
            if lookahead.is_none() {
                break Ok(if recovering {
                    vec![(String::new(), vec![(5, 1..pos - 1)])]
                } else {
                    self.words[input].clone()
                });
            }
        };
        Observation { results, prefixes }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn full(seed: u64) -> Oracle {
        Oracle::new(seed, &grammar::source(seed))
    }

    #[test]
    fn invalid_token_and_incomplete_prefix() {
        // Seed 17 accepts βaβ but needs another β after βa.
        let oracle = full(17);
        let eof = oracle.predict("xβa").results.unwrap_err();
        assert_eq!(
            (eof.token, eof.index, eof.span),
            (TerminalSymbol::Eof, 3, 4..4)
        );
        let err = oracle.predict("βa!").results.unwrap_err();
        assert_eq!(
            (err.token, err.index, err.span),
            (TerminalSymbol::Terminal('!'), 2, 3..4)
        );
    }

    #[test]
    fn rejection_requires_a_viable_lookahead() {
        let oracle = full(42);
        let err = oracle.predict("yβ").results.unwrap_err();
        assert_eq!(err.branches, [(Some("rejected"), vec![(1, 0..1)])]);
        assert_eq!(err.span, 1..3);
        assert_eq!(err.expected, None);
        assert!(full(0).predict("y").results.unwrap_err().rejected());
        for input in ["y", "y!"] {
            let err = oracle.predict(input).results.unwrap_err();
            assert!(!err.rejected());
            assert_eq!(err.expected.as_deref(), Some("aβ"));
        }
    }

    #[test]
    fn delimiter_recovery_and_eof_expectations() {
        let oracle = full(42);
        let missing = oracle.predict("(");
        assert_eq!(missing.prefixes, ["aβxy(", "aβ#"]);
        assert_eq!(missing.results.unwrap_err().expected.as_deref(), Some("aβ"));
        for (input, span) in [("()", 1..1), ("(β!!)", 1..5), ("(!)()", 1..4)] {
            assert_eq!(
                oracle.predict(input).results.unwrap(),
                [(String::new(), vec![(5, span)])]
            );
        }
        let incomplete = oracle.predict("(β!");
        assert_eq!(incomplete.prefixes, ["aβxy(", "aβ#", "aβ", ")"]);
        assert_eq!(
            incomplete.results.unwrap_err().expected.as_deref(),
            Some(")")
        );
    }

    #[test]
    fn reduced_template_tracks_roots_and_original_action_ids() {
        let seed = grammar::source(42);
        let (header, _) = productions(&seed);
        let reject = seed
            .lines()
            .find(|line| line.starts_with("Reject:"))
            .unwrap();
        let source = format!(
            "{header}\n\nRoot(Success): Right N4 {{ Right.extend(N4.1); (N4.0, Right) }} | Reject N4 {{ N4 }};
{reject}
Right(Actions): 'x' {{ vec![(3, @$.clone())] }};
N4(Success): x='a' {{ let mut node: Success = (x.to_string(), vec![]); node.1.push((13, @$.clone())); node }};
"
        );
        let oracle = Oracle::new(42, &source);
        let input = oracle.predict("xa");
        assert_eq!(input.prefixes, ["xy", "a", "$"]);
        assert_eq!(
            input.results.unwrap(),
            [("a".into(), vec![(3, 0..1), (13, 1..2)])]
        );
        assert!(oracle.predict("a").results.is_err());
        assert!(oracle.predict("xβ").results.is_err());
        assert!(oracle.predict("ya").results.unwrap_err().rejected());
    }

    #[test]
    #[should_panic(expected = "not a seed production")]
    fn unrelated_grammars_are_not_witnesses() {
        Oracle::new(
            42,
            &grammar::source(42).replace("N4 { N4 }", "N4 { String::new() }"),
        );
    }

    #[test]
    fn distinguishes_empty_productions_from_absent_words() {
        assert_eq!(derivations(0, |_| true)[""], [vec![(13, 0..0)]]);
        assert!(!derivations(42, |_| true).contains_key(""));
    }

    #[test]
    fn counts_distinct_derivations_of_the_same_word() {
        let words = derivations(17, |_| true);
        assert_eq!(words.len(), 9);
        assert_eq!(words.values().map(Vec::len).sum::<usize>(), 16);
        assert_eq!(words["βaβ"].len(), 3);
        assert_eq!(words["βaβaβ"].len(), 2);
    }

    #[test]
    fn empty_child_after_a_multibyte_scalar() {
        // N4 -> N3 N0, N3 -> N0 N2, N2 -> empty.
        assert_eq!(
            derivations(42, |_| true)["ββ"],
            [vec![
                (0, 0..2),
                (9, 2..2),
                (10, 0..2),
                (0, 2..4),
                (12, 0..4)
            ]]
        );
    }
}
