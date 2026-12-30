use std::{collections::BTreeMap, ops::Range};

use crate::grammar::{self, Production, Symbol};
use crate::{Actions, Success, TerminalSymbol};

type Derivations = BTreeMap<String, Vec<Actions>>;

// Expand the finite grammar directly. Each derivation emits its children's
// actions left to right, then its own action over the entire byte range.
// A literal in a production has no action, unlike the same literal via N0.
pub fn derivations(seed: u64) -> Derivations {
    let base = vec![("a".into(), vec![(0, 0..1)]), ("β".into(), vec![(0, 0..2)])];
    let mut levels: Vec<Vec<Success>> = vec![base];
    for (i, alternatives) in (1..).zip(grammar::levels(seed)) {
        let expand = |symbol| match symbol {
            Symbol::Terminal(ch) => vec![(ch.to_string(), vec![])],
            Symbol::Nonterminal(i) => levels[i].clone(),
        };
        let mut words = Vec::new();
        for (id, production) in [2 * i + 4, 2 * i + 5].into_iter().zip(alternatives) {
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

// Only '(' can enter recovery. For the other inputs checked here, the
// first prefix with no continuation identifies the offending token.
fn failure_position(
    words: &Derivations,
    word: &str,
    offset: usize,
) -> (TerminalSymbol<char>, Range<usize>) {
    for (i, ch) in word.char_indices() {
        let end = i + ch.len_utf8();
        if !words.keys().any(|w| w.starts_with(&word[..end])) {
            return (TerminalSymbol::Terminal(ch), offset + i..offset + end);
        }
    }
    let eof = offset + word.len();
    (TerminalSymbol::Eof, eof..eof)
}

// Production expansion order need not be LR search order. Compare whole
// traces as a multiset, but enforce the outer DFS choice on 'x' explicitly.
pub fn check(words: &Derivations, input: &str, observed: &crate::Observation) {
    let (branches, word): (&[Option<u8>], _) = match input.strip_prefix('x') {
        Some(word) => (&[Some(2), Some(3)], word),
        None if input.starts_with(['(', 'y']) => return,
        None => (&[None], input),
    };
    let seed = env!("GRAMMAR_SEED");
    let Some(traces) = words.get(word) else {
        let err = observed.results.as_ref().err().unwrap_or_else(|| {
            panic!("GRAMMAR_SEED={seed} {input:?} unexpectedly accepted {observed:?}")
        });
        let (token, span) = failure_position(words, word, input.len() - word.len());
        let index = input[..span.start].chars().count();
        assert_eq!(
            (&err.token, err.index, &err.span),
            (&token, index, &span),
            "GRAMMAR_SEED={seed} {input:?}"
        );
        return;
    };
    let actual = observed.results.as_ref().unwrap_or_else(|err| {
        panic!("GRAMMAR_SEED={seed} {input:?} unexpectedly rejected {err:?}")
    });
    assert_eq!(
        actual.len(),
        traces.len() * branches.len(),
        "GRAMMAR_SEED={seed} {input:?}"
    );
    for (&branch, results) in branches.iter().zip(actual.chunks_exact(traces.len())) {
        let expected: Vec<_> = traces
            .iter()
            .map(|trace| {
                let actions = if let Some(branch) = branch {
                    let mut actions = vec![(branch, 0..1)];
                    actions.extend(shift(trace, 1));
                    actions
                } else {
                    trace.clone()
                };
                (word.to_owned(), actions)
            })
            .collect();
        assert!(
            crate::probe::permutation(results, &expected),
            "GRAMMAR_SEED={seed} {input:?} expected {expected:?} in any order, got {results:?}"
        );
    }
}

#[cfg(test)]
mod tests {
    use super::{TerminalSymbol, derivations, failure_position};

    #[test]
    fn invalid_token_and_incomplete_prefix() {
        // Seed 17 accepts βaβ but needs another β after βa.
        let words = derivations(17);
        assert_eq!(
            failure_position(&words, "βa", 1),
            (TerminalSymbol::Eof, 4..4)
        );
        assert_eq!(
            failure_position(&words, "βa!", 0),
            (TerminalSymbol::Terminal('!'), 3..4)
        );
    }

    #[test]
    fn distinguishes_empty_productions_from_absent_words() {
        assert_eq!(derivations(0)[""], [vec![(13, 0..0)]]);
        assert!(!derivations(42).contains_key(""));
    }

    #[test]
    fn counts_distinct_derivations_of_the_same_word() {
        let words = derivations(17);
        assert_eq!(words.len(), 9);
        assert_eq!(words.values().map(Vec::len).sum::<usize>(), 16);
        assert_eq!(words["βaβ"].len(), 3);
        assert_eq!(words["βaβaβ"].len(), 2);
    }

    #[test]
    fn empty_child_after_a_multibyte_scalar() {
        // N4 -> N3 N0, N3 -> N0 N2, N2 -> empty.
        assert_eq!(
            derivations(42)["ββ"],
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
