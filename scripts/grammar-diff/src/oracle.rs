use std::collections::BTreeMap;

use crate::grammar::{self, Production, Symbol};

type Counts = BTreeMap<String, usize>;

// N0 accepts each terminal once. Evaluate N1 through N4 in dependency
// order. Alternatives add derivations, even for identical words.
pub fn counts(seed: u64) -> Counts {
    let mut levels = vec![Counts::from([("a".into(), 1), ("β".into(), 1)])];
    for alternatives in grammar::levels(seed) {
        let expand = |symbol| match symbol {
            Symbol::Terminal(ch) => Counts::from([(ch.to_string(), 1)]),
            Symbol::Nonterminal(i) => levels[i].clone(),
        };
        let mut words = Counts::new();
        for production in alternatives {
            match production {
                Production::Empty => *words.entry(String::new()).or_default() += 1,
                Production::One(x) => {
                    for (word, n) in expand(x) {
                        *words.entry(word).or_default() += n;
                    }
                }
                Production::Pair(x, y) => {
                    let right = expand(y);
                    for (prefix, n) in expand(x) {
                        for (suffix, m) in &right {
                            *words.entry(format!("{prefix}{suffix}")).or_default() += n * m;
                        }
                    }
                }
            }
        }
        levels.push(words);
    }
    levels.pop().unwrap()
}

#[cfg(test)]
mod tests {
    use super::counts;

    #[test]
    fn distinguishes_empty_productions_from_absent_words() {
        assert_eq!(counts(0).get(""), Some(&1));
        assert_eq!(counts(42).get(""), None);
    }

    #[test]
    fn counts_distinct_derivations_of_the_same_word() {
        let words = counts(17);
        assert_eq!(words.len(), 9);
        assert_eq!(words.values().sum::<usize>(), 16);
        assert_eq!(words["βaβ"], 3);
        assert_eq!(words["βaβaβ"], 2);
    }
}
