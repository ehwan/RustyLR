//! Syntactic FIRST and FOLLOW of the expanded grammar, before optimization,
//! precedence resolution or LR construction. Only direct nonterminal hovers
//! request the fixed point. Keep both the snapshot and the work bounded.

use rusty_lr_core::{Symbol, TerminalSymbol, hash::HashMap};
use rusty_lr_parser::{grammar::Grammar, terminal_info::TerminalName, utils::AUGMENTED_NAME};
use std::{ops::Range, sync::OnceLock};

// One bit per terminal, including end of input, recovery and the fallback.
// Never truncate a set during propagation. Skip oversized grammars instead.
type Set = u128;
const EOF: Set = 1;
const ERROR: Set = 2;
const OTHER: Set = 4;
const RESERVED: usize = 3;
const MAX_ITEMS: usize = 16_384;
const MAX_VISITS: usize = 1_000_000;

#[derive(Clone, Copy, Default, PartialEq)]
struct Facts {
    reachable: bool,
    nullable: bool,
    first: Set,
    follow: Set,
}

struct Summaries {
    facts: Vec<Facts>,
    // The grammar text is shared across every use of a symbol. Keep
    // literal formatting off the repeated hover path, even across cursors.
    text: Vec<OnceLock<String>>,
}

pub(super) struct FirstFollow {
    names: HashMap<String, usize>,
    terminals: Vec<TerminalName>,
    is_char: bool,
    is_u8: bool,
    productions: Vec<(usize, Range<usize>)>,
    symbols: Vec<Symbol<TerminalSymbol<usize>, usize>>,
    summaries: OnceLock<Option<Summaries>>,
}

impl FirstFollow {
    pub fn new(grammar: Grammar) -> Option<Self> {
        // The resolver appends the fallback terminal after all literal
        // partitions or declared tokens. Generated name collisions make
        // the name-to-index lookup ambiguous.
        if grammar.other_terminal_index + RESERVED > Set::BITS as usize
            || grammar.nonterminals.len() != grammar.nonterminals_index.len()
            || grammar.terminals.len() != grammar.terminals_index.len()
            || grammar.nonterminals.len() > MAX_ITEMS
        {
            return None;
        }

        // Copy just the resolved symbol IDs in two flat buffers. This reuses
        // the type query's pattern expansion without retaining spans, Rust
        // actions or a second, independent interpretation of pattern syntax.
        let mut productions = Vec::new();
        let mut symbols = Vec::new();
        for (lhs, nt) in grammar.nonterminals.iter().enumerate() {
            for rule in &nt.rules {
                let start = symbols.len();
                if productions.len() + start + rule.tokens.len() >= MAX_ITEMS {
                    return None;
                }
                symbols.extend(rule.tokens.iter().map(|token| token.symbol));
                productions.push((lhs, start..symbols.len()));
            }
        }
        let terminals = grammar
            .terminals
            .into_iter()
            .take(grammar.other_terminal_index)
            .map(|t| t.name)
            .collect();
        Some(Self {
            names: grammar.nonterminals_index,
            terminals,
            is_char: grammar.is_char,
            is_u8: grammar.is_u8,
            productions,
            symbols,
            summaries: OnceLock::new(),
        })
    }

    fn terminal(&self, term: TerminalSymbol<usize>) -> Set {
        match term {
            TerminalSymbol::Eof => EOF,
            TerminalSymbol::Error => ERROR,
            TerminalSymbol::VirtualStart(_) => 0,
            TerminalSymbol::Terminal(i) if i == self.terminals.len() => OTHER,
            TerminalSymbol::Terminal(i) => 1 << (i + RESERVED),
        }
    }

    // Even a wildcard expands to an alternative for <Others>. There
    // is no such input if explicit ranges cover all bytes or Unicode
    // scalar values. A char iterator skips the surrogate gap.
    fn covers_domain(&self) -> bool {
        let last = if self.is_char {
            char::MAX
        } else if self.is_u8 {
            '\u{ff}'
        } else {
            return false;
        };
        let mut next = Some('\0');
        for term in &self.terminals {
            let TerminalName::CharRange(lo, hi) = term else {
                return false;
            };
            if Some(*lo) != next {
                return false;
            }
            next = (*hi..=last).nth(1);
        }
        next.is_none()
    }

    fn compute(&self) -> Option<Summaries> {
        let mut facts = vec![Facts::default(); self.names.len()];
        // The augmented productions already give each start its own EOF.
        // Ignore contexts from rules unreachable from every start.
        facts[*self.names.get(AUGMENTED_NAME)?].reachable = true;
        let mask = if self.covers_domain() {
            !OTHER
        } else {
            Set::MAX
        };
        let mut budget = MAX_VISITS;
        loop {
            budget = budget.checked_sub(self.productions.len() + self.symbols.len())?;
            let mut changed = false;
            for &(lhs, ref range) in &self.productions {
                if !facts[lhs].reachable {
                    continue;
                }
                // Carry FIRST of the suffix, plus FOLLOW(lhs) precisely
                // while that suffix is nullable. In-place unions only add
                // facts, including for repeated symbols and mutual recursion.
                let mut suffix = 0;
                let mut nullable = true;
                for &symbol in self.symbols[range.clone()].iter().rev() {
                    match symbol {
                        Symbol::Terminal(term) => {
                            suffix = self.terminal(term) & mask;
                            nullable = false;
                        }
                        Symbol::NonTerminal(n) => {
                            let old = facts[n];
                            facts[n].reachable = true;
                            facts[n].follow |= suffix;
                            if nullable {
                                facts[n].follow |= facts[lhs].follow;
                            }
                            changed |= old != facts[n];
                            suffix = old.first | if old.nullable { suffix } else { 0 };
                            nullable &= old.nullable;
                        }
                    }
                }
                let old = facts[lhs];
                facts[lhs].first |= suffix;
                facts[lhs].nullable |= nullable;
                changed |= old != facts[lhs];
            }
            if !changed {
                return Some(Summaries {
                    text: vec![OnceLock::new(); facts.len()],
                    facts,
                });
            }
        }
    }

    pub fn describe(&self, name: &str) -> Option<&str> {
        let id = *self.names.get(name)?;
        let summaries = self.summaries.get_or_init(|| self.compute()).as_ref()?;
        let facts = summaries.facts[id];
        if !facts.reachable {
            return None;
        }
        Some(summaries.text[id].get_or_init(|| self.render(facts)))
    }

    fn render(&self, facts: Facts) -> String {
        let nullable = if facts.nullable { "yes" } else { "no" };
        let first = self.display(facts.first);
        let follow = self.display(facts.follow);
        format!(
            "\n\nGrammar sets across all starts. LR lookahead depends on the state.\n\n- Nullable = {nullable}\n- FIRST = {first}\n- FOLLOW = {follow}"
        )
    }

    fn display(&self, mut set: Set) -> String {
        const MAX_LABELS: u32 = 8;
        const MAX_BYTES: usize = 160;
        if set == 0 {
            return "∅".into();
        }
        let mut result = String::new();
        let mut shown = 0;
        let total = set.count_ones();
        while set != 0 && shown < MAX_LABELS {
            let i = set.trailing_zeros() as usize;
            set &= set - 1;
            let label = match 1 << i {
                EOF => "$",
                ERROR => "error",
                OTHER => "<Others>",
                _ => match &self.terminals[i - RESERVED] {
                    TerminalName::Ident(name) => name,
                    range => &range.pretty_name(self.is_char, self.is_u8),
                },
            };
            // Skip a long identifier without cutting a UTF-8 codepoint or
            // hiding short names after it. Reserve space for the count.
            if result.len() + label.len() + 6 + 16 > MAX_BYTES {
                continue;
            }
            if !result.is_empty() {
                result.push_str(", ");
            }
            // Double delimiters also handle a literal backtick.
            let fence = if label.contains('`') { "``" } else { "`" };
            result.push_str(fence);
            result.push_str(label);
            result.push_str(fence);
            shown += 1;
        }
        if shown != total {
            result.push_str(&format!(" … (+{} more)", total - shown));
        }
        result
    }
}

#[cfg(test)]
mod tests {
    use crate::lsp::{completion, grammar, hover, inlay_hint, position::Source};
    use lsp_types::{HoverContents, Position, Range};

    #[test]
    fn only_direct_hovers_compute_sets_and_reuse_the_document_analysis() {
        let text = "%%\n%tokentype char;\n%start S;\nS: Item*;\nItem: 'a';";
        let default = Source::new(text);
        hover::hover_in(&default, default.position(text.find("S:").unwrap())).unwrap();
        assert!(default.analysis().unwrap().first_follow.is_none());
        let source = Source::new(text).with_grammar_sets(true);
        let pos = |s| source.position(text.find(s).unwrap());
        let parses = grammar::REQUEST_PARSES.get();
        let resolutions = grammar::REQUEST_RESOLUTIONS.get();
        completion::completions_in(&source, pos("Item*"));
        inlay_hint::inlay_hints_in(
            &source,
            Range::new(Position::default(), source.position(text.len())),
        );
        for s in ["%start", "Item*", "'a'"] {
            hover::hover_in(&source, pos(s)).unwrap();
        }
        let cache = &source
            .analysis()
            .unwrap()
            .first_follow
            .as_ref()
            .unwrap()
            .summaries;
        assert!(cache.get().is_none());
        for s in ["Item:", "S;", "S:"] {
            let doc = hover::hover_in(&source, pos(s)).unwrap();
            let HoverContents::Markup(markup) = doc.contents else {
                panic!()
            };
            assert!(markup.value.contains("FIRST = `'a'`"));
            assert!(matches!(cache.get(), Some(Some(_))));
        }
        let summaries = cache.get().unwrap().as_ref().unwrap();
        assert_eq!(
            summaries.text.iter().filter(|s| s.get().is_some()).count(),
            2
        );
        assert_eq!(grammar::REQUEST_PARSES.get(), parses + 1);
        assert_eq!(grammar::REQUEST_RESOLUTIONS.get(), resolutions + 1);
    }

    #[test]
    fn cache_budget_exhaustion_instead_of_showing_partial_sets() {
        let mut text = "%%\n%tokentype char;\n%start A0;\n".to_string();
        // FIRST can advance only one step per pass in this production order.
        for i in 0..800 {
            text.push_str(&format!("A{i}: A{};\n", i + 1));
        }
        text.push_str("A800: 'a';");
        let source = Source::new(text).with_grammar_sets(true);
        let analysis = source.analysis().unwrap();
        assert!(analysis.grammar_sets("A0").is_empty());
        assert!(matches!(
            analysis.first_follow.as_ref().unwrap().summaries.get(),
            Some(None)
        ));
        assert!(analysis.grammar_sets("A800").is_empty());
    }
}
