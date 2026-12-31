//! Keep source occurrences separate from the helpers implementing a pattern.
use super::{GrammarArgs, Pattern, Reader};
use rusty_lr_core::Symbol;
use rusty_lr_parser::{RuleLineArgs, grammar::Grammar};
use serde::Serialize;
use std::collections::{BTreeSet, HashMap};

#[derive(Serialize)]
pub(super) struct Dependencies {
    // Parallel to definitions, then alternatives. Use indices even for names
    // such as "constructor" and never duplicate a long name at each use.
    pub(super) references: Vec<Vec<Vec<Site>>>,
    nullable: Vec<bool>,
    // Only expand helper chains on demand in the viewer. A shared pattern
    // has one ID, even if many source rules use it.
    roots: Vec<Vec<usize>>,
    helpers: Vec<Helper>,
}

#[derive(Serialize)]
struct Helper {
    pattern: String,
    children: Vec<usize>,
}

#[derive(Serialize)]
pub(super) struct Site {
    target: usize,
    // UTF-16 offsets within the displayed alternative, including its aliases.
    start: usize,
    end: usize,
    // None means written but never used (inside a zero-count pattern).
    left: Option<bool>,
}

impl Dependencies {
    pub(super) fn new(grammar: &Grammar, args: &GrammarArgs) -> Self {
        let nullable = grammar.nullable_nonterminals();
        let generated: HashMap<_, _> = grammar
            .nonterminals
            .iter()
            .enumerate()
            .filter(|(_, nt)| nt.is_auto_generated())
            .enumerate()
            .map(|(id, (index, _))| (index, id))
            .collect();
        let children = |index: usize| {
            grammar.nonterminals[index]
                .rules
                .iter()
                .flat_map(|rule| &rule.tokens)
                .filter_map(|token| match token.symbol {
                    Symbol::NonTerminal(n) => generated.get(&n).copied(),
                    _ => None,
                })
                .collect::<BTreeSet<_>>()
                .into_iter()
                .collect()
        };
        let helpers = grammar
            .nonterminals
            .iter()
            .enumerate()
            .filter(|(_, nt)| nt.is_auto_generated())
            .map(|(i, nt)| Helper {
                pattern: nt.pretty_name.clone(),
                children: children(i),
            })
            .collect();
        let ids = args
            .rules
            .iter()
            .map(|r| grammar.nonterminals_index[r.name.value()]);
        Self {
            references: Vec::new(),
            nullable: ids.clone().map(|id| nullable[id]).collect(),
            roots: ids.map(children).collect(),
            helpers,
        }
    }

    pub(super) fn production(
        &self,
        reader: &Reader<'_>,
        line: &RuleLineArgs,
        start: usize,
    ) -> Result<Vec<Site>, String> {
        let mut sites = Sites {
            reader,
            nullable: &self.nullable,
            byte: start,
            offset: 0,
            result: Vec::new(),
        };
        let mut left = true;
        for (_, p) in &line.tokens {
            left &= sites.visit(p, Some(left))?;
        }
        Ok(sites.result)
    }
}

struct Sites<'a> {
    reader: &'a Reader<'a>,
    nullable: &'a [bool],
    byte: usize,
    offset: usize,
    result: Vec<Site>,
}

impl Sites<'_> {
    // Use the resolver's fixed point for named rules. Within a pattern, keep
    // walking after the first non-nullable symbol to record ordinary calls.
    fn visit(&mut self, p: &Pattern, left: Option<bool>) -> Result<bool, String> {
        Ok(match p {
            Pattern::Ident(name) => {
                let Some(&target) = self.reader.rules.get(name.value().as_str()) else {
                    return Ok(false);
                };
                let range = self
                    .reader
                    .spans
                    .get_byterange(&name.location())
                    .ok_or("Cannot locate a rule reference.")?;
                let distance = |a, b| {
                    self.reader
                        .source
                        .get(a..b)
                        .map(|s| s.encode_utf16().count())
                        .ok_or("Cannot locate a rule reference.")
                };
                let start = self.offset + distance(self.byte, range.start)?;
                let end = start + distance(range.start, range.end)?;
                self.result.push(Site {
                    target,
                    start,
                    end,
                    left,
                });
                self.byte = range.end;
                self.offset = end;
                self.nullable[target]
            }
            Pattern::Group { alternatives, .. } => {
                let mut nullable = false;
                for alt in alternatives {
                    let mut prefix = true;
                    for item in alt {
                        prefix &= self.visit(item, left.map(|l| l && prefix))?;
                    }
                    nullable |= prefix;
                }
                nullable
            }
            Pattern::Sep {
                base,
                delimiter,
                at_least_one,
                ..
            } => {
                let item = self.visit(base, left)?;
                // Even in a zero-or-more list a separator follows one item.
                self.visit(delimiter, left.map(|l| l && item))?;
                !at_least_one || item
            }
            Pattern::Counted { base, bounds, .. } => {
                let (min, max) = bounds.inclusive();
                self.visit(base, left.filter(|_| max != 0))? || min == 0
            }
            Pattern::Star { base, .. } | Pattern::Question { base, .. } => {
                self.visit(base, left)?;
                true
            }
            Pattern::Exclamation { base, .. } | Pattern::Plus { base, .. } => {
                self.visit(base, left)?
            }
            Pattern::String(s) => s.value().is_empty(),
            Pattern::ByteString(s) => s.value().is_empty(),
            Pattern::Byte(_)
            | Pattern::Char(_)
            | Pattern::TerminalSet(_)
            | Pattern::Minus { .. } => false,
        })
    }
}
