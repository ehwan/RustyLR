//! Scope of conflict quick fixes in one completed diagnostic pass.

use rusty_lr_core::TerminalSymbol;
use rusty_lr_parser::error::Info;
use rusty_lr_parser::grammar::{Grammar, TerminalClass};
use std::collections::{BTreeMap, BTreeSet, HashMap};

type Term = TerminalSymbol<TerminalClass>;
type Target = (&'static str, String);

fn lookaheads(info: &Info) -> Option<&[Term]> {
    match info {
        Info::ShiftReduceConflictGLR { term, .. } => Some(std::slice::from_ref(term)),
        Info::ReduceReduceConflictGLR { terms, .. } => Some(terms),
        _ => None,
    }
}

// The suggestion selects one terminal class. The singleton <Others>
// class has a unique key even though the edit spells it as a complement.
fn target(grammar: &Grammar, info: &Info, term: Term) -> Target {
    let name = match term {
        Term::Terminal(i) => grammar.class_pretty_name_abbr(i),
        Term::Error => "error".into(),
        Term::Eof => "$".into(),
        Term::VirtualStart(_) => unreachable!("start markers cannot conflict"),
    };
    (info.name(), name)
}

#[derive(Default)]
pub(super) struct Impact {
    full: usize,
    partial: usize,
    ambiguous: usize,
    remaining_ambiguity: bool,
    examples: Vec<usize>,
}

const MAX_OTHER_GROUPS: usize = 3;

pub(super) struct Previews(HashMap<Target, Impact>);

impl Previews {
    pub(super) fn new(grammar: &Grammar, confirmed: &BTreeMap<usize, BTreeSet<Term>>) -> Self {
        let mut impacts = HashMap::<Target, Impact>::new();
        // Existing allowances were applied before grouping. Count each group
        // once per target, before the renderer duplicates it across spans.
        for (index, info) in grammar.infos.iter().enumerate() {
            let Some(terms) = lookaheads(info) else {
                continue;
            };
            let evidence = confirmed.get(&index);
            let mut matches = HashMap::<Target, (usize, usize)>::new();
            for &term in terms {
                let key = target(grammar, info, term);
                let mut add = |target| {
                    let (count, ambiguous) = matches.entry(target).or_default();
                    *count += 1;
                    *ambiguous += usize::from(evidence.is_some_and(|set| set.contains(&term)));
                };
                // A user token can have the same name as a numbered class.
                // A named allowance also matches members of merged classes.
                if let Term::Terminal(i) = term {
                    for &member in &grammar.terminal_classes[i].terminals {
                        if let Some(name) = grammar.terminals[member].name.ident_str()
                            && name != key.1
                        {
                            add((info.name(), name.to_string()));
                        }
                    }
                }
                add(key);
            }
            for (key, (count, ambiguous)) in matches {
                let impact = impacts.entry(key).or_default();
                if count == terms.len() {
                    impact.full += 1;
                } else {
                    impact.partial += 1;
                    impact.remaining_ambiguity |= evidence.is_some_and(|set| set.len() > ambiguous);
                }
                impact.ambiguous += usize::from(ambiguous > 0);
                // Reserve one extra slot because the selected group may be first.
                if impact.examples.len() <= MAX_OTHER_GROUPS {
                    impact.examples.push(index);
                }
            }
        }
        Self(impacts)
    }

    pub(super) fn get(&self, grammar: &Grammar, info: &Info) -> Option<&Impact> {
        let term = *lookaheads(info)?.first()?;
        self.0.get(&target(grammar, info, term))
    }
}

fn groups(count: usize) -> String {
    if count == 1 {
        "1 conflict group".into()
    } else {
        format!("{count} conflict groups")
    }
}

impl Impact {
    pub(super) fn summary(&self, grammar: &Grammar) -> String {
        let mut scope = match (self.full, self.partial) {
            (0, n) => format!("part of {}", groups(n)),
            (n, 0) => groups(n),
            (n, m) => format!("{} and part of {m} more", groups(n)),
        };
        if self.ambiguous > 0 {
            scope.push_str(", including confirmed ambiguity");
            if self.full + self.partial > 1 {
                scope.push_str(&format!(" in {}", self.ambiguous));
            }
        }
        if grammar.deny_conflicts {
            scope.push_str(" (exception to %deny conflicts)");
        } else if grammar.deny_ambiguity && self.ambiguous > 0 {
            scope.push_str(" (exception to %deny ambiguity)");
        }
        scope
    }

    pub(super) fn explain(&self, grammar: &Grammar, index: usize, message: &mut String) {
        if self.partial > 0 {
            message.push_str("\nConflicts on other lookaheads remain");
            if self.remaining_ambiguity {
                message.push_str(", including confirmed ambiguity");
            }
            message.push('.');
        }
        let other = self.full + self.partial - 1;
        if other == 0 {
            return;
        }
        message.push_str("\nOther affected groups reduce to");
        for &i in self
            .examples
            .iter()
            .filter(|&&i| i != index)
            .take(MAX_OTHER_GROUPS)
        {
            let rules = match &grammar.infos[i] {
                Info::ShiftReduceConflictGLR { reduce_rules, .. }
                | Info::ReduceReduceConflictGLR { reduce_rules, .. } => reduce_rules,
                _ => unreachable!(),
            };
            let names = rules
                .iter()
                .take(3)
                .map(|(rule, _)| {
                    let lhs = grammar.builder.rules[*rule].rule.lhs;
                    format!("`{}`", grammar.nonterm_pretty_name(lhs))
                })
                .collect::<Vec<_>>();
            message.push_str(&format!("\n  {}", names.join(", ")));
            if rules.len() > names.len() {
                message.push_str(", …");
            }
        }
        if other > MAX_OTHER_GROUPS {
            message.push_str(&format!("\n  … and {} more", other - MAX_OTHER_GROUPS));
        }
    }
}
