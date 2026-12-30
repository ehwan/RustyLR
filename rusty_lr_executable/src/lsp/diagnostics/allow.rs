//! Scope of conflict quick fixes in one completed diagnostic pass.

use super::Source;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_parser::error::Info;
use rusty_lr_parser::grammar::{Grammar, TerminalClass};
use std::collections::{BTreeMap, BTreeSet, HashMap};

type Term = TerminalSymbol<TerminalClass>;
type Target = (&'static str, String);

fn lookaheads(info: &Info) -> Option<(&[Term], bool)> {
    match info {
        Info::ShiftReduceConflictGLR { term, coverage, .. } => {
            Some((std::slice::from_ref(term), coverage.incomplete))
        }
        Info::ReduceReduceConflictGLR {
            terms, coverage, ..
        } => Some((terms, coverage.incomplete)),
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
    incomplete: bool,
    examples: Vec<usize>,
}

const MAX_OTHER_GROUPS: usize = 3;

pub(super) struct Previews {
    ids: HashMap<Target, usize>,
    impacts: Vec<Impact>,
}

impl Previews {
    pub(super) fn new(
        grammar: &Grammar,
        visible: &[(usize, &Info)],
        confirmed: &BTreeMap<usize, BTreeSet<Term>>,
        checkpoint: impl Fn() -> Option<()>,
    ) -> Option<Self> {
        // Only allocate a preview for an actual suggestion. Other lookaheads
        // in the same group can still match suggestions from elsewhere.
        let mut ids = HashMap::new();
        for &(_, info) in visible {
            if let Some((&first, _)) = lookaheads(info).and_then(|(terms, _)| terms.split_first()) {
                let next = ids.len();
                ids.entry(target(grammar, info, first)).or_insert(next);
            }
        }
        let mut impacts = Vec::with_capacity(ids.len());
        impacts.resize_with(ids.len(), Impact::default);
        let mut cache = HashMap::new();
        for &(index, info) in visible {
            let Some((terms, incomplete)) = lookaheads(info) else {
                continue;
            };
            checkpoint()?;
            let evidence = confirmed.get(&index);
            let mut matches = HashMap::<usize, (usize, usize)>::new();
            for &term in terms {
                let affected = cache.entry((info.name(), term)).or_insert_with(|| {
                    let key = target(grammar, info, term);
                    let mut affected = Vec::new();
                    if let Some(&id) = ids.get(&key) {
                        affected.push(id);
                    }
                    // A numbered class name can also identify a user token,
                    // including a member of a different merged class.
                    if let Term::Terminal(i) = term {
                        for &member in &grammar.terminal_classes[i].terminals {
                            if let Some(name) = grammar.terminals[member].name.ident_str()
                                && name != key.1
                                && let Some(&id) = ids.get(&(info.name(), name.to_owned()))
                            {
                                affected.push(id);
                            }
                        }
                    }
                    affected
                });
                for &id in affected.iter() {
                    let (count, ambiguous) = matches.entry(id).or_default();
                    *count += 1;
                    *ambiguous += usize::from(evidence.is_some_and(|set| set.contains(&term)));
                }
            }
            // Count once before the renderer duplicates the group across spans.
            for (id, (count, ambiguous)) in matches {
                let impact = &mut impacts[id];
                if count == terms.len() {
                    impact.full += 1;
                } else {
                    impact.partial += 1;
                    impact.remaining_ambiguity |= evidence.is_some_and(|set| set.len() > ambiguous);
                }
                impact.ambiguous += usize::from(ambiguous > 0);
                impact.incomplete |= incomplete;
                // Reserve one extra slot because the selected group may be first.
                if impact.examples.len() <= MAX_OTHER_GROUPS {
                    impact.examples.push(index);
                }
            }
        }
        Some(Self { ids, impacts })
    }

    pub(super) fn get(&self, grammar: &Grammar, info: &Info) -> Option<&Impact> {
        let term = *lookaheads(info)?.0.first()?;
        let id = self.ids.get(&target(grammar, info, term))?;
        Some(&self.impacts[*id])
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
        if self.incomplete {
            scope.push_str(" (incomplete group analysis)");
        }
        scope
    }

    pub(super) fn explain(
        &self,
        grammar: &Grammar,
        source: &Source,
        index: usize,
        message: &mut String,
    ) {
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
        message.push_str("\nOther affected groups");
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
                    let (nt, local) = grammar.get_rule_by_id(*rule).unwrap();
                    let location = nt
                        .root_location()
                        .unwrap_or_else(|| nt.rules[local].location());
                    let mut name = format!("`{}`", nt.pretty_name);
                    if let Some(span) = grammar.span_manager.get_byterange(&location) {
                        let pos = source.position(span.start);
                        name.push_str(&format!(" at {}:{}", pos.line + 1, pos.character + 1));
                    }
                    name
                })
                .collect::<Vec<_>>();
            message.push_str(&format!("\n  Reduce to {}", names.join(", ")));
            if rules.len() > names.len() {
                message.push_str(", …");
            }
        }
        if other > MAX_OTHER_GROUPS {
            message.push_str(&format!("\n  … and {} more", other - MAX_OTHER_GROUPS));
        }
    }
}
