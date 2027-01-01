//! Display the generator's pair-local evidence without running another search.
//! The representative stack can contain nonterminals and the next tokens can
//! lead to dead ends. Neither is a complete input for the syntax debugger.

use rusty_lr_core::{
    Symbol, TerminalSymbol,
    builder::{ConflictAction, ConflictCounterexample},
};
use rusty_lr_parser::{
    error::Info,
    grammar::{Grammar, rendered_diagnostics::prefix_stop},
};
use serde::Serialize;

type Term = TerminalSymbol<usize>;
type Example = ConflictCounterexample<Term, usize>;

/// A cell and its two ordered actions in the table before compression.
/// Keep IDs separate from presentation, including for duplicate productions.
#[derive(Clone, Serialize)]
pub struct Selection {
    pub state: usize,
    pub terminal: String,
    pub actions: [String; 2],
}

/// Extra UI metadata. A report can group multiple cells and lookaheads.
/// Only the evidence for one example can identify a specific cell.
#[derive(Serialize)]
pub struct Conflict {
    kind: &'static str,
    tokens: Vec<String>,
    incomplete: bool,
    lalr_merge: bool,
    ambiguous: Vec<Ambiguity>,
}

#[derive(Serialize)]
struct Ambiguity {
    number: usize,
    actions: [Action; 2],
    cell: Option<Cell>,
}

#[derive(Serialize)]
struct Cell {
    selection: Selection,
    token: String,
}

#[derive(Serialize)]
pub struct Pair {
    pub number: usize,
    pub incomplete: bool,
    pub lalr_merge: bool,
    pub selection: Selection,
    pub token: String,
    pub actions: [Action; 2],
    pub prefix: Vec<String>,
    pub shared: Vec<String>,
    pub next: [Vec<String>; 2],
    pub result: ResultKind,
}

#[derive(Serialize)]
pub struct Action {
    pub label: String,
    pub production: String,
    pub backtrace: Vec<String>,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    sources: Vec<String>,
}

#[derive(Serialize)]
#[serde(tag = "kind", rename_all = "lowercase")]
pub enum ResultKind {
    Bounded {
        tokens: usize,
    },
    Unbounded {
        entry: Vec<String>,
        repeat: Option<(usize, usize)>,
        head: [Vec<String>; 2],
        cycle: [Vec<String>; 2],
    },
    Unknown {
        reason: String,
    },
}

fn action_id(action: &ConflictAction) -> String {
    match action {
        ConflictAction::Reduce { production_idx } => format!("r{production_idx}"),
        ConflictAction::Shift { shift_rules } => {
            let ids = shift_rules.iter().map(usize::to_string).collect::<Vec<_>>();
            format!("s{}", ids.join("."))
        }
    }
}

pub fn selection(example: &Example) -> Option<Selection> {
    let Example::LookaheadConflict {
        lookahead,
        branch1_action,
        branch2_action,
        bound,
        witness,
        unknown,
        ..
    } = example
    else {
        return None;
    };
    let state = match (bound, witness, unknown) {
        (Some(b), None, None) => b.state,
        (None, Some(w), None) => w.state,
        (None, None, Some((s, _))) => *s,
        _ => return None,
    };
    Some(Selection {
        state,
        terminal: lookahead.to_string(),
        actions: [action_id(branch1_action), action_id(branch2_action)],
    })
}

fn action(g: &Grammar, info: &Info, a: &ConflictAction, interactive: bool) -> Action {
    // A shift can serve several productions. Keep all distinct declared
    // rules in the same order as the report, independent of pretty names.
    let mut sources = Vec::new();
    if interactive {
        let ids = match a {
            ConflictAction::Reduce { production_idx } => std::slice::from_ref(production_idx),
            ConflictAction::Shift { shift_rules } => shift_rules.as_slice(),
        };
        let mut seen = std::collections::HashSet::new();
        for &id in ids {
            if let Some(name) = super::source_rule(g, id)
                && seen.insert(name)
            {
                sources.push(name.to_owned());
            }
        }
    }
    let production = |id: usize| {
        let rule = &g.builder.rules[id].rule;
        let text = rule.clone().map(
            |t| g.class_pretty_name_list(t, 5),
            |n| g.nonterm_pretty_name(n),
        );
        format!("#{id}  {text}")
    };
    match a {
        ConflictAction::Reduce { production_idx: id } => Action {
            label: format!(
                "Reduce {}",
                g.nonterm_pretty_name(g.builder.rules[*id].rule.lhs)
            ),
            production: production(*id),
            sources,
            // The group already has a trace for each production. The first
            // line is a CLI heading, replaced by the column label in the UI.
            backtrace: match info {
                Info::ShiftReduceConflictGLR { reduce_rules, .. }
                | Info::ReduceReduceConflictGLR { reduce_rules, .. } => reduce_rules
                    .iter()
                    .find(|(rule, _)| rule == id)
                    .and_then(|(_, lines)| lines.get(1..))
                    .unwrap_or_default()
                    .to_vec(),
                _ => Vec::new(),
            },
        },
        ConflictAction::Shift { shift_rules } => Action {
            label: "Shift".into(),
            sources,
            production: match shift_rules.as_slice() {
                [] => String::new(),
                [id] => production(*id),
                [first, rest @ ..] => format!("{} (+{} more)", production(*first), rest.len()),
            },
            backtrace: match info {
                Info::ShiftReduceConflictGLR {
                    shift_rules_backtrace,
                    ..
                } => shift_rules_backtrace.clone(),
                _ => Vec::new(),
            },
        },
    }
}

pub fn conflict(g: &Grammar, info: &Info) -> Option<Conflict> {
    let (kind, terms, coverage, examples) = match info {
        Info::ShiftReduceConflictGLR {
            term,
            coverage,
            counterexamples,
            ..
        } => (
            "Shift / Reduce",
            std::slice::from_ref(term),
            coverage,
            counterexamples,
        ),
        Info::ReduceReduceConflictGLR {
            terms,
            coverage,
            counterexamples,
            ..
        } => (
            "Reduce / Reduce",
            terms.as_slice(),
            coverage,
            counterexamples,
        ),
        _ => return None,
    };
    let token = |t: &Term| g.class_pretty_name_list(*t, 5);
    let mut ambiguous = Vec::new();
    for (i, example) in examples.iter().enumerate() {
        let Example::Ambiguous {
            replay,
            branch1_action,
            branch2_action,
            ..
        } = example
        else {
            continue;
        };
        // The minimized fragment may omit the lookahead, or represent
        // several incoming stacks. Recover the exact terminal only from
        // the replay prefix captured at divergence. Never use that prefix
        // as a complete input or present it as an observed accepting run.
        let cell = replay.as_ref().and_then(|r| {
            let prefix = r.paths[0]
                .iter()
                .zip(&r.paths[1])
                .take_while(|(a, b)| a == b);
            let pos = prefix.filter(|(a, _)| a.is_none()).count();
            // confirm_merge stores this candidate only if the lookahead
            // at that exact shift count (including virtual start) matches.
            // An omitted suffix can therefore stand for EOF here only.
            if pos > r.input.len() {
                return None;
            }
            let t = r.input.get(pos).copied().unwrap_or(Term::Eof);
            terms.contains(&t).then(|| Cell {
                selection: Selection {
                    state: r.state,
                    terminal: t.to_string(),
                    actions: [action_id(branch1_action), action_id(branch2_action)],
                },
                token: token(&t),
            })
        });
        ambiguous.push(Ambiguity {
            number: i + 1,
            cell,
            actions: [
                action(g, info, branch1_action, true),
                action(g, info, branch2_action, true),
            ],
        });
    }
    Some(Conflict {
        kind,
        tokens: terms.iter().map(token).collect(),
        incomplete: coverage.incomplete,
        lalr_merge: coverage.lalr_merge,
        ambiguous,
    })
}

pub fn pairs(g: &Grammar, info: &Info, interactive: bool) -> Vec<Pair> {
    let (examples, coverage) = match info {
        Info::ShiftReduceConflictGLR {
            counterexamples,
            coverage,
            ..
        }
        | Info::ReduceReduceConflictGLR {
            counterexamples,
            coverage,
            ..
        } => (counterexamples, coverage),
        _ => return Vec::new(),
    };
    let term = |t: &Term| g.class_pretty_name_list(*t, 5);
    let word = |ts: &[Term]| ts.iter().map(term).collect::<Vec<_>>();
    examples
        .iter()
        .enumerate()
        .filter_map(|(i, example)| {
            let selection = selection(example)?;
            let Example::LookaheadConflict {
                prefix,
                lookahead,
                branch1_action,
                branch2_action,
                continuation,
                branch1_next,
                branch2_next,
                bound,
                witness,
                unknown,
            } = example
            else {
                return None;
            };
            let result = if let Some(b) = bound {
                ResultKind::Bounded { tokens: b.tokens }
            } else if let Some(w) = witness {
                ResultKind::Unbounded {
                    entry: word(&w.entry),
                    repeat: w.repeat_entry,
                    head: [word(&w.head[0]), word(&w.head[1])],
                    cycle: [word(&w.cycle[0]), word(&w.cycle[1])],
                }
            } else {
                ResultKind::Unknown {
                    reason: prefix_stop(unknown.as_ref()?.1),
                }
            };
            let prefix = prefix
                .iter()
                .filter_map(|sym| match sym {
                    Symbol::Terminal(t) if t.is_virtual_start() => None,
                    Symbol::Terminal(t) => Some(term(t)),
                    Symbol::NonTerminal(n) => Some(g.nonterm_pretty_name(*n)),
                })
                .collect();
            let mut actions = [
                action(g, info, branch1_action, interactive),
                action(g, info, branch2_action, interactive),
            ];
            if actions[0].label == actions[1].label {
                for (action, branch) in actions.iter_mut().zip([branch1_action, branch2_action]) {
                    if let ConflictAction::Reduce {
                        production_idx: rule,
                    } = branch
                    {
                        action.label.push_str(&format!(" #{rule}"));
                    }
                }
            }
            Some(Pair {
                number: i + 1,
                incomplete: coverage.incomplete,
                lalr_merge: coverage.lalr_merge,
                selection,
                token: term(lookahead),
                actions,
                prefix,
                shared: word(continuation),
                next: [word(branch1_next), word(branch2_next)],
                result,
            })
        })
        .collect()
}
