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

fn action(g: &Grammar, info: &Info, a: &ConflictAction) -> Action {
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

pub fn pairs(g: &Grammar, info: &Info) -> Vec<Pair> {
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
                action(g, info, branch1_action),
                action(g, info, branch2_action),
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
