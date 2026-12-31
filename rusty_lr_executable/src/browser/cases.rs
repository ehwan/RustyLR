//! Only ambiguities need a replay with two accepting paths. Lookahead
//! examples point to the analyzer's evidence without constructing an input.
use super::{Conflict, PlaygroundTarget};
use crate::playground::{Action, Event, Project, Trace};
use rusty_lr_core::{Symbol, TerminalSymbol as T, builder::ConflictCounterexample};
use rusty_lr_parser::{error::Info, grammar::Grammar};
use std::cell::OnceCell;

pub(crate) fn collect(
    g: &Grammar,
    info: &Info,
    content: &str,
    project: &OnceCell<Option<Project>>,
    level: &str,
) -> Vec<(usize, PlaygroundTarget)> {
    let samples = match info {
        Info::ShiftReduceConflictGLR {
            counterexamples, ..
        }
        | Info::ReduceReduceConflictGLR {
            counterexamples, ..
        } => counterexamples,
        _ => return vec![],
    };
    samples
        .iter()
        .enumerate()
        .filter_map(|(i, sample)| {
            if let Some(selection) = crate::playground::lookahead::selection(sample) {
                return Some((
                    i + 1,
                    PlaygroundTarget::Lookahead {
                        level: level.into(),
                        selection,
                    },
                ));
            }
            let ConflictCounterexample::Ambiguous {
                replay: Some(replay),
                ..
            } = sample
            else {
                return None;
            };
            let word = &replay.input;
            let paths = &replay.paths;
            let [T::VirtualStart(entry), tokens @ ..] = word.as_slice() else {
                return None;
            };
            let start = g
                .builder
                .rules
                .iter()
                .find_map(|r| match r.rule.rhs.as_slice() {
                    [
                        Symbol::Terminal(T::VirtualStart(id)),
                        Symbol::NonTerminal(n),
                        Symbol::Terminal(T::Eof),
                    ] if id == entry => Some(g.nonterminals[*n].name.value()),
                    _ => None,
                })?;
            let input = materialize(g, tokens)?;
            let p = project
                .get_or_init(|| Project::build(content).ok())
                .as_ref()?;
            let trace = p.parse(&input, Some(start)).ok()?;
            let left = project_path(g, p, &paths[0])?;
            let right = project_path(g, p, &paths[1])?;
            let d = left.iter().zip(&right).take_while(|(x, y)| x == y).count();
            let pair = [*left.get(d)?, *right.get(d)?];
            let pos = left[..d].iter().filter(|x| x.is_none()).count();
            let candidates: Vec<_> = trace
                .steps
                .iter()
                .enumerate()
                .filter_map(|(fork, step)| {
                    let Event::Fork { actions, .. } = &step.event else {
                        return None;
                    };
                    if step.pos != pos || history(&trace, &step.stack) != left[..d] {
                        return None;
                    }
                    let branch = |path: &[Option<usize>]| {
                        let choice = actions.iter().position(|act| match act {
                            Action::Shift { .. } => path[d].is_none(),
                            Action::Reduce { id } => path[d] == Some(*id),
                        })?;
                        let branch = trace.branches.iter().position(|b| {
                            b.accepted
                                && b.path.iter().any(|p| p.fork == fork && p.choice == choice)
                                && history(&trace, &trace.steps[b.end].stack).starts_with(path)
                        })?;
                        Some((choice, branch))
                    };
                    Some((fork, branch(&left)?, branch(&right)?))
                })
                .collect();
            let &[(fork, (a, x), (b, y))] = candidates.as_slice() else {
                return None;
            };
            if a == b || x == y {
                return None;
            }
            Some((
                i + 1,
                PlaygroundTarget::Parse {
                    input,
                    start: start.to_owned(),
                    conflict: Some(Conflict {
                        analysis: replay.state,
                        mode: trace.mode,
                        pos,
                        fork,
                        choices: [a, b],
                        branches: [x, y],
                        actions: pair,
                    }),
                },
            ))
        })
        .collect()
}

// Analysis may merge terminal classes and renumber productions. Map
// each reduction uniquely to the unoptimized table used for parse trees.
fn project_path(g: &Grammar, p: &Project, steps: &[Option<usize>]) -> Option<Vec<Option<usize>>> {
    if !matches!(steps.first(), Some(None)) {
        return None;
    }
    steps[1..]
        .iter()
        .map(|r| {
            let Some(id) = r else { return Some(None) };
            // Map nonterminals by name and terminals by the same
            // representative used for the concrete input. Avoid
            // truncated display labels and table-local IDs.
            let rule = &g.builder.rules[*id].rule;
            let plain = p.grammar();
            let nt = |n: usize| {
                plain
                    .nonterminals_index
                    .get(g.nonterminals[n].name.value())
                    .copied()
            };
            let lhs = nt(rule.lhs)?;
            let rhs = rule
                .rhs
                .iter()
                .map(|s| {
                    Some(match *s {
                        Symbol::NonTerminal(n) => Symbol::NonTerminal(nt(n)?),
                        Symbol::Terminal(T::Terminal(k)) => {
                            let token = representative(g, k)?;
                            let mapped = if token == g.other_terminal_index {
                                plain.other_terminal_class_id
                            } else {
                                let i = plain.terminals_index.get(&g.terminals[token].name)?;
                                plain.terminal_class_id[*i]
                            };
                            Symbol::Terminal(T::Terminal(mapped))
                        }
                        Symbol::Terminal(t) => Symbol::Terminal(t),
                    })
                })
                .collect::<Option<Vec<_>>>()?;
            let mut ids = plain
                .builder
                .rules
                .iter()
                .enumerate()
                .filter(|(_, r)| r.rule.lhs == lhs && r.rule.rhs == rhs);
            let (mapped, _) = ids.next()?;
            if ids.next().is_some() {
                return None;
            }
            Some(Some(mapped))
        })
        .collect()
}

// A restored checkpoint shares nodes with its ancestor. Postorder through
// this stack includes the ancestor's actions exactly once.
fn history(trace: &Trace, stack: &[usize]) -> Vec<Option<usize>> {
    fn visit(trace: &Trace, id: usize, out: &mut Vec<Option<usize>>) {
        let node = &trace.nodes[id];
        for &child in node.children.iter().flatten() {
            visit(trace, child, out);
        }
        out.push(match trace.steps[node.step].event {
            Event::Reduce { rule } => Some(rule),
            Event::Shift { .. } => None,
            _ => unreachable!(),
        });
    }
    let mut out = Vec::new();
    for &root in stack {
        visit(trace, root, &mut out);
    }
    out
}

// Prefer an explicit terminal over the complement. Input still has to
// reach the correct action pair and accept along both paths.
fn representative(g: &Grammar, id: usize) -> Option<usize> {
    let members = &g.terminal_classes[id].terminals;
    members
        .iter()
        .copied()
        .find(|&i| i != g.other_terminal_index)
        .or_else(|| members.first().copied())
}

fn materialize(g: &Grammar, tokens: &[T<usize>]) -> Option<String> {
    use rusty_lr_parser::terminal_info::TerminalName;
    let ids = tokens
        .iter()
        .map(|t| representative(g, *t.to_term()?))
        .collect::<Option<Vec<_>>>()?;
    let input = if g.is_char || g.is_u8 {
        let chars = ids
            .into_iter()
            .map(|id| {
                if id == g.other_terminal_index {
                    return None;
                }
                let TerminalName::CharRange(lo, hi) = g.terminals[id].name else {
                    return None;
                };
                // Prefer a readable representative from a literal range.
                Some(
                    ['n', '0', 'a', ' ']
                        .into_iter()
                        .find(|c| (lo..=hi).contains(c))
                        .unwrap_or(lo),
                )
            })
            .collect::<Option<Vec<_>>>()?;
        if g.is_char {
            chars.into_iter().collect::<String>()
        } else {
            String::from_utf8(
                chars
                    .into_iter()
                    .map(u8::try_from)
                    .collect::<Result<Vec<_>, _>>()
                    .ok()?,
            )
            .ok()?
        }
    } else {
        ids.into_iter()
            .map(|id| {
                if id == g.other_terminal_index {
                    return Some("<Others>");
                }
                g.terminals[id].name.ident_str()
            })
            .collect::<Option<Vec<_>>>()?
            .join(" ")
    };
    // Textareas normalize carriage returns, so those positions would drift.
    (!input.contains(['\r', '\0'])).then_some(input)
}
