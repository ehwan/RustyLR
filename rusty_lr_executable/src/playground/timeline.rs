//! Walk final RustyLR table rows. Positions count input tokens, never bytes
//! of the JSON transport. Immutable node indices survive branch restores.

mod preview;
mod recovery;
use super::Project;
use super::replay::Mode;
pub(super) use preview::WINDOW;
use recovery::Phase;
use rusty_lr_core::{Symbol, TerminalSymbol};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::terminal_info::TerminalName;
use serde::Serialize;
use std::collections::{BTreeMap, BTreeSet};

type Term = TerminalSymbol<usize>;
const MAX_INPUT: usize = 256;
// The stack diagnostic fixture needs 128 prefix symbols plus a lookahead path.
const MAX_STACK: usize = 160;
pub(super) const MAX_STEPS: usize = 2048;
const MAX_BRANCHES: usize = 64;

#[derive(Serialize)]
pub struct Trace {
    pub start: String,
    starts: Vec<String>,
    pub mode: &'static str,
    pub chars: Vec<String>,
    pub steps: Vec<Step>,
    pub branches: Vec<Branch>,
    pub contexts: Vec<Prefix>,
    pub nodes: Vec<Node>,
    pub rules: Vec<Rule>,
}

#[derive(Serialize)]
pub struct Node {
    pub label: String,
    pub state: usize,
    pub from: usize,
    pub to: usize,
    pub step: usize,
    depth: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub children: Option<Vec<usize>>,
}

#[derive(Serialize)]
pub struct Rule {
    id: usize,
    pub lhs: String,
    pub rhs: Vec<String>,
}

#[derive(Clone, Copy, Serialize)]
#[serde(tag = "type", rename_all = "lowercase")]
pub enum Action {
    Shift {
        target: usize,
        #[serde(skip)]
        fold: Option<usize>,
    },
    Reduce {
        id: usize,
    },
}

#[derive(Serialize)]
#[serde(tag = "type", rename_all = "lowercase")]
pub enum Event {
    Start,
    Decision {
        sources: Vec<usize>,
    },
    Candidate {
        decision: usize,
        rank: usize,
        source: usize,
    },
    Recovery {
        phase: Phase,
        #[serde(skip_serializing_if = "Vec::is_empty")]
        discarded: Vec<usize>,
    },
    Shift {
        #[serde(skip_serializing_if = "Option::is_none")]
        fold: Option<usize>,
        #[serde(skip_serializing_if = "Option::is_none")]
        chain: Option<(usize, usize)>,
    },
    Reduce {
        rule: usize,
    },
    Prune {
        action: Action,
        blocked_at: usize,
    },
    Fork {
        #[serde(skip_serializing_if = "Option::is_none")]
        on_error: Option<usize>,
        number: usize,
        actions: Vec<Action>,
    },
    Restore {
        fork: usize,
        choice: usize,
    },
    Accept,
    Reject,
}

#[derive(Serialize)]
pub struct Step {
    #[serde(flatten)]
    pub event: Event,
    /// The traversal segment containing this step. A later branch can
    /// share its prefix without repeating the shifts before the fork.
    pub branch: usize,
    pub pos: usize,
    pub stack: Vec<usize>,
    pub state: usize,
    pub checkpoints: usize,
    /// One link to the next restore for each pending fork, innermost first.
    pub restores: Vec<usize>,
    pub expected: Vec<String>,
}

#[derive(Serialize)]
pub struct Prefix {
    /// Start or shifts reaching this prefix, before acting on the next token.
    pub steps: Vec<usize>,
    pub expected: Vec<String>,
}

#[derive(Clone, Copy, Serialize)]
pub struct Choice {
    pub fork: usize,
    pub choice: usize,
}

#[derive(Serialize)]
pub struct Branch {
    pub start: usize,
    pub end: usize,
    pub path: Vec<Choice>,
    pub accepted: bool,
}

struct Cursor {
    initial: usize,
    pos: usize,
    stack: Vec<usize>,
    // One checkpoint per unfinished fork, even with three or more choices.
    pending: Vec<Choice>,
    // (Decision step, candidate rank) in reverse discovery order.
    parked: Vec<(usize, usize)>,
    path: Vec<Choice>,
    budget: usize,
    detailed: bool,
    offset: usize,
}

pub(super) fn actions(g: &Grammar, state: usize, term: Term) -> Vec<Action> {
    let row = &g.states[state];
    let mut actions = Vec::new();
    if let Ok(i) = row.reduce_map.binary_search_by_key(&term, |x| x.0) {
        actions.extend(row.reduce_map[i].1.iter().map(|&id| Action::Reduce { id }));
    }
    if let Ok(i) = row.shift_goto_map_term.binary_search_by_key(&term, |x| x.0) {
        let shift = Action::Shift {
            target: row.shift_goto_map_term[i].1.state,
            fold: row.shift_goto_map_term[i].1.fold.rule().map(usize::from),
        };
        if row.shift_first_terms.binary_search(&term).is_ok() {
            actions.insert(0, shift);
        } else {
            actions.push(shift);
        }
    }
    actions
}

pub(super) fn goto(g: &Grammar, state: usize, lhs: usize) -> Result<usize, String> {
    let row = &g.states[state].shift_goto_map_nonterm;
    row.binary_search_by_key(&lhs, |x| x.0)
        .map(|i| row[i].1.state)
        .map_err(|_| format!("Missing goto in state {state}."))
}

// A reduction in this row alone does not prove that the active stack can
// consume the lookahead. Follow reductions with the *same* candidate until
// a shift, including the augmented production's final EOF shift, is found.
fn viable(g: &Grammar, stack: &[usize], term: Term, budget: &mut usize) -> Result<bool, String> {
    let mut todo = vec![stack.to_vec()];
    while let Some(states) = todo.pop() {
        *budget = budget
            .checked_sub(1)
            .ok_or("Expected token search limit reached.")?;
        let state = *states.last().unwrap();
        // A goto can enter the first row of a compressed shift chain.
        if g.states[state].chain.is_some() {
            if preview::chain_step(g, (state, 0), term).is_some() {
                return Ok(true);
            }
            continue;
        }
        let choices = actions(g, state, term);
        if choices.iter().any(|a| matches!(a, Action::Shift { .. })) {
            return Ok(true);
        }
        for action in choices {
            if let Action::Reduce { id } = action {
                let rule = &g.builder.rules[id].rule;
                let mut next = states[..states.len() - rule.rhs.len()].to_vec();
                if next.len() > MAX_STACK || todo.len() >= MAX_STEPS {
                    return Err("Expected token search limit reached.".into());
                }
                next.push(goto(g, *next.last().unwrap(), rule.lhs)?);
                todo.push(next);
            }
        }
    }
    Ok(false)
}

impl Trace {
    // On a synthetic lookahead the retained stack can end before the
    // discarded input, even though the input cursor has not moved.
    fn reduction(
        &self,
        c: &mut Cursor,
        g: &Grammar,
        id: usize,
        end: usize,
    ) -> Result<Node, String> {
        let rule = &g.builder.rules[id].rule;
        let keep = c
            .stack
            .len()
            .checked_sub(rule.rhs.len())
            .ok_or("Invalid reduction width.")?;
        let children = c.stack.split_off(keep);
        let state = goto(g, self.state(c), rule.lhs)?;
        let depth = 1 + children
            .iter()
            .map(|&i| self.nodes[i].depth)
            .max()
            .unwrap_or(0);
        // Each shift fold can retain one extra level without a stack slot.
        let depth_limit = if g.optimize { MAX_INPUT + 64 } else { 64 };
        if c.detailed && depth > depth_limit {
            return Err(format!(
                "Tree deeper than {depth_limit} levels. Simplify the grammar or input."
            ));
        }
        let from = children.first().map_or(end, |&i| self.nodes[i].from);
        Ok(Node {
            label: self.rules[id].lhs.clone(),
            state,
            from,
            to: end,
            step: self.steps.len(),
            depth,
            children: c.detailed.then_some(children),
        })
    }

    // Only a complete search can account for every path to a prefix. A
    // reduction or restore already depends on the *next* lookahead and
    // must not be counted as another arrival at the prefix.
    fn index_contexts(&mut self) {
        let mut arrivals = Vec::<Vec<usize>>::new();
        for (i, step) in self.steps.iter().enumerate() {
            if matches!(
                step.event,
                Event::Start
                    | Event::Shift { .. }
                    | Event::Recovery {
                        phase: Phase::Absorb,
                        ..
                    }
            ) {
                if step.pos == arrivals.len() {
                    arrivals.push(Vec::new());
                }
                arrivals[step.pos].push(i);
            }
        }
        self.contexts = arrivals
            .into_iter()
            .map(|steps| {
                let mut seen = BTreeSet::new();
                let expected = steps
                    .iter()
                    .flat_map(|&i| &self.steps[i].expected)
                    .filter(|token| seen.insert(token.as_str()))
                    .cloned()
                    .collect();
                Prefix { steps, expected }
            })
            .collect();

        // Walking backwards, each restore replaces the next choice for
        // its fork. Before the fork itself that checkpoint did not exist.
        let mut pending = BTreeMap::new();
        for (i, step) in self.steps.iter_mut().enumerate().rev() {
            step.restores = pending.values().rev().copied().collect();
            debug_assert_eq!(step.restores.len(), step.checkpoints);
            match step.event {
                Event::Restore { fork, .. } => {
                    pending.insert((fork, 0), i);
                }
                Event::Fork { .. } => {
                    pending.remove(&(i, 0));
                }
                Event::Candidate { decision, rank, .. } if rank > 0 => {
                    pending.insert((decision, usize::MAX - rank), i);
                }
                Event::Decision { .. } => pending.clear(),
                _ => {}
            }
        }
    }

    fn state(&self, c: &Cursor) -> usize {
        c.stack.last().map_or(c.initial, |&n| self.nodes[n].state)
    }

    fn record(
        &mut self,
        c: &mut Cursor,
        g: &Grammar,
        empty: Option<Term>,
        event: Event,
    ) -> Result<(), String> {
        if self.steps.len() >= MAX_STEPS || c.stack.len() > MAX_STACK {
            return Err("Trace limit reached. Try a shorter input or simpler grammar.".into());
        }
        let state = self.state(c);
        let expected = if c.detailed {
            self.expected(c, g, empty, state)?
        } else {
            Vec::new()
        };
        self.steps.push(Step {
            event,
            branch: self.branches.len(),
            pos: c.pos,
            stack: c.stack.clone(),
            state,
            checkpoints: c.pending.len() + c.parked.len(),
            restores: vec![],
            expected,
        });
        Ok(())
    }

    fn expected(
        &self,
        c: &mut Cursor,
        g: &Grammar,
        empty: Option<Term>,
        state: usize,
    ) -> Result<Vec<String>, String> {
        let row = &g.states[state];
        if let Some(chain) = &row.chain {
            let term = chain
                .steps
                .get(c.offset)
                .ok_or("Invalid shift chain offset.")?
                .0;
            return Ok(vec![g.class_pretty_name_list(term, 4)]);
        }
        let mut candidates = row
            .shift_goto_map_term
            .iter()
            .map(|x| x.0)
            .chain(row.reduce_map.iter().map(|x| x.0))
            .collect::<Vec<_>>();
        candidates.sort_unstable();
        candidates.dedup();
        let states = std::iter::once(c.initial)
            .chain(c.stack.iter().map(|&i| self.nodes[i].state))
            .collect::<Vec<_>>();
        let mut expected = Vec::new();
        for term in candidates {
            if matches!(term, Term::Error | Term::VirtualStart(_)) || Some(term) == empty {
                continue;
            }
            if viable(g, &states, term, &mut c.budget)? {
                expected.push(g.class_pretty_name_list(term, 4));
            }
        }
        Ok(expected)
    }
}

impl Project {
    pub fn parse(&self, input: &str, requested: Option<&str>) -> Result<Trace, String> {
        self.walk(input, requested, None)
    }

    // The tree and Context queries retain the complete forest. Replay only
    // needs stack snapshots and operations, including compressed shifts.
    pub(super) fn walk(
        &self,
        input: &str,
        requested: Option<&str>,
        replay: Option<Mode>,
    ) -> Result<Trace, String> {
        self.walk_with_recovery(input, requested, replay, false)
    }

    pub(super) fn walk_with_recovery(
        &self,
        input: &str,
        requested: Option<&str>,
        replay: Option<Mode>,
        recovery: bool,
    ) -> Result<Trace, String> {
        let detailed = replay.is_none();
        let recovery = recovery && detailed && self.grammar.error_used;
        let planned = replay.is_some_and(|mode| mode != Mode::Paths);
        let mut preview = preview::Preview::default();
        let g = &self.grammar;
        let (entry, name) = entry(g, requested)?;
        let [
            Action::Shift {
                target: initial, ..
            },
        ] = actions(g, 0, Term::VirtualStart(entry))[..]
        else {
            return Err("Missing start transition.".into());
        };
        let (tokens, chars): (Vec<_>, Vec<_>) = classify(g, input)?.into_iter().unzip();
        let empty = covers_domain(g).then_some(Term::Terminal(g.other_terminal_class_id));
        let rules = g
            .builder
            .rules
            .iter()
            .enumerate()
            .map(|(id, r)| Rule {
                id,
                lhs: g.nonterm_pretty_name(r.rule.lhs),
                rhs: r
                    .rule
                    .rhs
                    .iter()
                    .map(|s| match *s {
                        Symbol::NonTerminal(n) => g.nonterm_pretty_name(n),
                        Symbol::Terminal(t) => {
                            g.class_pretty_name_list(t, if detailed { 4 } else { usize::MAX })
                        }
                    })
                    .collect(),
            })
            .collect();
        let mut trace = Trace {
            start: name.to_owned(),
            starts: self.starts.clone(),
            mode: self.mode(),
            chars,
            rules,
            nodes: vec![],
            steps: vec![],
            branches: vec![],
            contexts: vec![],
        };
        let mut c = Cursor {
            initial,
            pos: 0,
            stack: vec![],
            pending: vec![],
            parked: vec![],
            path: vec![],
            budget: 200_000,
            detailed,
            offset: 0,
        };
        let mut forks = 0;
        let mut start = 0;
        // A checkpoint replaying buffered input can fail before reaching
        // the current feed. Only failures at the frontier can be recovered.
        let mut frontier = 0;
        let mut waiting = Vec::new();
        let mut from_candidate = false;
        let mut on_error = None;
        let merges = recovery && g.list_fold_plan().has_merges;
        trace.record(&mut c, g, empty, Event::Start)?;
        loop {
            if recovery && c.pos > frontier {
                // A normal shift cancels all failures saved for that feed.
                // Leave pending checkpoints available for later tokens.
                frontier = c.pos;
                waiting.clear();
            }
            let term = if on_error.is_some() {
                Term::Error
            } else {
                tokens.get(c.pos).copied().map_or(Term::Eof, Term::Terminal)
            };
            let state = trace.state(&c);
            // A compressed row consumes one token per offset. It cannot
            // fork or reduce until the last shift reaches the target row.
            let mut chain = None;
            if replay.is_some_and(Mode::previews) {
                preview.begin(c.pos);
            }
            let mut choices = if let Some(row) = &g.states[state].chain {
                if let Some((target, next)) = preview::chain_step(g, (state, c.offset), term) {
                    chain = Some((c.offset + 1, row.steps.len()));
                    c.offset = next;
                    vec![Action::Shift { target, fold: None }]
                } else {
                    vec![]
                }
            } else {
                actions(g, state, term)
            };
            if (planned || recovery) && choices.iter().any(|a| matches!(a, Action::Reduce { .. })) {
                for event in preview.filter(&trace, &mut c, g, &tokens, term, &mut choices)? {
                    if planned {
                        trace.record(&mut c, g, empty, event)?;
                    }
                }
            }
            // Validate the lookahead before committing its reductions, so
            // recovery sees the original stack on NoAction.
            let mut held = false;
            if recovery && choices.is_empty() && term != Term::Eof {
                if on_error.is_some() {
                    return Err("The planned synthetic shift became unreachable.".into());
                }
                if std::mem::take(&mut from_candidate) {
                    on_error = trace.unwind(&mut c, g, empty)?;
                } else if c.pos < frontier {
                    trace.record(&mut c, g, empty, Phase::Past.event())?;
                } else if merges {
                    // A merge can change the number of surviving candidates.
                    trace.record(&mut c, g, empty, Phase::Deferred.event())?;
                } else if !c.pending.is_empty() || !c.parked.is_empty() || !waiting.is_empty() {
                    waiting.push(trace.steps.len());
                    trace.record(&mut c, g, empty, Phase::Hold.event())?;
                    held = true;
                } else {
                    trace.record(&mut c, g, empty, Phase::Detect.event())?;
                    on_error = trace.unwind(&mut c, g, empty)?;
                }
                if on_error.is_some() {
                    continue;
                }
            }
            let action = if choices.is_empty()
                || (term == Term::Eof && matches!(choices[0], Action::Shift { .. }))
            {
                let accepted = !choices.is_empty();
                if !held {
                    trace.record(
                        &mut c,
                        g,
                        empty,
                        if accepted {
                            Event::Accept
                        } else {
                            Event::Reject
                        },
                    )?;
                }
                trace.branches.push(Branch {
                    start,
                    end: trace.steps.len() - 1,
                    path: c.path.clone(),
                    accepted,
                });
                if accepted && replay == Some(Mode::First) {
                    break;
                }
                if c.pending.is_empty() && c.parked.is_empty() && waiting.is_empty() {
                    break;
                }
                if trace.branches.len() >= MAX_BRANCHES {
                    return Err("More than 64 branches. Try a shorter input.".into());
                }
                start = trace.steps.len();
                c.offset = 0;
                preview.restore();
                let Some(Choice { fork, choice }) = c.pending.pop() else {
                    trace.next_candidate(&mut c, g, empty, &mut waiting)?;
                    from_candidate = true;
                    continue;
                };
                let saved = &trace.steps[fork];
                c.pos = saved.pos;
                c.stack.clone_from(&saved.stack);
                // A completed outer choice may have no live checkpoint.
                // Keep its path entry while restoring a nested choice.
                c.path.retain(|p| p.fork < fork);
                c.path.push(Choice { fork, choice });
                let Event::Fork {
                    actions,
                    on_error: saved_error,
                    ..
                } = &saved.event
                else {
                    unreachable!()
                };
                on_error = *saved_error;
                if choice + 1 < actions.len() {
                    c.pending.push(Choice {
                        fork,
                        choice: choice + 1,
                    });
                }
                let action = actions[choice];
                trace.record(&mut c, g, empty, Event::Restore { fork, choice })?;
                action
            } else {
                let action = choices[0];
                if choices.len() > 1 {
                    forks += 1;
                    let fork = trace.steps.len();
                    c.pending.push(Choice { fork, choice: 1 });
                    c.path.push(Choice { fork, choice: 0 });
                    trace.record(
                        &mut c,
                        g,
                        empty,
                        Event::Fork {
                            on_error,
                            number: forks,
                            actions: choices,
                        },
                    )?;
                }
                action
            };
            let step = trace.steps.len();
            let (node, event) = match action {
                Action::Shift { target, fold } => {
                    if let Some(from) = on_error.take() {
                        debug_assert!(fold.is_none());
                        let retry = Term::Terminal(tokens[c.pos]);
                        trace.retry(&mut c, g, empty, retry, from, target)?;
                        continue;
                    }
                    let mut from = c.pos;
                    let mut children = None;
                    let mut depth = 0;
                    let label = if let Some(id) = fold {
                        // The incoming token is the last symbol of the
                        // folded production. Init consumes just that token.
                        // Append replaces the prior list and any separator.
                        let width = g.builder.rules[id].rule.rhs.len();
                        let keep = (c.stack.len() + 1)
                            .checked_sub(width)
                            .ok_or("Invalid fold width.")?;
                        if keep < c.stack.len() {
                            from = trace.nodes[c.stack[keep]].from;
                        }
                        if detailed {
                            // A fused shift has no intermediate stack state.
                            // Its token is an arena leaf at the same step,
                            // attached only to the actual fold result.
                            let mut popped = c.stack.split_off(keep);
                            depth = 1 + popped
                                .iter()
                                .map(|&i| trace.nodes[i].depth)
                                .max()
                                .unwrap_or(0);
                            popped.push(trace.nodes.len());
                            trace.nodes.push(Node {
                                label: trace.chars[c.pos].clone(),
                                state: target,
                                from: c.pos,
                                to: c.pos + 1,
                                step,
                                depth: 0,
                                children: None,
                            });
                            children = Some(popped);
                        } else {
                            c.stack.truncate(keep);
                        }
                        trace.rules[id].lhs.clone()
                    } else {
                        trace.chars[from].clone()
                    };
                    c.pos += 1;
                    (
                        Node {
                            label,
                            state: target,
                            from,
                            to: c.pos,
                            step,
                            depth,
                            children,
                        },
                        Event::Shift { fold, chain },
                    )
                }
                Action::Reduce { id } => {
                    let end = on_error.unwrap_or(c.pos);
                    (
                        trace.reduction(&mut c, g, id, end)?,
                        Event::Reduce { rule: id },
                    )
                }
            };
            c.stack.push(trace.nodes.len());
            trace.nodes.push(node);
            trace.record(&mut c, g, empty, event)?;
        }
        if detailed {
            trace.index_contexts();
        }
        Ok(trace)
    }
}

// Explicit literal ranges are disjoint and ordered. Exclude an unreachable
// fallback from both live expectations and syntax errors, as generated parsers
// do with EMPTY_FALLBACK. A Rust char cannot inhabit the surrogate gap.
fn covers_domain(grammar: &Grammar) -> bool {
    let limit = if grammar.is_u8 {
        256
    } else if grammar.is_char {
        0x110000
    } else {
        return false;
    };
    let mut next = 0;
    for (lo, hi) in grammar.range_resolver.iter() {
        if lo > next && !(next >= 0xd800 && lo <= 0xe000) {
            return false;
        }
        next = hi + 1;
    }
    next == limit
}

// Each augmented production pairs a virtual start token with a declared
// nonterminal. Use that binding even when several starts share a prefix.
pub(super) fn entry<'a>(
    grammar: &'a Grammar,
    requested: Option<&str>,
) -> Result<(u32, &'a str), String> {
    let mut entries = Vec::new();
    for rule in &grammar.builder.rules {
        if let [
            Symbol::Terminal(TerminalSymbol::VirtualStart(id)),
            Symbol::NonTerminal(n),
            Symbol::Terminal(TerminalSymbol::Eof),
        ] = rule.rule.rhs.as_slice()
        {
            entries.push((*id, grammar.nonterminals[*n].name.value().as_str()));
        }
    }
    if let Some(name) = requested {
        if let Some(&selected) = entries.iter().find(|(_, n)| *n == name) {
            return Ok(selected);
        }
    } else if let [only] = entries.as_slice() {
        return Ok(*only);
    }
    let names = entries
        .iter()
        .map(|(_, n)| *n)
        .collect::<Vec<_>>()
        .join(", ");
    Err(format!("choose --start from: {names}"))
}

pub(super) fn classify(grammar: &Grammar, input: &str) -> Result<Vec<(usize, String)>, String> {
    let count = if grammar.is_char {
        input.chars().count()
    } else if grammar.is_u8 {
        input.len()
    } else {
        input.split_whitespace().count()
    };
    if count > MAX_INPUT {
        return Err(format!("Use at most {MAX_INPUT} input tokens."));
    }
    let literal = |code| {
        grammar
            .terminal_classes
            .iter()
            .position(|class| {
                class
                    .ranges
                    .iter()
                    .any(|&(lo, hi)| (lo..=hi).contains(&code))
            })
            .unwrap_or(grammar.other_terminal_class_id)
    };
    if grammar.is_char {
        return Ok(input
            .chars()
            .map(|ch| (literal(ch as u32), ch.to_string()))
            .collect());
    }
    if grammar.is_u8 {
        return Ok(input
            .bytes()
            .map(|byte| (literal(byte as u32), format!("0x{byte:02X}")))
            .collect());
    }

    // The user supplies already classified tokens. Rust patterns may
    // overlap and a lexer may depend on arbitrary application state.
    input
        .split_whitespace()
        .enumerate()
        .map(|(index, name)| {
            if name == "<Others>" {
                return Ok((grammar.other_terminal_class_id, name.to_owned()));
            }
            let key = TerminalName::Ident(name.to_owned());
            let Some(&terminal) = grammar
                .terminals_index
                .get(&key)
                .filter(|&&t| t != grammar.other_terminal_index)
            else {
                return Err(format!("unknown %token name {name:?} at token {index}"));
            };
            Ok((grammar.terminal_class_id[terminal], name.to_owned()))
        })
        .collect()
}
