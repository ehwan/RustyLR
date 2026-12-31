//! Align two syntax walks for display. Each column retains its own DFS
//! order. An alignment is neither a state mapping nor an equivalence test.

mod folds;

use super::timeline::{Action, Event, Trace, WINDOW};
use super::{Optimization, Project, arguments};
use folds::Dispatch;
use rusty_lr_parser::grammar::Grammar;
use serde::Serialize;

#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize, serde::Deserialize)]
#[cfg_attr(not(target_arch = "wasm32"), derive(clap::ValueEnum))]
#[serde(rename_all = "lowercase")]
pub enum Mode {
    #[default]
    Paths,
    Incremental,
    Batch,
    First,
}

impl Mode {
    pub(super) fn previews(self) -> bool {
        matches!(self, Self::Batch | Self::First)
    }
}

#[derive(Serialize)]
pub struct Planning {
    pub mode: Mode,
    pub window: usize,
    pub merges: bool,
}

#[derive(Serialize)]
pub struct Replay {
    #[serde(skip_serializing_if = "Option::is_none")]
    pub planning: Option<Planning>,
    pub start: String,
    pub tokens: Vec<String>,
    pub before: Track,
    pub after: Track,
    pub frames: Vec<[usize; 2]>,
    pub stops: Vec<usize>,
}

#[derive(Serialize)]
pub struct Track {
    pub level: String,
    pub symbols: Vec<String>,
    pub steps: Vec<Operation>,
    pub shifts: usize,
    pub reductions: usize,
    pub folds: usize,
    pub restores: usize,
    pub accepted: usize,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub pruned: Option<usize>,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Serialize)]
pub enum Kind {
    Start,
    Shift,
    Reduce,
    Fold,
    Prune,
    Fork,
    Restore,
    Accept,
    Reject,
}

#[derive(Serialize)]
pub struct Operation {
    pub kind: Kind,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub blocked_at: Option<usize>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub rule: Option<usize>,
    pub detail: String,
    pub pos: usize,
    pub state: usize,
    pub branch: usize,
    pub checkpoints: usize,
    pub stack: Vec<usize>,
    pub fold: Option<usize>,
    pub chain: Option<(usize, usize)>,
}

fn track(g: &Grammar, trace: Trace, level: &str, tokens: &[String], mode: Mode) -> Track {
    let dispatch = folds::classify(g, &trace, mode);
    let production = |id: usize| {
        let r = &trace.rules[id];
        let rhs = if r.rhs.is_empty() {
            "ε".into()
        } else {
            r.rhs.join(" ")
        };
        format!("{} → {rhs}", r.lhs)
    };
    let mut track = Track {
        level: level.into(),
        symbols: trace.nodes.into_iter().map(|n| n.label).collect(),
        steps: Vec::with_capacity(trace.steps.len()),
        shifts: 0,
        reductions: 0,
        folds: 0,
        restores: 0,
        accepted: 0,
        pruned: (mode != Mode::Paths).then_some(0),
    };
    for (index, step) in trace.steps.into_iter().enumerate() {
        let (mut folded, mut chained) = (None, None);
        let mut blocked_at = None;
        let mut reduced = None;
        let (kind, detail) = match step.event {
            Event::Decision { .. } | Event::Candidate { .. } | Event::Recovery { .. } => {
                unreachable!("recovery is opt-in on the main tree")
            }
            Event::Start => (Kind::Start, trace.start.clone()),
            Event::Shift { fold, chain } => {
                track.shifts += 1;
                let mut text = tokens[step.pos - 1].clone();
                if let Some(rule) = fold {
                    track.folds += 1;
                    text.push_str(&format!(" · Fold {}", production(rule)));
                }
                if let Some((n, len)) = chain {
                    text.push_str(&format!(" · Chain {n}/{len}"));
                }
                folded = fold;
                chained = chain;
                (Kind::Shift, text)
            }
            Event::Reduce { rule } => match dispatch.get(index).copied().flatten() {
                Some(Dispatch::Fold(action)) => {
                    track.folds += 1;
                    folded = Some(rule);
                    (Kind::Fold, format!("{action} · {}", production(rule)))
                }
                other => {
                    track.reductions += 1;
                    reduced = (mode != Mode::Paths).then_some(rule);
                    let mut detail = production(rule);
                    if let Some(Dispatch::Reduce(reason)) = other {
                        detail.push_str(&format!(" · {reason}"));
                    }
                    (Kind::Reduce, detail)
                }
            },
            Event::Prune {
                action,
                blocked_at: index,
            } => {
                *track.pruned.get_or_insert(0) += 1;
                blocked_at = Some(index);
                let skipped = match action {
                    Action::Reduce { id } => format!("Reduce {}", production(id)),
                    Action::Shift { target, .. } => format!("Shift to {target}"),
                };
                let token = tokens.get(index).map_or("EOF", String::as_str);
                (
                    Kind::Prune,
                    format!("{skipped} · blocked by {token} at token {index}"),
                )
            }
            Event::Fork { actions, .. } => (Kind::Fork, format!("{} choices", actions.len())),
            Event::Restore { fork, choice } => {
                track.restores += 1;
                (
                    Kind::Restore,
                    format!("Step {} · Choice {}", fork + 1, choice + 1),
                )
            }
            Event::Accept => {
                track.accepted += 1;
                (Kind::Accept, "EOF".into())
            }
            Event::Reject => (
                Kind::Reject,
                tokens
                    .get(step.pos)
                    .cloned()
                    .unwrap_or_else(|| "EOF".into()),
            ),
        };
        track.steps.push(Operation {
            kind,
            blocked_at,
            rule: reduced,
            detail,
            pos: step.pos,
            state: step.state,
            branch: step.branch,
            checkpoints: step.checkpoints,
            stack: step.stack,
            fold: folded,
            chain: chained,
        });
    }
    track
}

// Prefer shifts at the same input index, even if a chain or a fold changes
// the action label. Other landmarks must agree on kind and input position.
// Restrict reductions to identical printed productions. A repeated index
// during backtracking is a new occurrence, never a backwards timeline jump.
fn weight(a: &Operation, b: &Operation) -> u32 {
    if a.pos != b.pos || a.kind != b.kind {
        return 0;
    }
    match a.kind {
        // Prioritize one matched shift over all other event matches.
        Kind::Shift => super::timeline::MAX_STEPS as u32 + 1,
        Kind::Reduce | Kind::Fold | Kind::Prune if a.detail != b.detail => 0,
        _ => 1,
    }
}

fn align(a: &[Operation], b: &[Operation]) -> Vec<[usize; 2]> {
    // Bounded by the trace limit (2048 steps per side, 4 MiB of decisions).
    // A rolling pair of rows suffices for scores. Keep one decision per
    // cell so a tie follows the same path on native and WASM.
    let mut next = vec![0u32; b.len() + 1];
    let mut row = next.clone();
    let mut moves = vec![0u8; a.len() * b.len()];
    for i in (1..a.len()).rev() {
        for j in (1..b.len()).rev() {
            let pair = weight(&a[i], &b[j]);
            let both = next[j + 1] + pair;
            let (score, advance) = if pair > 0 && both >= next[j].max(row[j + 1]) {
                (both, 3)
            } else if next[j] >= row[j + 1] {
                (next[j], 1)
            } else {
                (row[j + 1], 2)
            };
            row[j] = score;
            moves[i * b.len() + j] = advance;
        }
        std::mem::swap(&mut next, &mut row);
    }
    let mut frames = vec![[0, 0]];
    let (mut i, mut j) = (1, 1);
    while i < a.len() || j < b.len() {
        let advance = if i == a.len() {
            2
        } else if j == b.len() {
            1
        } else {
            moves[i * b.len() + j]
        };
        i += usize::from(advance & 1 != 0);
        j += usize::from(advance & 2 != 0);
        frames.push([i - 1, j - 1]);
    }
    frames
}

impl Project {
    pub fn replay(
        source: &str,
        input: &str,
        start: Option<&str>,
        level: &str,
        mode: Mode,
    ) -> Result<Replay, String> {
        let opt = super::optimization::target(level)?;
        let args = arguments(source)?;
        let project = Self::build_table(args.clone(), Optimization::None)?;
        let planning = (mode != Mode::Paths).then(|| Planning {
            mode,
            window: if mode.previews() && !project.grammar.error_used {
                WINDOW
            } else {
                0
            },
            merges: !args.merges.is_empty(),
        });
        let baseline = project
            .walk(input, start, Some(mode))
            .map_err(|e| format!("none · {e}"))?;
        let start = baseline.start.clone();
        let tokens = baseline
            .chars
            .iter()
            .map(|s| {
                if baseline.mode == "char" {
                    format!("{:?}", s.chars().next().unwrap())
                } else {
                    s.clone()
                }
            })
            .collect::<Vec<_>>();
        let before = track(&project.grammar, baseline, "none", &tokens, mode);
        drop(project);
        let project = Self::build_table(args, opt)?;
        let optimized = project
            .walk(input, Some(&start), Some(mode))
            .map_err(|e| format!("{level} · {e}"))?;
        let after = track(&project.grammar, optimized, level, &tokens, mode);
        let frames = align(&before.steps, &after.steps);
        let stops = frames
            .windows(2)
            .enumerate()
            .filter_map(|(i, w)| {
                let stop = [&before, &after].iter().enumerate().any(|(col, t)| {
                    w[0][col] != w[1][col]
                        && matches!(
                            t.steps[w[1][col]].kind,
                            Kind::Shift | Kind::Restore | Kind::Accept | Kind::Reject
                        )
                });
                stop.then_some(i + 1)
            })
            .collect();
        Ok(Replay {
            planning,
            start,
            tokens,
            before,
            after,
            frames,
            stops,
        })
    }
}
