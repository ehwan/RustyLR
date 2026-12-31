//! A session publishes its grammar and input once. A suffix selects a
//! verified position in that immutable session, even from a nested replay.
//! Keep the fields in sync with stepKey and frameKey in playground/links.js.
use crate::playground::{
    Event, Trace,
    replay::{Mode, Replay},
};
use std::fmt::Write;

pub fn step(trace: &Trace, at: usize, context: bool) -> String {
    let step = &trace.steps[at];
    let view = if context { "context" } else { "step" };
    let event = match step.event {
        Event::Decision { .. } | Event::Candidate { .. } | Event::Recovery { .. } => {
            unreachable!("only browser recovery traces contain recovery events")
        }
        Event::Start => "start",
        Event::Shift { .. } => "shift",
        Event::Reduce { .. } => "reduce",
        Event::Fork { .. } => "fork",
        Event::Restore { .. } => "restore",
        Event::Reject => "reject",
        Event::Accept => "accept",
        Event::Prune { .. } => "prune",
    };
    let mut suffix = format!(
        "{view}/{}/{event}.{}.{}.{}",
        at + 1,
        step.pos,
        step.state,
        step.branch
    );
    if let Event::Reduce { rule } = step.event {
        write!(suffix, ".r{rule}").unwrap();
    }
    for choice in &trace.branches[step.branch].path {
        write!(suffix, ".{}-{}", choice.fork, choice.choice).unwrap();
    }
    suffix
}

pub fn frame(data: &Replay, at: usize) -> String {
    let mode = match data.planning.as_ref().map(|p| p.mode).unwrap_or_default() {
        Mode::Paths => "paths",
        Mode::Incremental => "incremental",
        Mode::Batch => "batch",
        Mode::First => "first",
    };
    let mut suffix = format!("replay/{}/{mode}/{}", data.after.level, at + 1);
    for (side, track) in [&data.before, &data.after].into_iter().enumerate() {
        let i = data.frames[at][side];
        let op = &track.steps[i];
        let held = at > 0 && data.frames[at - 1][side] == i;
        // Reserve zero for absent optional indices. A Fold and a folded
        // Shift both have a fold ID, even if their source state is the same.
        write!(
            suffix,
            "{}{i}.{:?}.{}.{}.{}.{}.{}.{}.{}.{}",
            if side == 0 { '/' } else { '-' },
            op.kind,
            op.pos,
            op.state,
            op.branch,
            op.checkpoints,
            op.rule.map_or(0, |n| n + 1),
            op.fold.map_or(0, |n| n + 1),
            op.blocked_at.map_or(0, |n| n + 1),
            u8::from(held)
        )
        .unwrap();
    }
    suffix
}
