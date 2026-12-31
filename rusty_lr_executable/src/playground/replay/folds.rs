//! A planned list fold and its ordinary reduction have the same LR stack
//! effect. Classify the recorded steps after the walk so the distinction
//! cannot change which input or branches are consumed.

use super::{Event, Mode, Trace};
use crate::playground::timeline::Step;
use rusty_lr_core::parser::table::FoldAction;
use rusty_lr_parser::grammar::Grammar;

#[derive(Clone, Copy)]
pub(super) enum Dispatch {
    Reduce(&'static str),
    Fold(&'static str),
}

fn base(trace: &Trace, step: &Step) -> usize {
    // A completed reduction leaves the goto above the surviving prefix.
    step.stack
        .iter()
        .rev()
        .nth(1)
        .map_or(trace.steps[0].state, |&id| trace.nodes[id].state)
}

fn pushes(g: &Grammar, trace: &Trace, step: &Step) -> bool {
    let Event::Reduce { rule } = step.event else {
        return false;
    };
    let lhs = g.builder.rules[rule].rule.lhs;
    let row = &g.states[base(trace, step)].shift_goto_map_nonterm;
    row.binary_search_by_key(&lhs, |x| x.0)
        .is_ok_and(|i| row[i].1.push)
}

// Match the no-tree runtime's short_eof (accept only) and deep_eof
// (also accept_all). Both dispatch ordinary reductions. A plan that
// does not fit either fixed buffer goes through prepare_step instead.
fn direct_eof(g: &Grammar, trace: &Trace, mode: Mode) -> bool {
    let Some((end, steps)) = trace.steps.split_last() else {
        return false;
    };
    if !matches!(end.event, Event::Accept) {
        return false;
    }
    let Some(start) = steps
        .iter()
        .rposition(|s| !matches!(s.event, Event::Reduce { .. }))
    else {
        return false;
    };
    let suffix = &steps[start + 1..];
    // The runtime stack also contains the virtual start.
    if steps[start].stack.len() + 1 < 32 {
        return mode == Mode::First && suffix.len() <= 12;
    }
    let mut runs = 0;
    let mut repeat = None;
    for step in suffix {
        let Event::Reduce { rule } = step.event else {
            return false;
        };
        let width = g.builder.rules[rule].rule.rhs.len();
        if width == 0 {
            return false;
        }
        // A non-unit self-loop can repeat only on an identical predecessor.
        let key = (rule, base(trace, step));
        if width == 1 || repeat != Some(key) {
            runs += 1;
        }
        repeat = Some(key);
    }
    runs <= 8
}

pub(super) fn classify(g: &Grammar, trace: &Trace, mode: Mode) -> Vec<Option<Dispatch>> {
    if mode == Mode::Paths || !g.optimize {
        return Vec::new();
    }
    let plan = g.list_fold_plan();
    if plan.rules.iter().all(|&f| f == FoldAction::None) {
        return Vec::new();
    }
    // With a deterministic stack and no recovery there is one exclusive
    // root. Otherwise a syntax stack alone cannot establish ownership.
    let uncertain = plan.has_conflicts || plan.has_merges || g.error_used;
    let eof_direct =
        !uncertain && plan.direct && plan.default_location && direct_eof(g, trace, mode);
    let mut result = vec![None; trace.steps.len()];
    for (i, pair) in trace.steps.windows(2).enumerate() {
        let [item, step] = pair else { unreachable!() };
        let Event::Reduce { rule } = step.event else {
            continue;
        };
        let fold = plan.rules[rule];
        if fold == FoldAction::None {
            continue;
        }
        let at_eof = step.pos == trace.chars.len();
        result[i + 1] = Some(if uncertain {
            Dispatch::Reduce("fold unknown")
        } else if at_eof && eof_direct {
            Dispatch::Reduce("direct EOF")
        } else if !at_eof && plan.direct {
            Dispatch::Reduce("direct input")
        } else if !matches!(item.event, Event::Reduce { .. }) || item.pos != step.pos {
            Dispatch::Reduce("no preceding item reduction")
        } else if matches!(
            fold,
            FoldAction::Init { .. } | FoldAction::AppendLoop { .. }
        ) && !(pushes(g, trace, item) && pushes(g, trace, step))
        {
            Dispatch::Reduce("value discarded")
        } else if let FoldAction::AppendLoop { pop_extra, .. }
        | FoldAction::AppendEmptyLoop { pop_extra, .. } = fold
        {
            // try_fold_list keeps the old list state and discards the
            // optional separator along with the just-reduced item.
            let width = 2 + usize::from(pop_extra);
            if item.stack.len() >= width
                && trace.nodes[item.stack[item.stack.len() - width]].state == step.state
            {
                Dispatch::Fold("Append")
            } else {
                Dispatch::Reduce("list state changed")
            }
        } else {
            Dispatch::Fold("Init")
        });
    }
    result
}
