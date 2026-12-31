//! Syntax-only counterpart of dfs::prepare_step and dfs::prune_conflict.
//! Plan the current token before committing any reduction. Only a fresh
//! batch token can also use a suffix, at its first live fork.

use super::{Action, Cursor, Event, Grammar, MAX_STACK, MAX_STEPS, Term, Trace, actions, goto};

pub(crate) const WINDOW: usize = 8;

#[derive(Default)]
pub(super) struct Preview {
    // Input already attempted, including a failed token. Restored branches
    // read it from the runtime's buffer, which carries no future preview.
    frontier: usize,
    fresh: bool,
}

type Destination = (usize, usize); // state, offset within a compressed chain

pub(super) fn chain_step(
    g: &Grammar,
    (state, offset): Destination,
    term: Term,
) -> Option<Destination> {
    let chain = g.states[state].chain.as_ref()?;
    if chain.steps.get(offset)?.0 != term {
        None
    } else if offset + 1 == chain.steps.len() {
        Some((chain.target, 0))
    } else {
        Some((state, offset + 1))
    }
}

enum Plan {
    Dead,
    Shift(Destination),
    Fork,
}

// Count reachable shifts only up to two. Even if two paths end in the
// same state, a nested fork is a boundary for suffix speculation.
fn plan(
    g: &Grammar,
    states: &[usize],
    action: Action,
    term: Term,
    budget: &mut usize,
) -> Result<Plan, String> {
    const LIMIT: &str = "Replay planning limit reached. Try a shorter input or simpler grammar.";
    let mut todo = vec![(states.to_vec(), action)];
    let mut found = None;
    while let Some((mut stack, action)) = todo.pop() {
        *budget = budget.checked_sub(1).ok_or(LIMIT)?;
        let dest = match action {
            Action::Shift { target, .. } => (target, 0),
            Action::Reduce { id } => {
                let rule = &g.builder.rules[id].rule;
                let keep = stack
                    .len()
                    .checked_sub(rule.rhs.len())
                    .ok_or("Invalid reduction width.")?;
                stack.truncate(keep);
                let base = *stack.last().ok_or("Invalid reduction width.")?;
                let state = goto(g, base, rule.lhs)?;
                if let Some(dest) = chain_step(g, (state, 0), term) {
                    dest
                } else {
                    if keep > MAX_STACK {
                        return Err(LIMIT.into());
                    }
                    stack.push(state);
                    for next in actions(g, state, term) {
                        if todo.len() >= MAX_STEPS {
                            return Err(LIMIT.into());
                        }
                        todo.push((stack.clone(), next));
                    }
                    continue;
                }
            }
        };
        if found.replace(dest).is_some() {
            return Ok(Plan::Fork);
        }
    }
    Ok(found.map_or(Plan::Dead, Plan::Shift))
}

// Like dfs::viable, only a missing transition proves failure. A reduction,
// fold, conflict or the end of the supplied chunk is inconclusive. We do
// not simulate merge-specific reductions or append an implicit EOF.
fn blocked(g: &Grammar, mut dest: Destination, tokens: &[usize], pos: usize) -> Option<usize> {
    for (index, &class) in tokens.iter().enumerate().skip(pos + 1).take(WINDOW) {
        let term = Term::Terminal(class);
        dest = match actions(g, dest.0, term).as_slice() {
            [Action::Shift { target, fold: None }] => (*target, 0),
            [] => match chain_step(g, dest, term) {
                Some(next) => next,
                None => return Some(index),
            },
            _ => return None,
        };
    }
    None
}

impl Preview {
    pub(super) fn begin(&mut self, pos: usize) {
        if pos == self.frontier {
            self.frontier += 1;
            self.fresh = true;
        }
    }

    pub(super) fn restore(&mut self) {
        self.fresh = false;
    }

    pub(super) fn filter(
        &mut self,
        trace: &Trace,
        c: &mut Cursor,
        g: &Grammar,
        tokens: &[usize],
        choices: &mut Vec<Action>,
    ) -> Result<Vec<Event>, String> {
        let term = tokens.get(c.pos).copied().map_or(Term::Eof, Term::Terminal);
        let states = std::iter::once(c.initial)
            .chain(c.stack.iter().map(|&n| trace.nodes[n].state))
            .collect::<Vec<_>>();
        let mut live = Vec::new();
        let mut skipped = Vec::new();
        for action in choices.drain(..) {
            match plan(g, &states, action, term, &mut c.budget)? {
                Plan::Dead => skipped.push(Event::Prune {
                    action,
                    blocked_at: c.pos,
                }),
                plan => live.push((action, plan)),
            }
        }
        if live.len() > 1
            && std::mem::take(&mut self.fresh)
            && !g.error_used
            && c.pos + 1 < tokens.len()
        {
            let mut cuts = Vec::new();
            for &(action, ref plan) in &live {
                if let Plan::Shift(dest) = plan
                    && let Some(blocked_at) = blocked(g, *dest, tokens, c.pos)
                {
                    cuts.push(Event::Prune { action, blocked_at });
                } else {
                    choices.push(action);
                }
            }
            // If all paths fail *later*, retain the plan for ordinary error
            // reporting. Never bring back paths that failed the current token.
            if !choices.is_empty() {
                skipped.extend(cuts);
                return Ok(skipped);
            }
        }
        choices.extend(live.into_iter().map(|(a, _)| a));
        Ok(skipped)
    }
}
