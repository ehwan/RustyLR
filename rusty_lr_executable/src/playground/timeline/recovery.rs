//! Panic recovery events for the main parse tree. Only syntax is available in the Playground.
//! Keep the pre-token stack immutable until a viable error plan is known.

use super::{Cursor, Event, Grammar, Node, Term, Trace, viable};
use serde::Serialize;

#[derive(Serialize)]
#[serde(rename_all = "lowercase")]
pub enum Phase {
    Hold,
    Past,
    Detect,
    Unwind,
    Insert,
    Retry,
    Absorb,
    Missing,
    Deferred,
}

impl Phase {
    pub(super) fn event(self) -> Event {
        Event::Recovery {
            phase: self,
            discarded: Vec::new(),
        }
    }
}

impl Trace {
    fn states(&self, c: &Cursor) -> Vec<usize> {
        std::iter::once(c.initial)
            .chain(c.stack.iter().map(|&id| self.nodes[id].state))
            .collect()
    }

    fn error_node(&mut self, c: &mut Cursor, from: usize, state: usize) {
        c.stack.push(self.nodes.len());
        self.nodes.push(Node {
            label: "error".into(),
            from,
            to: c.pos,
            state,
            step: self.steps.len(),
            children: None,
            depth: 0,
        });
    }

    // Try a pre-token stack only after every normal continuation was
    // exhausted. A parked candidate can be older than the current input.
    pub(super) fn unwind(
        &mut self,
        c: &mut Cursor,
        g: &Grammar,
        empty: Option<Term>,
    ) -> Result<Option<usize>, String> {
        let mut states = self.states(c);
        while !viable(g, &states, Term::Error, &mut c.budget)? {
            if states.len() == 1 {
                self.record(c, g, empty, Phase::Missing.event())?;
                return Ok(None);
            }
            states.pop();
        }
        let discarded = c.stack.split_off(states.len() - 1);
        let from = discarded.first().map_or(c.pos, |&id| self.nodes[id].from);
        self.record(
            c,
            g,
            empty,
            Event::Recovery {
                phase: Phase::Unwind,
                discarded,
            },
        )?;
        Ok(Some(from))
    }

    pub(super) fn retry(
        &mut self,
        c: &mut Cursor,
        g: &Grammar,
        empty: Option<Term>,
        term: Term,
        from: usize,
        target: usize,
    ) -> Result<(), String> {
        self.error_node(c, from, target);
        self.record(c, g, empty, Phase::Insert.event())?;
        self.record(c, g, empty, Phase::Retry.event())?;
        // A successful retry goes through the ordinary loop. Otherwise only
        // absorption advances the cursor. Keep the old node for rewind.
        if !viable(g, &self.states(c), term, &mut c.budget)? {
            c.stack.pop();
            c.pos += 1;
            self.error_node(c, from, target);
            self.record(c, g, empty, Phase::Absorb.event())?;
        }
        Ok(())
    }

    // Each group starts with an empty checkpoint stack. Its tail is older
    // than every ordinary or synthetic choice opened while trying a member.
    // The source step is an identity, even for equal stacks and locations.
    pub(super) fn next_candidate(
        &mut self,
        c: &mut Cursor,
        g: &Grammar,
        empty: Option<Term>,
        waiting: &mut Vec<usize>,
    ) -> Result<(), String> {
        debug_assert!(c.pending.is_empty());
        let (decision, rank, source) = if let Some((decision, rank)) = c.parked.pop() {
            let Event::Decision { sources } = &self.steps[decision].event else {
                unreachable!()
            };
            (decision, rank, sources[rank])
        } else {
            let decision = self.steps.len();
            c.parked
                .extend((1..waiting.len()).rev().map(|rank| (decision, rank)));
            (decision, 0, waiting[0])
        };
        let saved = &self.steps[source];
        c.stack.clone_from(&saved.stack);
        c.pos = saved.pos;
        c.path.clone_from(&self.branches[saved.branch].path);
        if rank == 0 {
            self.record(
                c,
                g,
                empty,
                Event::Decision {
                    sources: std::mem::take(waiting),
                },
            )?;
        }
        self.record(
            c,
            g,
            empty,
            Event::Candidate {
                decision,
                rank,
                source,
            },
        )?;
        Ok(())
    }
}
