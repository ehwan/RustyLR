//! Test-only observations for the Lean recovery verifier. Read the actual
//! storage order. Exercise destructive operations only on independent copies.

use super::*;
use core::ops::Range;

pub type Frames = (Vec<usize>, u16);
pub type Gate = (usize, Vec<Frames>);
pub type Route = (Vec<usize>, (usize, u16));

pub struct Step {
    pub at: usize,
    pub before: Vec<Saved>,
    pub resumed: Resumed,
    pub after: Vec<Saved>,
}

#[derive(Default)]
pub struct Log {
    pub gates: Vec<Gate>,
    pub steps: Option<Vec<Step>>,
}

std::thread_local! {
    static LOG: RefCell<Option<Log>> = const { RefCell::new(None) };
}

// Scope observations to this thread and restore any outer recording.
pub fn record<T>(steps: bool, run: impl FnOnce() -> T) -> (T, Log) {
    struct Scope(Option<Log>);
    impl Drop for Scope {
        fn drop(&mut self) {
            LOG.set(self.0.take());
        }
    }
    let _scope = Scope(LOG.replace(Some(Log {
        steps: steps.then(Vec::new),
        ..Log::default()
    })));
    let result = run();
    (result, LOG.take().unwrap())
}

// This log is only for the deterministic, recovery-free bootstrap run.
// It would not describe a final path across a rollback or a merge.
std::thread_local! {
    static MOVES: RefCell<Option<Vec<usize>>> = const { RefCell::new(None) };
}

pub fn record_moves<T>(run: impl FnOnce() -> T) -> (T, Vec<usize>) {
    struct Scope(Option<Vec<usize>>);
    impl Drop for Scope {
        fn drop(&mut self) {
            MOVES.set(self.0.take());
        }
    }
    let _scope = Scope(MOVES.replace(Some(Vec::new())));
    let result = run();
    (result, MOVES.take().unwrap())
}

// A successful feed shifts exactly once in strict mode. The caller
// reports that boundary, including the virtual start and EOF.
pub fn shifted() {
    MOVES.with_borrow_mut(|log| {
        if let Some(moves) = log {
            moves.push(0);
        }
    });
}

pub(super) fn reduced(rule: usize) {
    MOVES.with_borrow_mut(|log| {
        if let Some(moves) = log {
            moves.push(rule + 1);
        }
    });
}

pub(super) fn entered(gate: impl FnOnce() -> Gate) {
    LOG.with_borrow_mut(|log| {
        if let Some(log) = log {
            log.gates.push(gate());
        }
    });
}

pub struct Segment {
    pub id: usize,
    pub states: Vec<usize>,
    pub offset: u16,
    pub pins: usize,
}

/// A covered span can have width zero. The generic observer retains this
/// distinction even when the location type cannot supply numeric bounds.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Covered {
    pub bounds: Option<(usize, usize)>,
}

pub struct Saved {
    pub path: Vec<Segment>,
    pub index: usize,
    pub kind: &'static str,
    pub rules: Vec<usize>,
    pub shift: Option<(usize, bool)>,
    pub span: Option<Covered>,
}

pub struct Resumed {
    pub node: usize,
    pub index: usize,
    pub kind: &'static str,
    pub rule: Option<usize>,
    pub shift: Option<(usize, bool)>,
    pub span: Option<Covered>,
    pub last: bool,
    pub pins: usize,
    pub depth: usize,
}

pub struct Cut {
    pub node: usize,
    pub keep: usize,
    pub popped: usize,
    pub routes: Vec<Route>,
    pub after: Vec<Segment>,
    pub saved: Vec<Vec<Segment>>,
}

pub struct Snapshot {
    pub active: Vec<Segment>,
    pub saved: Vec<Saved>,
    pub start: usize,
    pub next: usize,
    pub buffer: Vec<usize>,
    pub resumed: Vec<Resumed>,
    pub alternatives: Vec<Frames>,
    pub cut: Option<Cut>,
}

fn coverage<L>(
    span: &RecoverySpan<L>,
    measure: impl Fn(&L) -> Option<(usize, usize)>,
) -> Option<Covered> {
    match span {
        RecoverySpan::Covered(loc) => Some(Covered {
            bounds: measure(loc),
        }),
        RecoverySpan::Insertion => None,
    }
}

fn bounds(loc: &Range<usize>) -> Option<(usize, usize)> {
    Some((loc.start, loc.end))
}

fn target<I: Index>(shift: ShiftTarget<I>) -> (usize, bool) {
    (shift.state.into_usize(), shift.push)
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = I>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    I: Index,
    const N: usize,
    const F: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, I, N, F, Store>
{
    fn segments(&self, mut id: NodeId) -> Vec<Segment> {
        let mut path = Vec::new();
        loop {
            let node = self.pool.node(id);
            assert!(node.alive && path.iter().all(|s: &Segment| s.id != id.index()));
            path.push(Segment {
                id: id.index(),
                states: node
                    .state_stack
                    .iter()
                    .copied()
                    .map(Index::into_usize)
                    .collect(),
                offset: node.sub_offset,
                pins: node.checkpoint_refs,
            });
            let Some(parent) = node.parent else {
                return path;
            };
            id = parent;
        }
    }

    fn saved_paths(
        &self,
        measure: impl Fn(&Data::Location) -> Option<(usize, usize)>,
    ) -> Vec<Saved> {
        let mut saved = Vec::new();
        for cp in &self.checkpoints {
            let (kind, rules, shift, span) = match &cp.kind {
                CheckpointKind::PanicRecovery => ("panic", Vec::new(), None, None),
                CheckpointKind::PendingActions {
                    remaining_reduces,
                    pending_shift,
                } => (
                    "ordinary",
                    remaining_reduces.to_vec(),
                    pending_shift.map(target),
                    None,
                ),
                CheckpointKind::PendingErrorActions {
                    remaining_reduces,
                    pending_shift,
                    error_location,
                } => (
                    "error",
                    remaining_reduces.to_vec(),
                    pending_shift.map(target),
                    coverage(error_location, &measure),
                ),
            };
            saved.push(Saved {
                path: self.segments(cp.node),
                index: cp.input_index,
                kind,
                rules,
                shift,
                span,
            });
        }
        saved
    }

    fn observation(
        &self,
        index: usize,
        plan: &ResumePlan<I, Data::Location>,
        measure: impl Fn(&Data::Location) -> Option<(usize, usize)>,
    ) -> Resumed {
        let (kind, branch, entry, span) = match plan {
            ResumePlan::Action { branch, entry } => ("ordinary", branch, Some(entry), None),
            ResumePlan::ErrorAction {
                branch,
                entry,
                error_location,
            } => (
                "error",
                branch,
                Some(entry),
                coverage(error_location, measure),
            ),
            ResumePlan::PanicRecovery(branch) => ("panic", branch, None, None),
        };
        let (rule, shift, last) = match entry {
            None => (None, None, true),
            Some(StepEntry::Reduce {
                rule_index,
                can_reuse_node,
                next_plan: None,
            }) => (Some(*rule_index), None, *can_reuse_node),
            Some(StepEntry::ResumeShift(s, 0, FoldAction::None)) => (None, Some(target(*s)), true),
            _ => panic!("unexpected checkpoint entry"),
        };
        Resumed {
            node: branch.node.index(),
            index,
            kind,
            rule,
            shift,
            span,
            last,
            pins: self.pool.node(branch.node).checkpoint_refs,
            depth: self.checkpoints.len(),
        }
    }

    // The generic driver can expose control and pins for any location
    // type. Only the Range fixtures below export actual span endpoints.
    pub(super) fn before_resume(&self, i: usize) -> Option<(usize, Vec<Saved>)> {
        LOG.with_borrow(|log| {
            log.as_ref()?.steps.as_ref()?;
            Some((self.checkpoints[i].input_index, self.saved_paths(|_| None)))
        })
    }

    pub(super) fn after_resume(
        &self,
        (index, before): (usize, Vec<Saved>),
        plan: &ResumePlan<I, Data::Location>,
    ) {
        let step = Step {
            at: self.next_input_index,
            before,
            resumed: self.observation(index, plan, |_| None),
            after: self.saved_paths(|_| None),
        };
        LOG.with_borrow_mut(|log| log.as_mut().unwrap().steps.as_mut().unwrap().push(step));
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = I>,
    Data: SemanticValue<Location = Range<usize>> + Clone,
    Start: StartExtractor<Data>,
    I: Index,
    const N: usize,
    const F: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, I, N, F, Store>
where
    P::Term: Clone,
{
    // Drain the saved actions without executing any of them. A real parse
    // can park new work above the remainder after each of these steps.
    fn resume_log(&self) -> AllocResult<Vec<Resumed>> {
        let mut copy = self.try_clone()?;
        let mut out = Vec::new();
        while let Some(cp) = copy.checkpoints.last() {
            let index = cp.input_index;
            let plan = copy.resume_checkpoint(copy.checkpoints.len() - 1)?;
            out.push(copy.observation(index, &plan, bounds));
            assert!(out.len() <= self.checkpoints.len() * (N + 1));
        }
        Ok(out)
    }

    // Keep repeated visits to a shared continuation. The order is determined
    // locally at each plan, not by the allocation order of the arena.
    fn routes(&self, id: usize, rules: &mut Vec<usize>, out: &mut Vec<Route>) {
        let plan = self.feed_plan_container.plans[id];
        let first = matches!(plan.shift_reduce_order, ShiftReduceOrder::ShiftFirst);
        let shift = plan
            .shift
            .map(|s| (s.state.into_usize(), plan.next_sub_offset));
        if first && let Some(q) = shift {
            out.push((rules.clone(), q));
        }
        let mut next = plan.first_reduction();
        while let Some(i) = next {
            let r = &self.feed_plan_container.reductions[i];
            next = r.next_sibling;
            rules.push(r.rule_index);
            self.routes(r.next_plan, rules, out);
            rules.pop();
        }
        if !first && let Some(q) = shift {
            out.push((rules.clone(), q));
        }
    }

    // Probe the nearest target even when the next real token would succeed.
    // A successful probe must leave every parked path intact after unwinding.
    fn cut_log(&self, start: NodeId) -> AllocResult<Option<Cut>> {
        let mut copy = self.try_clone()?;
        let Some((node, keep, popped, plan)) = copy.find_panic_unwind_target(start)? else {
            return Ok(None);
        };
        let mut routes = Vec::new();
        copy.routes(plan, &mut Vec::new(), &mut routes);
        let after = copy.unwind_node_preserving_shared(start, node, keep)?;
        copy.active = Some(ActiveBranch { node: after });
        copy.try_debug_check()?;
        Ok(Some(Cut {
            node: node.index(),
            keep,
            popped,
            routes,
            after: copy.segments(after),
            saved: copy
                .checkpoints
                .iter()
                .map(|cp| copy.segments(cp.node))
                .collect(),
        }))
    }

    /// Capture a boundary with an active branch before the next terminal or EOF.
    #[doc(hidden)]
    pub fn verification_snapshot(&self) -> AllocResult<Snapshot> {
        self.try_debug_check()?;
        let active = self.active.as_ref().expect("live token boundary").node;
        let saved = self.saved_paths(bounds);
        // Unlike resume_log this executes the fixture's pure actions and
        // the actual buffered replay, including work created while replaying.
        let mut alternatives = Vec::new();
        if !saved.is_empty() {
            let mut copy = self.try_clone()?;
            while copy.try_discard_branch()? {
                copy.try_debug_check()?;
                let Some(branch) = &copy.active else { break };
                alternatives.push((
                    copy.state_stack().collect(),
                    copy.pool.sub_offset(branch.node),
                ));
            }
        }
        Ok(Snapshot {
            active: self.segments(active),
            saved,
            start: self.buffer_start_index,
            next: self.next_input_index,
            buffer: (0..self.input_buffer.len())
                .map(|i| self.input_buffer[i].class.to_usize())
                .collect(),
            resumed: self.resume_log()?,
            alternatives,
            cut: self.cut_log(active)?,
        })
    }
}
