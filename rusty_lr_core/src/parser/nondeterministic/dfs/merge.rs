//! Exhaustive local joins for the DFS parser.
//!
//! A live stack slot represents a unique prefix (including the input position
//! where it ended). The slot below the new symbol therefore identifies both
//! its start and its continuation. Recompute that slot after each replay:
//! splitting a shared node can move it into a newly allocated parent.
use super::*;

#[derive(Clone, Copy)]
enum Action<I> {
    Reduce(usize, Option<usize>),
    Shift(ShiftTarget<I>, u16, FoldAction),
    Absorb,
}

// Keep the common forced action inline instead of allocating an option
// vector and cloning that allocation into every replay step.
#[derive(Clone)]
enum Choices<I> {
    One(Action<I>),
    Many(Vec<Action<I>>),
}

impl<I> std::ops::Deref for Choices<I> {
    type Target = [Action<I>];
    fn deref(&self) -> &Self::Target {
        match self {
            Self::One(a) => std::slice::from_ref(a),
            Self::Many(v) => v,
        }
    }
}

struct Step<I> {
    options: Choices<I>,
    selected: usize,
}

enum Cursor<I> {
    Pending(Choices<I>),
    Plan(usize),
    Fresh,
    Hit,
}

struct Replay<U, I, L> {
    branch: ActiveBranch<U>,
    pos: usize,
    error: Option<L>,
    // Number of higher priority checkpoints. All edits are to the right
    // of this gap, including those made by nested frames.
    gap: usize,
    route: VecDeque<Step<I>>,
}

struct Frame<U, I, L, N> {
    leader: Replay<U, I, L>,
    symbol: N,
    scan: usize,
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = I>,
    Data: SemanticValue + Clone,
    Start: StartExtractor<Data>,
    I: Index,
    const N: usize,
    const L: usize,
> Context<P, Data, Start, I, N, L>
where
    Data::Term: Clone,
    Data::UserData: Clone,
{
    fn options(plans: &FeedPlanContainer<P::NonTerm, I>, id: usize) -> Choices<I> {
        let plan = plans.plans[id];
        if let Some(r) = plan.first_reduction() {
            let red = plans.reductions[r];
            if red.next_sibling.is_none() && plan.shift.is_none() {
                return Choices::One(Action::Reduce(red.rule_index, Some(red.next_plan)));
            }
        } else if let Some(target) = plan.shift {
            return Choices::One(Action::Shift(target, plan.next_sub_offset, plan.fold()));
        }
        let mut options = Vec::new();
        let mut cursor = plan.first_reduction();
        while let Some(i) = cursor {
            let red = plans.reductions[i];
            options.push(Action::Reduce(red.rule_index, Some(red.next_plan)));
            cursor = red.next_sibling;
        }
        if let Some(target) = plan.shift {
            let shift = Action::Shift(target, plan.next_sub_offset, plan.fold());
            match plan.shift_reduce_order {
                ShiftReduceOrder::ShiftFirst => options.insert(0, shift),
                ShiftReduceOrder::ReduceFirst => options.push(shift),
            }
        }
        Choices::Many(options)
    }

    // Save a contiguous run of choices under one pin. A leading shift
    // requires a separate entry because ordinary checkpoints shift last.
    fn park_choices(
        &mut self,
        branch: &ActiveBranch<Data::UserData>,
        pos: usize,
        error: Option<&Data::Location>,
        mut gap: usize,
        mut choices: &[Action<I>],
    ) -> usize {
        while !choices.is_empty() {
            let mut remaining_reduces = ArrayVec::new();
            let mut pending_shift = None;
            while let Some((&first, rest)) = choices.split_first() {
                choices = rest;
                match first {
                    Action::Reduce(rule, _) => remaining_reduces.push(rule),
                    Action::Shift(shift, offset, fold) => {
                        // Chain and fold shifts are forced. A parked shift
                        // competes with reductions or shifts synthetic ERROR,
                        // which cannot participate in either optimization.
                        assert_eq!((offset, fold), (0, FoldAction::None));
                        pending_shift = Some(shift);
                        break;
                    }
                    Action::Absorb => unreachable!(),
                }
            }
            remaining_reduces.reverse();
            let kind = match error {
                Some(loc) => CheckpointKind::PendingErrorActions {
                    remaining_reduces,
                    pending_shift,
                    error_location: loc.clone(),
                },
                None => CheckpointKind::PendingActions {
                    remaining_reduces,
                    pending_shift,
                },
            };
            self.pool.pin_node(branch.node);
            self.checkpoints.insert(
                self.checkpoints.len() - gap,
                Checkpoint {
                    node: branch.node,
                    userdata: branch.userdata.clone(),
                    input_index: pos,
                    kind,
                },
            );
            gap += 1;
        }
        gap
    }

    // Only reached after normal paths are exhausted. Expose the next
    // recovery choices to the probe without executing their user actions.
    pub(super) fn park_recovery(&mut self, mut branch: ActiveBranch<Data::UserData>, pos: usize) {
        let Some((target, len, popped, id)) = self.find_panic_unwind_target(branch.node) else {
            self.pool.release_node_recursive(branch.node);
            return;
        };
        let loc = Data::Location::new(self.pool.location_iter(branch.node), popped);
        branch.node = self.unwind_node_preserving_shared(branch.node, target, len);
        let choices = Self::options(&self.feed_plan_container, id);
        self.park_choices(&branch, pos, Some(&loc), 0, &choices);
    }

    // A freshly reduced leader owns its top slot exclusively. If its
    // predecessor is in that same segment, no checkpoint can contain it.
    // A direct parent can be shared only through a pin or another child.
    fn shared_merge_prefix(&self, leader: NodeId) -> Option<(NodeId, usize)> {
        let top = self.pool.node(leader);
        debug_assert!(top.is_exclusive());
        let slot = self.pool.skip_last_n(leader, 1)?;
        if slot.0 == leader {
            return None;
        }
        let base = self.pool.node(slot.0);
        if top.parent == Some(slot.0) && base.checkpoint_refs == 0 && base.child_count == 1 {
            return None;
        }
        Some(slot)
    }

    // A successful probe is also the execution plan. Reuse every forced
    // continuation and record the siblings to preserve at each real fork.
    // Only the boolean search may deduplicate equal simulated configurations.
    fn route(
        &self,
        cp: &Checkpoint<Data::UserData, I, Data::Location, N>,
        frame: &Frame<Data::UserData, I, Data::Location, P::NonTerm>,
        (base, index): (NodeId, usize),
        end_class: P::TermClass,
        plans: &mut FeedPlanContainer<P::NonTerm, I>,
    ) -> Option<VecDeque<Step<I>>> {
        let end = frame.leader.pos;
        if cp.input_index > end {
            return None;
        }

        let mut above = 0;
        let mut node = cp.node;
        while node != base {
            let n = self.pool.node(node);
            above += n.len();
            node = n.parent?;
        }
        // The prefix slot was obtained from this same live segment.
        // sub_offset selects a chain transition, never a shorter stack.
        above += self.pool.node(node).len().checked_sub(index + 1)?;

        let error = matches!(cp.kind, CheckpointKind::PendingErrorActions { .. });
        let initial = match &cp.kind {
            CheckpointKind::FreshLookahead => Cursor::Fresh,
            CheckpointKind::PendingActions {
                remaining_reduces,
                pending_shift,
            }
            | CheckpointKind::PendingErrorActions {
                remaining_reduces,
                pending_shift,
                ..
            } => {
                // Pending shifts compete only before the end or during recovery.
                let choices = match (remaining_reduces.as_slice(), pending_shift) {
                    ([], Some(shift)) if error || cp.input_index < end => {
                        Choices::One(Action::Shift(*shift, 0, FoldAction::None))
                    }
                    ([], Some(_)) => return None,
                    ([only], None) => Choices::One(Action::Reduce(*only, None)),
                    _ => Choices::Many(
                        remaining_reduces
                            .iter()
                            .rev()
                            .map(|&rule| Action::Reduce(rule, None))
                            .chain(
                                pending_shift
                                    .iter()
                                    .map(|&t| Action::Shift(t, 0, FoldAction::None)),
                            )
                            .collect::<Vec<_>>(),
                    ),
                };
                // A direct first hit needs no simulated stack or DFS work list.
                if cp.input_index == end && error == frame.leader.error.is_some() {
                    if let Some(Action::Reduce(rule, _)) = choices.first() {
                        let info = self.tables.rule(*rule);
                        if above == info.len && info.lhs.to_usize() == frame.symbol.to_usize() {
                            return Some(VecDeque::from([Step {
                                options: choices,
                                selected: 0,
                            }]));
                        }
                    }
                }
                Cursor::Pending(choices)
            }
            CheckpointKind::PanicRecovery => unreachable!(),
        };
        let sim = SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, I>::node_subrange(&self.pool, cp.node),
            extra: vec![],
            sub_offset: self.pool.sub_offset(cp.node),
        };
        plans.clear_plans();
        let mut seen = FxHashSet::default();
        let mut forked = false;
        let mut scratch = Vec::new();
        // DFS always finishes the full subtree before visiting a sibling.
        // Store just the length of its common prefix, never a copy of the path.
        let mut path = VecDeque::new();
        let mut work = vec![(cp.input_index, sim, above, error, false, initial, 0, None)];
        while let Some((pos, mut stack, depth, error, retry, cursor, prefix, last)) = work.pop() {
            debug_assert!(prefix <= path.len());
            path.truncate(prefix);
            if let Some(step) = last {
                path.push_back(step);
            }
            let mut options = match cursor {
                Cursor::Hit => return Some(path),
                Cursor::Pending(options) => options,
                Cursor::Plan(id) => Self::options(plans, id),
                Cursor::Fresh => {
                    // A forced reduction follows a finite plan. Returning to
                    // Fresh consumes input or finishes one synthetic shift,
                    // so the same configuration cannot recur before a fork.
                    if forked && !seen.insert((pos, error, retry, stack.clone())) {
                        continue;
                    }
                    let class = if error {
                        P::TermClass::ERROR
                    } else if pos == end {
                        end_class
                    } else {
                        self.input_buffer[pos - self.buffer_start_index].class
                    };
                    scratch.clone_from(&stack.extra);
                    match plans.plan_feed_impl::<true, _, _>(
                        &self.pool,
                        self.tables,
                        &mut scratch,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    ) {
                        Some(id) => Self::options(plans, id),
                        None if retry && pos < end => Choices::One(Action::Absorb),
                        None => continue,
                    }
                }
            };
            forked |= options.len() > 1;
            for selected in (0..options.len()).rev() {
                let action = options[selected];
                let (next, delta, synthetic, after_error, cont) = match action {
                    Action::Reduce(rule, cont) => {
                        let info = self.tables.rule(rule);
                        if info.len > depth {
                            continue;
                        }
                        (pos, depth - info.len + 1, error, false, cont)
                    }
                    Action::Shift(_, _, fold) if error || pos < end => {
                        let width = fold.rule().map_or(0, |r| self.tables.rule(r as usize).len);
                        if width > depth + 1 {
                            continue;
                        }
                        (
                            pos + usize::from(!error),
                            depth + 1 - width + usize::from(width != 0),
                            false,
                            error,
                            None,
                        )
                    }
                    Action::Shift(..) => continue,
                    Action::Absorb => (pos + 1, depth, false, false, None),
                };
                let mut s = if selected == 0 {
                    SimStack {
                        node_range: stack.node_range,
                        extra: std::mem::take(&mut stack.extra),
                        sub_offset: stack.sub_offset,
                    }
                } else {
                    stack.clone()
                };
                // Siblings are queued in reverse priority. The last one
                // queued can take ownership of both the stack and the choices.
                let step = Step {
                    options: if selected == 0 {
                        std::mem::replace(&mut options, Choices::One(action))
                    } else {
                        options.clone()
                    },
                    selected,
                };
                match action {
                    Action::Reduce(rule, _) => {
                        let info = self.tables.rule(rule);
                        if pos == end
                            && depth == info.len
                            && error == frame.leader.error.is_some()
                            && info.lhs.to_usize() == frame.symbol.to_usize()
                        {
                            // Explore higher priority siblings first.
                            if selected == 0 {
                                path.push_back(step);
                                return Some(path);
                            }
                            work.push((
                                pos,
                                s,
                                depth,
                                error,
                                false,
                                Cursor::Hit,
                                path.len(),
                                Some(step),
                            ));
                            continue;
                        }
                        (s.node_range, _, _, _) = FeedPlanContainer::simulate_planned_reduction(
                            &self.pool,
                            self.tables,
                            &mut s.extra,
                            s.node_range,
                            rule,
                        );
                        s.sub_offset = 0;
                    }
                    Action::Shift(target, offset, fold) => {
                        if let Some(rule) = fold.rule() {
                            s.node_range = FeedPlanContainer::<P::NonTerm, I>::pop_simulated(
                                &self.pool,
                                &mut s.extra,
                                s.node_range,
                                self.tables.rule(rule as usize).len - 1,
                            );
                        }
                        s.extra.push(target.state);
                        s.sub_offset = offset;
                    }
                    Action::Absorb => {}
                }
                work.push((
                    next,
                    s,
                    delta,
                    synthetic,
                    after_error,
                    cont.map_or(Cursor::Fresh, Cursor::Plan),
                    path.len(),
                    Some(step),
                ));
            }
        }
        None
    }

    fn join(
        pool: &mut NodePool<Data, I>,
        leader: ActiveBranch<Data::UserData>,
        other: ActiveBranch<Data::UserData>,
        symbol: P::NonTerm,
        term: &TerminalSymbol<Data::Term>,
    ) -> ActiveBranch<Data::UserData> {
        // Both top slots were just created by prepare_reduce_node. Any
        // parked sibling owns the pre-reduction stack, never these slots.
        debug_assert!(pool.node(other.node).is_exclusive());
        debug_assert!(pool.node(leader.node).is_exclusive());
        let right = pool.node_mut(other.node);
        let rhs = right.data_stack.pop().unwrap();
        #[cfg(feature = "tree")]
        let tree = right.tree_stack.pop().unwrap();
        pool.release_node_recursive(other.node);
        let left = pool.node_mut(leader.node);
        let lhs = left.data_stack.pop().unwrap();
        let empty;
        let loc = if Data::ELIDE_NOOP_LOCATION_STACK {
            empty = Data::Location::new(std::iter::empty(), 0);
            &empty
        } else {
            left.location_stack.last().unwrap()
        };
        let (value, data) = Data::merge(
            symbol,
            (lhs, leader.userdata),
            (rhs, other.userdata),
            term,
            loc,
        );

        left.data_stack.push(value);
        #[cfg(feature = "tree")]
        {
            use crate::tree::Tree;
            if let Some(Tree::Packed(alts)) = left.tree_stack.last_mut() {
                alts.push(tree);
            } else {
                let first = left.tree_stack.pop().unwrap();
                left.tree_stack.push(Tree::Packed(vec![first, tree]));
            }
        }
        ActiveBranch {
            node: leader.node,
            userdata: data,
        }
    }

    pub(super) fn collect_merges(
        &mut self,
        node: NodeId,
        userdata: Data::UserData,
        symbol: P::NonTerm,
        end: usize,
        class: P::TermClass,
        lookahead: &Lookahead<Data::Term>,
        error: Option<&Data::Location>,
        errors: &mut Vec<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,
    ) -> Data::UserData {
        // Avoid allocating the first frame if the predecessor is local
        // to this exclusive node and no checkpoint can share it.
        if self.checkpoints.is_empty()
            || (self.pool.node(node).len() > 1 && self.pool.node(node).is_exclusive())
        {
            Data::finish_merge(
                symbol,
                self.pool.node_mut(node).data_stack.last_mut().unwrap(),
            );
            return userdata;
        }
        let mut plans = FeedPlanContainer::default();
        let leader = Replay {
            branch: ActiveBranch { node, userdata },
            pos: end,
            error: error.cloned(),
            gap: 0,
            route: VecDeque::new(),
        };
        let mut frames = vec![Frame {
            leader,
            symbol,
            scan: 0,
        }];
        'scan: loop {
            let frame = frames.last_mut().unwrap();
            let end_class = if frame.leader.pos == end {
                class
            } else {
                self.input_buffer[frame.leader.pos - self.buffer_start_index].class
            };
            // All candidates in this scan see the same immutable stack.
            // A replay can split a segment, so compute the slot again next time.
            let candidate = self
                .shared_merge_prefix(frame.leader.branch.node)
                .and_then(|slot| {
                    self.checkpoints
                        .iter()
                        .rev()
                        .enumerate()
                        .skip(frame.scan)
                        .find_map(|(gap, cp)| {
                            self.route(cp, frame, slot, end_class, &mut plans)
                                .map(|route| (gap, route))
                        })
                });
            let mut job = if let Some((gap, route)) = candidate {
                frame.scan = gap;
                let cp = self.checkpoints.remove(self.checkpoints.len() - 1 - gap);
                self.pool.unpin_node(cp.node);
                let error = match cp.kind {
                    CheckpointKind::PendingErrorActions { error_location, .. } => {
                        Some(error_location)
                    }
                    _ => None,
                };
                Replay {
                    branch: ActiveBranch {
                        node: cp.node,
                        userdata: cp.userdata,
                    },
                    pos: cp.input_index,
                    error,
                    gap,
                    route,
                }
            } else {
                let Frame { leader, symbol, .. } = frames.pop().unwrap();
                Data::finish_merge(
                    symbol,
                    self.pool
                        .node_mut(leader.branch.node)
                        .data_stack
                        .last_mut()
                        .unwrap(),
                );
                if frames.is_empty() {
                    return leader.branch.userdata;
                }
                leader
            };
            // A route ends exactly at the requested boundary. Suspend it at
            // any intermediate boundary and resume only its folded leader.
            while let Some(Step { options, selected }) = job.route.pop_front() {
                job.gap = self.park_choices(
                    &job.branch,
                    job.pos,
                    job.error.as_ref(),
                    job.gap,
                    &options[..selected],
                );
                self.park_choices(
                    &job.branch,
                    job.pos,
                    job.error.as_ref(),
                    job.gap,
                    &options[selected + 1..],
                );
                match options[selected] {
                    Action::Shift(target, offset, fold) => {
                        let (term, loc) = if let Some(loc) = job.error.take() {
                            (TerminalSymbol::Error, loc)
                        } else {
                            let input = &self.input_buffer[job.pos - self.buffer_start_index];
                            job.pos += 1;
                            (input.term.clone(), input.location.clone())
                        };
                        job.branch.node = self.shift_node_for_terminal(
                            job.branch.node,
                            fold,
                            target,
                            offset,
                            Some(term),
                            loc,
                        );
                    }
                    Action::Absorb => {
                        if !Data::ELIDE_NOOP_LOCATION_STACK {
                            let loc =
                                &self.input_buffer[job.pos - self.buffer_start_index].location;
                            let span = Data::Location::new(
                                std::iter::once(loc)
                                    .chain(self.pool.location_iter(job.branch.node)),
                                2,
                            );
                            *self
                                .pool
                                .node_mut(job.branch.node)
                                .location_stack
                                .last_mut()
                                .unwrap() = span;
                        }
                        job.pos += 1;
                    }
                    Action::Reduce(rule, _) => {
                        let term = if job.error.is_some() {
                            &TerminalSymbol::Error
                        } else if job.pos == end {
                            lookahead.term(&self.input_buffer)
                        } else {
                            &self.input_buffer[job.pos - self.buffer_start_index].term
                        };
                        match Self::execute_reduce(
                            &mut self.pool,
                            self.tables,
                            job.branch.node,
                            Reduction::Rule(rule),
                            term,
                            true,
                            &mut job.branch.userdata,
                        ) {
                            Err(failure) => {
                                // execute_reduce released the rejected node.
                                // As in ordinary replay only failures on the
                                // current token contribute to diagnostics.
                                if job.pos == self.next_input_index {
                                    errors.push(ParseErrorBranch::reduce_action(
                                        failure.state,
                                        failure.source,
                                        job.branch.userdata,
                                    ));
                                }
                                continue 'scan;
                            }
                            Ok(next) => job.branch.node = next,
                        }
                        let lhs = self.tables.rule(rule).lhs;
                        if job.route.is_empty() {
                            let mut frame = frames.pop().unwrap();
                            debug_assert_eq!(
                                self.pool.skip_last_n(frame.leader.branch.node, 1),
                                self.pool.skip_last_n(job.branch.node, 1)
                            );
                            frame.leader.branch = Self::join(
                                &mut self.pool,
                                frame.leader.branch,
                                job.branch,
                                lhs,
                                term,
                            );
                            frames.push(frame);
                            continue 'scan;
                        }
                        if Data::is_merge_target(lhs) {
                            frames.push(Frame {
                                scan: job.gap,
                                symbol: lhs,
                                leader: job,
                            });
                            continue 'scan;
                        }
                    }
                }
            }
            unreachable!("merge route must end with a reduction");
        }
    }
}
