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
enum Choices<I, A: alloc::alloc::Allocator> {
    One(Action<I>),
    Many(Vec<Action<I>, A>),
}

impl<I, A: alloc::alloc::Allocator> core::ops::Deref for Choices<I, A> {
    type Target = [Action<I>];
    fn deref(&self) -> &Self::Target {
        match self {
            Self::One(a) => core::slice::from_ref(a),
            Self::Many(v) => v,
        }
    }
}

struct Step<I, A: alloc::alloc::Allocator> {
    options: Choices<I, A>,
    selected: usize,
}

enum Cursor<I, A: alloc::alloc::Allocator> {
    Pending(Choices<I, A>),
    Plan(usize),
    Fresh,
    Hit,
}

struct Replay<U, I, L, A: alloc::alloc::Allocator> {
    branch: ActiveBranch<U>,
    pos: usize,
    error: Option<L>,
    // Number of higher priority checkpoints. All edits are to the right
    // of this gap, including those made by nested frames.
    gap: usize,
    route: ReplayBuffer<Step<I, A>, A>,
}

// In DFS order the checkpoints are earlier.iter().chain(later.iter().rev()).
// Keep the boundary next to the current replay so that nearby edits do not
// repeatedly move the entire higher-priority prefix. Moving a checkpoint
// between stacks changes neither its pin nor its priority.
fn move_gap<T, A: alloc::alloc::Allocator>(
    earlier: &mut Vec<T, A>,
    later: &mut Vec<T, A>,
    gap: usize,
) -> AllocResult<()> {
    let count = earlier.len().abs_diff(gap);
    if count == 0 {
        return Ok(());
    }
    let (src, dst) = if earlier.len() < gap {
        (later, earlier)
    } else {
        (earlier, later)
    };
    dst.try_reserve(count)?;
    for _ in 0..count {
        dst.push(src.pop().unwrap());
    }
    Ok(())
}

impl<U, I, L, const N: usize> Checkpoint<U, I, L, N> {
    // A normal shift at the boundary consumes the lookahead. Recovery
    // shifts consume no input and a pending reduction may still match.
    fn shifts_past(&self, end: usize) -> bool {
        self.input_index == end
            && matches!(&self.kind, CheckpointKind::PendingActions {
                remaining_reduces, pending_shift: Some(_),
            } if remaining_reduces.is_empty())
    }
}

struct Frame<U, I, L, N, A: alloc::alloc::Allocator> {
    leader: Replay<U, I, L, A>,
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
    Store: StreamStorage<Data>,
> Context<P, Data, Start, I, N, L, Store>
where
    Data::Term: Clone,
    Data::UserData: Clone,
{
    fn options(
        plans: &FeedPlanContainer<P::NonTerm, I, Data::Allocator>,
        id: usize,
    ) -> AllocResult<Choices<I, Data::Allocator>> {
        let plan = plans.plans[id];
        if let Some(r) = plan.first_reduction() {
            let red = plans.reductions[r];
            if red.next_sibling.is_none() && plan.shift.is_none() {
                return Ok(Choices::One(Action::Reduce(
                    red.rule_index,
                    Some(red.next_plan),
                )));
            }
        } else if let Some(target) = plan.shift {
            return Ok(Choices::One(Action::Shift(
                target,
                plan.next_sub_offset,
                plan.fold(),
            )));
        }
        let mut options = Vec::new_in(*plans.plans.allocator());
        let mut cursor = plan.first_reduction();
        while let Some(i) = cursor {
            let red = plans.reductions[i];
            options.push_checked(Action::Reduce(red.rule_index, Some(red.next_plan)))?;
            cursor = red.next_sibling;
        }
        if let Some(target) = plan.shift {
            let shift = Action::Shift(target, plan.next_sub_offset, plan.fold());
            match plan.shift_reduce_order {
                ShiftReduceOrder::ShiftFirst => {
                    options.try_reserve(1)?;
                    options.insert(0, shift)
                }
                ShiftReduceOrder::ReduceFirst => options.push_checked(shift)?,
            }
        }
        Ok(Choices::Many(options))
    }

    // Save a contiguous run of choices under one pin. A leading shift
    // requires a separate entry because ordinary checkpoints shift last.
    fn park_choices(
        &mut self,
        branch: &ActiveBranch<Data::UserData>,
        pos: usize,
        error: Option<&Data::Location>,
        earlier: usize,
        mut gap: usize,
        mut choices: &[Action<I>],
    ) -> AllocResult<usize> {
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
            // Leave space to restore all earlier entries without allocating
            // after the merge action has run. Slots are counted from the bottom.
            self.checkpoints.try_reserve(earlier + 1)?;
            let slot = self.checkpoints.len() + earlier - gap;
            self.checkpoints.insert(
                slot,
                Checkpoint {
                    node: branch.node,
                    userdata: branch.userdata.clone(),
                    input_index: pos,
                    kind,
                },
            );
            gap += 1;
        }
        Ok(gap)
    }

    // Only reached after normal paths are exhausted. Expose the next
    // recovery choices to the probe without executing their user actions.
    pub(super) fn park_recovery(
        &mut self,
        branch: ActiveBranch<Data::UserData>,
        pos: usize,
        failures: &mut RecoveryFailures<Data>,
    ) -> AllocResult<()> {
        let Some((branch, loc, id)) = self.prepare_recovery(branch, pos, failures)? else {
            return Ok(());
        };
        let choices = Self::options(&self.feed_plan_container, id)?;
        self.park_choices(&branch, pos, Some(&loc), 0, 0, &choices)?;
        Ok(())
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
        frame: &Frame<Data::UserData, I, Data::Location, P::NonTerm, Data::Allocator>,
        (base, index): (NodeId, usize),
        end_class: P::TermClass,
        plans: &mut FeedPlanContainer<P::NonTerm, I, Data::Allocator>,
    ) -> AllocResult<Option<ReplayBuffer<Step<I, Data::Allocator>, Data::Allocator>>> {
        let end = frame.leader.pos;
        if cp.input_index > end {
            return Ok(None);
        }

        let mut above = 0;
        let mut node = cp.node;
        while node != base {
            let n = self.pool.node(node);
            above += n.len();
            node = match n.parent {
                Some(v) => v,
                None => return Ok(None),
            };
        }
        // The prefix slot was obtained from this same live segment.
        // sub_offset selects a chain transition, never a shorter stack.
        above += match self.pool.node(node).len().checked_sub(index + 1) {
            Some(v) => v,
            None => return Ok(None),
        };

        let error = matches!(cp.kind, CheckpointKind::PendingErrorActions { .. });
        let initial = match &cp.kind {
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
                    ([], Some(shift)) => {
                        debug_assert!(error || cp.input_index < end);
                        Choices::One(Action::Shift(*shift, 0, FoldAction::None))
                    }
                    ([only], None) => Choices::One(Action::Reduce(*only, None)),
                    _ => Choices::Many({
                        let mut out = Vec::new_in(self.allocator);
                        out.try_reserve(remaining_reduces.len() + 1)?;
                        out.extend(
                            remaining_reduces
                                .iter()
                                .rev()
                                .map(|&rule| Action::Reduce(rule, None))
                                .chain(
                                    pending_shift
                                        .iter()
                                        .map(|&t| Action::Shift(t, 0, FoldAction::None)),
                                ),
                        );
                        out
                    }),
                };
                // A direct first hit needs no simulated stack or DFS work list.
                if cp.input_index == end && error == frame.leader.error.is_some() {
                    if let Some(Action::Reduce(rule, _)) = choices.first() {
                        let info = self.tables.rule(*rule);
                        if above == info.len && info.lhs.to_usize() == frame.symbol.to_usize() {
                            return Ok(Some(ReplayBuffer::one(
                                Step {
                                    options: choices,
                                    selected: 0,
                                },
                                self.allocator,
                            )?));
                        }
                    }
                }
                Cursor::Pending(choices)
            }
            CheckpointKind::PanicRecovery => unreachable!(),
        };
        let sim = SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::node_subrange(
                &self.pool, cp.node,
            ),
            extra: Vec::new_in(self.allocator),
            sub_offset: self.pool.sub_offset(cp.node),
        };
        plans.clear_plans();
        let mut seen = empty_frontier(self.allocator);
        let mut forked = false;
        let mut scratch = Vec::new_in(self.allocator);
        // DFS always finishes the full subtree before visiting a sibling.
        // Store just the length of its common prefix, never a copy of the path.
        let mut path = ReplayBuffer::new_in(self.allocator);
        let mut work = singleton(
            (cp.input_index, sim, above, error, false, initial, 0, None),
            self.allocator,
        )?;
        while let Some((pos, mut stack, depth, error, retry, cursor, prefix, last)) = work.pop() {
            debug_assert!(prefix <= path.len());
            path.truncate(prefix);
            if let Some(step) = last {
                path.push_back(step)?;
            }
            let mut options = match cursor {
                Cursor::Hit => return Ok(Some(path)),
                Cursor::Pending(options) => options,
                Cursor::Plan(id) => Self::options(plans, id)?,
                Cursor::Fresh => {
                    // A forced reduction follows a finite plan. Returning to
                    // Fresh consumes input or finishes one synthetic shift,
                    // so the same configuration cannot recur before a fork.
                    if forked {
                        seen.try_reserve(1)
                            .map_err(|_| crate::parser::AllocationError)?;
                    }
                    if forked && !seen.insert((pos, error, retry, stack.try_copy()?)) {
                        continue;
                    }
                    let class = if error {
                        P::TermClass::ERROR
                    } else if pos == end {
                        end_class
                    } else {
                        self.input_buffer[pos - self.buffer_start_index].class
                    };
                    scratch.clear();
                    scratch.try_reserve(stack.extra.len())?;
                    scratch.extend_from_slice(&stack.extra);
                    match plans.plan_feed_impl::<true, _, _>(
                        &self.pool,
                        self.tables,
                        &mut scratch,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    )? {
                        Some(id) => Self::options(plans, id)?,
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
                        extra: core::mem::replace(&mut stack.extra, Vec::new_in(self.allocator)),
                        sub_offset: stack.sub_offset,
                    }
                } else {
                    stack.try_copy()?
                };
                // Siblings are queued in reverse priority. The last one
                // queued can take ownership of both the stack and the choices.
                let step = Step {
                    options: if selected == 0 {
                        core::mem::replace(&mut options, Choices::One(action))
                    } else {
                        match &options {
                            Choices::One(a) => Choices::One(*a),
                            Choices::Many(v) => Choices::Many(copy_vec(v)?),
                        }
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
                                path.push_back(step)?;
                                return Ok(Some(path));
                            }
                            work.push_checked((
                                pos,
                                s,
                                depth,
                                error,
                                false,
                                Cursor::Hit,
                                path.len(),
                                Some(step),
                            ))?;
                            continue;
                        }
                        (s.node_range, _, _, _) = FeedPlanContainer::simulate_planned_reduction(
                            &self.pool,
                            self.tables,
                            &mut s.extra,
                            s.node_range,
                            rule,
                        )?;
                        s.sub_offset = 0;
                    }
                    Action::Shift(target, offset, fold) => {
                        if let Some(rule) = fold.rule() {
                            s.node_range =
                                FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::pop_simulated(
                                    &self.pool,
                                    &mut s.extra,
                                    s.node_range,
                                    self.tables.rule(rule as usize).len - 1,
                                );
                        }
                        s.extra.push_checked(target.state)?;
                        s.sub_offset = offset;
                    }
                    Action::Absorb => {}
                }
                work.push_checked((
                    next,
                    s,
                    delta,
                    synthetic,
                    after_error,
                    cont.map_or(Cursor::Fresh, Cursor::Plan),
                    path.len(),
                    Some(step),
                ))?;
            }
        }
        Ok(None)
    }

    fn join(
        pool: &mut NodePool<Data, I>,
        leader: ActiveBranch<Data::UserData>,
        other: ActiveBranch<Data::UserData>,
        symbol: P::NonTerm,
        term: &TerminalSymbol<Data::Term>,
    ) -> AllocResult<ActiveBranch<Data::UserData>> {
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
            empty = Data::Location::new(core::iter::empty(), 0);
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
            *left.data_stack.allocator(),
        )?;

        left.data_stack.push_checked(value)?;
        #[cfg(feature = "tree")]
        {
            use crate::tree::Tree;
            if let Some(Tree::Packed(alts)) = left.tree_stack.last_mut() {
                alts.push_checked(tree)?;
            } else {
                let first = left.tree_stack.pop().unwrap();
                let mut alts = Vec::new_in(*left.tree_stack.allocator());
                alts.push_checked(first)?;
                alts.push_checked(tree)?;
                left.tree_stack.push_checked(Tree::Packed(alts))?;
            }
        }
        Ok(ActiveBranch {
            node: leader.node,
            userdata: data,
        })
    }

    pub(super) fn collect_merges(
        &mut self,
        node: NodeId,
        userdata: Data::UserData,
        symbol: P::NonTerm,
        end: usize,
        shift_only_prefix: &mut usize,
        class: P::TermClass,
        lookahead: &Lookahead<Data::Term>,
        error: Option<&Data::Location>,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<Data::UserData> {
        // Before replay, reductions on this lookahead only append checkpoints.
        // Nested dangling else adds one shift per reduction. Check just that
        // new entry and leave larger or mixed batches to the normal scan.
        if error.is_none()
            && let [cp] = &self.checkpoints[*shift_only_prefix..]
            && cp.shifts_past(end)
        {
            *shift_only_prefix += 1;
        }
        // No candidate can join if all checkpoints shift past the boundary
        // or the predecessor is local to the exclusive leader.
        if *shift_only_prefix == self.checkpoints.len()
            || (self.pool.node(node).len() > 1 && self.pool.node(node).is_exclusive())
        {
            Data::finish_merge(
                symbol,
                self.pool.node_mut(node).data_stack.last_mut().unwrap(),
            );
            return Ok(userdata);
        }
        // Replay can insert and remove checkpoints anywhere in DFS order.
        *shift_only_prefix = 0;
        let mut plans = FeedPlanContainer::new_in(self.allocator);
        let leader = Replay {
            branch: ActiveBranch { node, userdata },
            pos: end,
            error: error.cloned(),
            gap: 0,
            route: ReplayBuffer::new_in(self.allocator),
        };
        let mut frames = singleton(
            Frame {
                leader,
                symbol,
                scan: 0,
            },
            self.allocator,
        )?;
        // On allocation failure the caller abandons the entire pool, including
        // pins held here. Semantic rejection instead resumes the same scan.
        let mut earlier = Vec::new_in(self.allocator);
        'scan: loop {
            let frame = frames.last_mut().unwrap();
            move_gap(&mut earlier, &mut self.checkpoints, frame.scan)?;
            let end_class = if frame.leader.pos == end {
                class
            } else {
                self.input_buffer[frame.leader.pos - self.buffer_start_index].class
            };
            // All candidates in this scan see the same immutable stack.
            // A replay can split a segment, so compute the slot again next time.
            let mut candidate = None;
            if let Some(slot) = self.shared_merge_prefix(frame.leader.branch.node) {
                let base = self.pool.node(slot.0);
                let one_sibling = base.child_count == 2
                    && base.checkpoint_refs == 0
                    && self.pool.node(frame.leader.branch.node).parent == Some(slot.0);
                for (offset, cp) in self.checkpoints.iter().rev().enumerate() {
                    if cp.shifts_past(frame.leader.pos) {
                        if one_sibling {
                            let sibling = self.pool.node(cp.node);
                            // The leader is exclusive. A single pin on its only
                            // sibling leaf accounts for the whole subtree.
                            if sibling.parent == Some(slot.0)
                                && sibling.child_count == 0
                                && sibling.checkpoint_refs == 1
                            {
                                break;
                            }
                        }
                        continue;
                    }
                    if let Some(route) = self.route(cp, frame, slot, end_class, &mut plans)? {
                        candidate = Some((frame.scan + offset, route));
                        break;
                    }
                }
            }
            let mut job = if let Some((gap, route)) = candidate {
                frame.scan = gap;
                move_gap(&mut earlier, &mut self.checkpoints, gap)?;
                let cp = self.checkpoints.pop().unwrap();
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
                    move_gap(&mut earlier, &mut self.checkpoints, 0)?;
                    return Ok(leader.branch.userdata);
                }
                // Inner scans may have advanced past the suspended replay.
                move_gap(&mut earlier, &mut self.checkpoints, leader.gap)?;
                leader
            };
            // A route ends exactly at the requested boundary. Suspend it at
            // any intermediate boundary and resume only its folded leader.
            while let Some(Step { options, selected }) = job.route.pop_front() {
                job.gap = self.park_choices(
                    &job.branch,
                    job.pos,
                    job.error.as_ref(),
                    earlier.len(),
                    job.gap,
                    &options[..selected],
                )?;
                self.park_choices(
                    &job.branch,
                    job.pos,
                    job.error.as_ref(),
                    earlier.len(),
                    job.gap,
                    &options[selected + 1..],
                )?;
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
                        )?;
                    }
                    Action::Absorb => {
                        if !Data::ELIDE_NOOP_LOCATION_STACK {
                            let loc =
                                &self.input_buffer[job.pos - self.buffer_start_index].location;
                            let span = Data::Location::new(
                                core::iter::once(loc)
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
                        )
                        .separate()?
                        {
                            Err(failure) => {
                                // execute_reduce released the rejected node.
                                // As in ordinary replay only failures on the
                                // current token contribute to diagnostics.
                                if job.pos == self.next_input_index {
                                    errors.push_checked(ParseErrorBranch::reduce_action(
                                        failure.state,
                                        failure.source,
                                        job.branch.userdata,
                                    ))?;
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
                            )?;
                            frames.push_checked(frame)?;
                            continue 'scan;
                        }
                        if Data::is_merge_target(lhs) {
                            frames.push_checked(Frame {
                                scan: job.gap,
                                symbol: lhs,
                                leader: job,
                            })?;
                            continue 'scan;
                        }
                    }
                }
            }
            unreachable!("merge route must end with a reduction");
        }
    }
}
