use crate::parser::allocation::{AllocResult, CheckedVec};

use alloc::vec::Vec;
use core::num::NonZeroUsize;

use super::NodeId;
use super::node::NodePool;

use crate::parser::nonterminal::NonTerminal;
use crate::parser::semantic_value::SemanticValue;
use crate::parser::table::ParserTables;
use crate::parser::table::ReduceRules;
use crate::parser::table::ShiftTarget;
use crate::parser::table::{FoldAction, Index};
use crate::parser::terminalclass::TerminalClass;
use crate::production::ShiftReduceOrder;

pub(super) enum DirectAction<I> {
    Shift(ShiftTarget<I>, u16, FoldAction),
    Reduce(usize),
}

/// Preserve the first forced reduction so the planner can skip a second
/// lookup of the same state and lookahead.
#[inline(always)]
pub(super) fn direct_action<P: crate::parser::Parser, Data: SemanticValue>(
    pool: &NodePool<Data, P::StateIndex>,
    tables: &P::Tables,
    node: NodeId,
    class: P::TermClass,
) -> Option<DirectAction<P::StateIndex>> {
    let top = pool.node(node);
    let state = top
        .state_stack
        .last()
        .map(|s| s.into_usize())
        .unwrap_or_else(|| pool.state(node));
    match tables.term_action(state, class) {
        Some(action) if action.reduce().is_none() => action
            .shift_with_fold()
            .map(|(target, fold)| DirectAction::Shift(target, 0, fold)),
        Some(action) if !P::HAS_CONFLICTS => {
            let rule = action.reduce()?.to_iter().next()?.into_usize();
            Some(DirectAction::Reduce(rule))
        }
        None if P::HAS_CHAINS => {
            let offset = if top.state_stack.is_empty() {
                pool.sub_offset(node)
            } else {
                top.sub_offset
            };
            let step = tables.chain_step(state, offset as usize)?;
            (class.to_usize() == step.expected.to_usize()).then_some(DirectAction::Shift(
                step.target,
                step.next_offset,
                FoldAction::None,
            ))
        }
        _ => None,
    }
}

// Folding is only valid on a shift without competing reductions. Reuse
// the space for the reduction index so plans stay compact.
#[derive(Clone, Copy)]
enum PlanAction {
    Reduce(usize),
    Shift(FoldAction),
}

impl<I> GlrFeedPlan<I> {
    #[inline]
    pub(super) fn first_reduction(&self) -> Option<usize> {
        match self.action {
            PlanAction::Reduce(id) => Some(id),
            PlanAction::Shift(_) => None,
        }
    }
    #[inline]
    pub(super) fn set_first_reduction(&mut self, index: usize) {
        self.action = PlanAction::Reduce(index);
    }

    #[inline]
    pub(super) fn fold(&self) -> FoldAction {
        match self.action {
            PlanAction::Reduce(_) => FoldAction::None,
            PlanAction::Shift(fold) => fold,
        }
    }
}

#[derive(Clone, Copy)]
pub(super) struct GlrFeedPlan<StateIndex> {
    pub(super) shift: Option<ShiftTarget<StateIndex>>,
    /// Next chain cursor offset to store when executing `shift` (`0` for non-chain shifts or chain exits).
    pub(super) next_sub_offset: u16,
    /// A terminal fold or the head of the reduction alternatives for this plan.
    ///
    /// Reductions are stored in `FeedPlanContainer::reductions` as a sibling-linked list instead
    /// of a nested `Vec` so that feed planning can reuse one flat allocation and roll back failed
    /// speculative branches with `truncate`.
    action: PlanAction,
    /// Preferred shift/reduce exploration order for backtracking DFS when both shift and reduce exist.
    pub(super) shift_reduce_order: ShiftReduceOrder,
}

#[derive(Clone, Copy)]
pub(super) struct PlannedGlrReduction<NonTerm, StateIndex> {
    pub(super) rule_index: usize,
    pub(super) tokens_len: usize,
    #[allow(dead_code)]
    pub(super) lhs: NonTerm,
    pub(super) next_nonterm_shift: ShiftTarget<StateIndex>,
    /// Continuation plan after applying this reduction.
    ///
    /// This is an index into `FeedPlanContainer::plans`, not an owned child, to keep the recursive
    /// plan graph in a flat arena. That avoids per-plan heap allocations and keeps speculative
    /// planning compatible with cheap append/truncate rollback.
    pub(super) next_plan: usize,
    /// Next reduction alternative belonging to the same `GlrFeedPlan`.
    ///
    /// The sibling link represents a small adjacency list inside the flat `reductions` arena,
    /// avoiding a separate `Vec<PlannedGlrReduction>` allocation for every plan node.
    pub(super) next_sibling: Option<usize>,
}

/// Non-empty prefix of a graph-structured-stack node used by CFG-only simulation.
///
/// Feed planning does not mutate parser nodes while it simulates reductions. When a simulated
/// reduction pops only part of a node segment, the remaining simulated stack is represented as
/// `node.state_stack[..prefix_len]`: a subrange taken from the front of that node's contiguous
/// stack segment. The suffix after `prefix_len` is ignored by the simulation.
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(super) struct NodeSubRange {
    node: NodeId,
    prefix_len: NonZeroUsize,
}

impl NodeSubRange {
    pub(super) fn new(node: NodeId, prefix_len: NonZeroUsize) -> Self {
        NodeSubRange { node, prefix_len }
    }

    pub(super) fn node(self) -> NodeId {
        self.node
    }

    pub(super) fn len(self) -> usize {
        self.prefix_len.get()
    }

    pub(super) fn last_index(self) -> usize {
        self.len() - 1
    }
}

pub(super) struct FeedPlanContainer<
    NonTerm,
    StateIndex,
    A: alloc::alloc::Allocator + Copy = alloc::alloc::Global,
> {
    /// Feed plans generated by the CFG-only GLR pre-feed simulation.
    ///
    /// Plans are appended in DFS order. Siblings with identical stack transitions
    /// can point to one later plan. Rollback always removes these siblings together.
    pub(super) plans: Vec<GlrFeedPlan<StateIndex>, A>,

    /// Flat sibling-linked reduction records used by `plans`.
    ///
    /// Keeping reductions in one reusable buffer avoids allocating a nested `Vec` per plan node.
    pub(super) reductions: Vec<PlannedGlrReduction<NonTerm, StateIndex>, A>,

    /// Reusable simulated state stacks for GLR feed planning alternatives.
    extra_state_stacks: Vec<Vec<StateIndex, A>, A>,
}

impl<NonTerm, StateIndex, A: alloc::alloc::Allocator + Copy + Default> Default
    for FeedPlanContainer<NonTerm, StateIndex, A>
{
    fn default() -> Self {
        Self::new_in(Default::default())
    }
}
impl<NonTerm, StateIndex, A: alloc::alloc::Allocator + Copy>
    FeedPlanContainer<NonTerm, StateIndex, A>
{
    pub(super) fn new_in(alloc: A) -> Self {
        Self {
            plans: Vec::new_in(alloc),
            reductions: Vec::new_in(alloc),
            extra_state_stacks: Vec::new_in(alloc),
        }
    }
    pub(super) fn release_oversized(&mut self) -> bool {
        use super::storage::release_oversized;
        let mut trimmed = release_oversized(&mut self.plans);
        trimmed |= release_oversized(&mut self.reductions);
        trimmed |= release_oversized(&mut self.extra_state_stacks);
        for stack in &mut self.extra_state_stacks {
            trimmed |= release_oversized(stack);
        }
        trimmed
    }

    pub(super) fn clear_plans(&mut self) {
        self.plans.clear();
        self.reductions.clear();
    }

    pub(super) fn take_extra_state_stack(&mut self) -> Vec<StateIndex, A> {
        let mut stack = self
            .extra_state_stacks
            .pop()
            .unwrap_or_else(|| Vec::new_in(*self.plans.allocator()));
        stack.clear();
        stack
    }

    pub(super) fn put_extra_state_stack(
        &mut self,
        mut stack: Vec<StateIndex, A>,
    ) -> AllocResult<()> {
        stack.clear();
        self.extra_state_stacks.push_checked(stack)?;
        Ok(())
    }

    pub(super) fn node_subrange<Data>(
        pool: &NodePool<Data, StateIndex>,
        mut node: NodeId,
    ) -> Option<NodeSubRange>
    where
        Data: SemanticValue,
    {
        loop {
            let node_ = pool.node(node);
            if let Some(len) = NonZeroUsize::new(node_.len()) {
                return Some(NodeSubRange::new(node, len));
            }
            if let Some(parent) = node_.parent {
                node = parent;
            } else {
                return None;
            }
        }
    }

    #[inline(always)]
    pub(super) fn simulated_state<Data>(
        pool: &NodePool<Data, StateIndex>,
        extra_state_stack: &[StateIndex],
        node_range: Option<NodeSubRange>,
    ) -> usize
    where
        Data: SemanticValue,
        StateIndex: Index,
    {
        extra_state_stack
            .last()
            .copied()
            .map(Index::into_usize)
            .unwrap_or_else(|| {
                node_range
                    .map(|range| {
                        pool.node(range.node()).state_stack[range.last_index()].into_usize()
                    })
                    .unwrap_or(0)
            })
    }

    #[inline(always)]
    pub(super) fn pop_simulated<Data: SemanticValue>(
        pool: &NodePool<Data, StateIndex>,
        extra_state_stack: &mut Vec<StateIndex, A>,
        mut node_range: Option<NodeSubRange>,
        tokens_len: usize,
    ) -> Option<NodeSubRange>
    where
        StateIndex: Index,
    {
        if tokens_len <= extra_state_stack.len() {
            extra_state_stack.truncate(extra_state_stack.len() - tokens_len);
        } else {
            let left = tokens_len - extra_state_stack.len();
            extra_state_stack.clear();

            let range = node_range.unwrap();
            let node = range.node();
            let len = range.len();

            if left < len {
                node_range = Some(NodeSubRange::new(
                    node,
                    NonZeroUsize::new(len - left).unwrap(),
                ));
            } else {
                let parent = pool.node(node).parent;
                if let Some(parent) = parent {
                    node_range = pool.skip_last_n(parent, left - len).map(|(node, i)| {
                        NodeSubRange::new(node, NonZeroUsize::new(i + 1).unwrap())
                    });
                } else {
                    node_range = None;
                }
            }
        }

        node_range
    }

    #[inline(always)]
    pub(super) fn simulate_planned_reduction<Data, Tables>(
        pool: &NodePool<Data, StateIndex>,
        tables: &Tables,
        extra_state_stack: &mut Vec<StateIndex, A>,
        mut node_range: Option<NodeSubRange>,
        rule_index: usize,
    ) -> AllocResult<(
        Option<NodeSubRange>,
        NonTerm,
        usize,
        ShiftTarget<StateIndex>,
    )>
    where
        Data: SemanticValue<NonTerm = NonTerm>,
        NonTerm: NonTerminal,
        StateIndex: Index,
        Tables: ParserTables<NonTerm = NonTerm, StateIndex = StateIndex>,
    {
        let rule_info = *tables.rule(rule_index);
        let tokens_len = rule_info.len;

        node_range = Self::pop_simulated(pool, extra_state_stack, node_range, tokens_len);

        let last_state = Self::simulated_state(pool, extra_state_stack, node_range);
        let Some(next_nonterm_shift) = tables.shift_goto_nonterm(last_state, rule_info.lhs) else {
            unreachable!(
                "unreachable: nonterminal shift should always succeed after reduce operation, but failed for nonterminal '{}' from state {:?}",
                rule_info.lhs.as_str(),
                last_state
            );
        };
        extra_state_stack.push_checked(next_nonterm_shift.state)?;

        Ok((node_range, rule_info.lhs, tokens_len, next_nonterm_shift))
    }

    pub(super) fn plan_feed<Data, Tables>(
        &mut self,
        pool: &NodePool<Data, StateIndex>,
        tables: &Tables,
        extra_state_stack: &mut Vec<StateIndex, A>,
        node_range: Option<NodeSubRange>,
        sub_offset: u16,
        class: Tables::TermClass,
    ) -> AllocResult<Option<usize>>
    where
        Data: SemanticValue<NonTerm = NonTerm>,
        NonTerm: NonTerminal,
        StateIndex: Index,
        Tables: ParserTables<NonTerm = NonTerm, StateIndex = StateIndex>,
    {
        self.plan_feed_with::<true, Data, Tables>(
            pool,
            tables,
            extra_state_stack,
            node_range,
            sub_offset,
            class,
        )
    }

    #[inline]
    pub(super) fn plan_feed_with<const HAS_CHAINS: bool, Data, Tables>(
        &mut self,
        pool: &NodePool<Data, StateIndex>,
        tables: &Tables,
        extra_state_stack: &mut Vec<StateIndex, A>,
        node_range: Option<NodeSubRange>,
        sub_offset: u16,
        class: Tables::TermClass,
    ) -> AllocResult<Option<usize>>
    where
        Data: SemanticValue<NonTerm = NonTerm>,
        NonTerm: NonTerminal,
        StateIndex: Index,
        Tables: ParserTables<NonTerm = NonTerm, StateIndex = StateIndex>,
    {
        self.clear_plans();
        self.plan_feed_impl::<HAS_CHAINS, Data, Tables>(
            pool,
            tables,
            extra_state_stack,
            node_range,
            sub_offset,
            class,
        )
    }

    pub(super) fn plan_feed_impl<const HAS_CHAINS: bool, Data, Tables>(
        &mut self,
        pool: &NodePool<Data, StateIndex>,
        tables: &Tables,
        extra_state_stack: &mut Vec<StateIndex, A>,
        mut node_range: Option<NodeSubRange>,
        mut sub_offset: u16,
        class: Tables::TermClass,
    ) -> AllocResult<Option<usize>>
    where
        Data: SemanticValue<NonTerm = NonTerm>,
        NonTerm: NonTerminal,
        StateIndex: Index,
        Tables: ParserTables<NonTerm = NonTerm, StateIndex = StateIndex>,
    {
        let entry_plan_id = self.plans.len();
        let entry_reduction_id = self.reductions.len();

        // Only distinct continuations need separate simulated stacks. A competing
        // shift is already a complete path. If the linear suffix fails, the
        // nearest such shift keeps the entire prefix viable.
        let mut fallback = None;
        loop {
            let last_state = Self::simulated_state(pool, extra_state_stack, node_range);
            let (shift, fold, reduce, shift_reduce_order) =
                match tables.term_action(last_state, class) {
                    Some(action) => {
                        let (shift, fold) = match action.shift_with_fold() {
                            Some((target, fold)) => (Some(target), fold),
                            None => (None, FoldAction::None),
                        };
                        (shift, fold, action.reduce(), action.shift_reduce_order())
                    }
                    None => {
                        if HAS_CHAINS {
                            if let Some(step) = tables.chain_step(last_state, sub_offset as usize) {
                                if class.to_usize() == step.expected.to_usize() {
                                    self.plans.push_checked(GlrFeedPlan {
                                        shift: Some(step.target),
                                        next_sub_offset: step.next_offset,
                                        action: PlanAction::Shift(FoldAction::None),
                                        shift_reduce_order: ShiftReduceOrder::ReduceFirst,
                                    })?;
                                    return Ok(Some(entry_plan_id));
                                }
                            }
                        }
                        break;
                    }
                };

            if let Some(reduce_rules) = reduce {
                let mut reduce_iter = reduce_rules.to_iter();
                let reduce_len = reduce_iter.len();

                if reduce_len == 1 {
                    let rule_index = reduce_iter.next().unwrap().into_usize();
                    let plan_id = self.plans.len();
                    let reduction_id = self.reductions.len();

                    let (next_node_range, lhs, tokens_len, next_nonterm_shift) =
                        Self::simulate_planned_reduction(
                            pool,
                            tables,
                            extra_state_stack,
                            node_range,
                            rule_index,
                        )?;

                    if shift.is_some() {
                        fallback = Some((plan_id, reduction_id));
                    }
                    self.plans.push_checked(GlrFeedPlan {
                        shift,
                        next_sub_offset: 0,
                        action: PlanAction::Reduce(reduction_id),
                        shift_reduce_order,
                    })?;
                    self.reductions.push_checked(PlannedGlrReduction {
                        rule_index,
                        tokens_len,
                        lhs,
                        next_nonterm_shift,
                        next_plan: plan_id + 1,
                        next_sibling: None,
                    })?;

                    node_range = next_node_range;
                    sub_offset = 0;
                    continue;
                }

                if reduce_len > 0 {
                    let plan_id = self.plans.len();
                    self.plans.push_checked(GlrFeedPlan {
                        shift,
                        next_sub_offset: 0,
                        action: PlanAction::Shift(FoldAction::None),
                        shift_reduce_order,
                    })?;

                    let reduction_id = self.reductions.len();
                    if Data::HAS_SHARED_REDUCTIONS
                        && self.try_shared_reductions(
                            pool,
                            tables,
                            extra_state_stack,
                            &mut node_range,
                            reduce_rules,
                        )?
                    {
                        self.plans[plan_id].set_first_reduction(reduction_id);
                        if shift.is_some() {
                            fallback = Some((plan_id, reduction_id));
                        }
                        sub_offset = 0;
                        continue;
                    }

                    let mut first_reduction: Option<usize> = None;
                    let mut previous_reduction: Option<usize> = None;

                    while let Some(reduce_rule) = reduce_iter.next() {
                        let is_last = reduce_iter.len() == 0;
                        let rule_index = reduce_rule.into_usize();
                        let reduction_id = self.reductions.len();
                        let plan_checkpoint = self.plans.len();

                        let next_plan = if is_last {
                            // No remaining siblings need the pre-reduction stack, so reuse
                            // `extra_state_stack` in-place instead of cloning it.
                            let (next_node_range, lhs, tokens_len, next_nonterm_shift) =
                                Self::simulate_planned_reduction(
                                    pool,
                                    tables,
                                    extra_state_stack,
                                    node_range,
                                    rule_index,
                                )?;
                            self.reductions.push_checked(PlannedGlrReduction {
                                rule_index,
                                tokens_len,
                                lhs,
                                next_nonterm_shift,
                                next_plan: usize::MAX,
                                next_sibling: None,
                            })?;
                            self.plan_feed_impl::<HAS_CHAINS, Data, Tables>(
                                pool,
                                tables,
                                extra_state_stack,
                                next_node_range,
                                0,
                                class,
                            )?
                        } else {
                            let mut branch_extra_state_stack = self.take_extra_state_stack();
                            branch_extra_state_stack.try_reserve(extra_state_stack.len())?;
                            branch_extra_state_stack.extend_from_slice(extra_state_stack);
                            let (next_node_range, lhs, tokens_len, next_nonterm_shift) =
                                Self::simulate_planned_reduction(
                                    pool,
                                    tables,
                                    &mut branch_extra_state_stack,
                                    node_range,
                                    rule_index,
                                )?;
                            self.reductions.push_checked(PlannedGlrReduction {
                                rule_index,
                                tokens_len,
                                lhs,
                                next_nonterm_shift,
                                next_plan: usize::MAX,
                                next_sibling: None,
                            })?;
                            let next_plan = self.plan_feed_impl::<HAS_CHAINS, Data, Tables>(
                                pool,
                                tables,
                                &mut branch_extra_state_stack,
                                next_node_range,
                                0,
                                class,
                            )?;
                            self.put_extra_state_stack(branch_extra_state_stack)?;
                            next_plan
                        };

                        if let Some(next_plan) = next_plan {
                            self.reductions[reduction_id].next_plan = next_plan;

                            if let Some(previous_reduction) = previous_reduction {
                                self.reductions[previous_reduction].next_sibling =
                                    Some(reduction_id);
                            } else {
                                first_reduction = Some(reduction_id);
                            }
                            previous_reduction = Some(reduction_id);
                        } else {
                            self.plans.truncate(plan_checkpoint);
                            self.reductions.truncate(reduction_id);
                        }
                    }

                    if shift.is_none() && first_reduction.is_none() {
                        break;
                    } else {
                        if let Some(first) = first_reduction {
                            self.plans[plan_id].action = PlanAction::Reduce(first);
                        }
                        return Ok(Some(entry_plan_id));
                    }
                }
            }

            if shift.is_some() {
                self.plans.push_checked(GlrFeedPlan {
                    shift,
                    next_sub_offset: 0,
                    action: PlanAction::Shift(fold),
                    shift_reduce_order,
                })?;
                return Ok(Some(entry_plan_id));
            } else {
                break;
            }
        }
        Ok(if let Some((plan, reduction)) = fallback {
            self.plans.truncate(plan + 1);
            self.plans[plan].action = PlanAction::Shift(FoldAction::None);
            self.reductions.truncate(reduction);
            Some(entry_plan_id)
        } else {
            self.plans.truncate(entry_plan_id);
            self.reductions.truncate(entry_reduction_id);
            None
        })
    }

    // A reduce/reduce conflict with one stack transition can stay in the
    // iterative planning loop. Verify the whole cell before changing the stack:
    // even equal nonterminal indices can have distinct gotos in custom tables.
    #[inline(never)]
    fn try_shared_reductions<Data, Tables>(
        &mut self,
        pool: &NodePool<Data, StateIndex>,
        tables: &Tables,
        extra: &mut Vec<StateIndex, A>,
        range: &mut Option<NodeSubRange>,
        rules: &Tables::ReduceRules,
    ) -> AllocResult<bool>
    where
        Data: SemanticValue<NonTerm = NonTerm>,
        NonTerm: NonTerminal,
        StateIndex: Index,
        Tables: ParserTables<NonTerm = NonTerm, StateIndex = StateIndex>,
    {
        let mut rest = rules.to_iter();
        let first = tables.rule(rest.next().unwrap().into_usize());
        if !rest.clone().all(|id| {
            let rule = tables.rule(id.into_usize());
            rule.len == first.len && rule.lhs.to_usize() == first.lhs.to_usize()
        }) {
            return Ok(false);
        }

        let keep = extra.len().saturating_sub(first.len);
        let prefix = if first.len > extra.len() {
            // The entire extra stack would be consumed. Simulate the remainder
            // on the persistent stack without touching the original vector.
            Self::pop_simulated(
                pool,
                &mut Vec::new_in(*extra.allocator()),
                *range,
                first.len - extra.len(),
            )
        } else {
            *range
        };
        let base = Self::simulated_state(pool, &extra[..keep], prefix);
        let Some(target) = tables.shift_goto_nonterm(base, first.lhs) else {
            return Ok(false);
        };
        if !rest.all(|id| {
            let lhs = tables.rule(id.into_usize()).lhs;
            tables.shift_goto_nonterm(base, lhs).is_some_and(|other| {
                other.state.into_usize() == target.state.into_usize() && other.push == target.push
            })
        }) {
            return Ok(false);
        }

        self.reductions.try_reserve(rules.to_iter().len())?;
        extra.truncate(keep);
        extra.push_checked(target.state)?;
        *range = prefix;
        // Each action remains independently selectable, including on replay.
        // Only the plan for the same stack and lookahead is shared. Pruning
        // relinks the current conflict, and checkpoints retain rule IDs only.
        let mut iter = rules.to_iter();
        while let Some(id) = iter.next() {
            let rule_index = id.into_usize();
            self.reductions.push(PlannedGlrReduction {
                rule_index,
                tokens_len: first.len,
                lhs: tables.rule(rule_index).lhs,
                next_nonterm_shift: target,
                next_plan: self.plans.len(),
                next_sibling: (iter.len() != 0).then_some(self.reductions.len() + 1),
            });
        }
        Ok(true)
    }
}

#[cfg(test)]
mod tests {
    use alloc::vec;
    use std::collections::HashMap;

    use super::*;
    use crate::DefaultLocation;
    use crate::parser::table::{ArrayVec, ChainStep, RuleInfo, TermAction, TermActionRef};

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
    enum PlanTerm {
        A,
        B,
        Error,
        Eof,
        Start,
    }

    impl TerminalClass for PlanTerm {
        type Term = char;
        const ERROR: Self = PlanTerm::Error;
        const EOF: Self = PlanTerm::Eof;

        fn from_term(term: &Self::Term) -> Self {
            match term {
                'a' => PlanTerm::A,
                'b' => PlanTerm::B,
                _ => PlanTerm::Error,
            }
        }

        fn from_virtual_start(_branch_idx: u32) -> Self {
            PlanTerm::Start
        }

        fn to_usize(&self) -> usize {
            *self as usize
        }

        fn as_str(&self) -> &'static str {
            match self {
                PlanTerm::A => "'a'",
                PlanTerm::B => "'b'",
                PlanTerm::Error => "error",
                PlanTerm::Eof => "eof",
                PlanTerm::Start => "start",
            }
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
    enum PlanNonTerm {
        N0,
        N1,
        N2,
    }

    impl NonTerminal for PlanNonTerm {
        fn nonterm_type(&self) -> Option<crate::parser::nonterminal::NonTerminalType> {
            None
        }

        fn to_usize(&self) -> usize {
            // MockTables uses the full symbol as its goto key, even when indices collide.
            match self {
                Self::N0 => 0,
                Self::N1 | Self::N2 => 1,
            }
        }

        fn as_str(&self) -> &'static str {
            match self {
                PlanNonTerm::N0 => "N0",
                PlanNonTerm::N1 => "N1",
                PlanNonTerm::N2 => "N2",
            }
        }
    }

    #[derive(Debug, Clone)]
    struct PlanData;

    impl SemanticValue for PlanData {
        const HAS_SHARED_REDUCTIONS: bool = true;
        type Allocator = alloc::alloc::Global;
        type Term = char;
        type NonTerm = PlanNonTerm;
        type Location = DefaultLocation;
        type ReduceActionError = ();
        type UserData = ();

        fn new_empty() -> Self {
            PlanData
        }

        fn new_terminal(
            _term: Self::Term,
            _: Self::Allocator,
        ) -> crate::parser::allocation::AllocResult<Self> {
            Ok(PlanData)
        }

        fn reduce_action(
            _data_stack: &mut Vec<Self>,
            _location_stack: &mut Vec<Self::Location>,
            _push_data: bool,
            _rule_index: usize,
            _lookahead: &crate::TerminalSymbol<Self::Term>,
            _userdata: &mut Self::UserData,
            _location0: &mut Self::Location,
        ) -> Result<(), crate::parser::Failure<Self::ReduceActionError>> {
            Ok(())
        }
    }

    struct MockTables {
        actions: HashMap<(usize, PlanTerm), TermAction<ArrayVec<u16, 4>, u16>>,
        gotos: HashMap<(usize, PlanNonTerm), ShiftTarget<u16>>,
        chains: HashMap<(usize, usize), ChainStep<PlanTerm, u16>>,
        rules: Vec<RuleInfo<PlanNonTerm>>,
        state_count: usize,
    }

    impl MockTables {
        fn new(state_count: usize) -> Self {
            Self {
                actions: HashMap::new(),
                gotos: HashMap::new(),
                chains: HashMap::new(),
                rules: Vec::new(),
                state_count,
            }
        }
    }

    impl ParserTables for MockTables {
        type TermClass = PlanTerm;
        type NonTerm = PlanNonTerm;
        type ReduceRules = ArrayVec<u16, 4>;
        type StateIndex = u16;

        fn term_action(
            &self,
            state: usize,
            class: Self::TermClass,
        ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
            self.actions
                .get(&(state, class))
                .map(|action| match action {
                    TermAction::Shift(target) => TermActionRef::Shift(*target),
                    TermAction::ShiftFold(_) => unreachable!(),
                    TermAction::Reduce(rules) => TermActionRef::Reduce(rules),
                    TermAction::ReduceThenShift(target, rules) => {
                        TermActionRef::ReduceThenShift(*target, rules)
                    }
                    TermAction::ShiftThenReduce(target, rules) => {
                        TermActionRef::ShiftThenReduce(*target, rules)
                    }
                })
        }

        fn shift_goto_nonterm(
            &self,
            state: usize,
            nonterm: Self::NonTerm,
        ) -> Option<ShiftTarget<Self::StateIndex>> {
            self.gotos.get(&(state, nonterm)).copied()
        }

        fn is_accept(&self, _state: usize) -> bool {
            false
        }

        fn chain_step(
            &self,
            state: usize,
            offset: usize,
        ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
            self.chains.get(&(state, offset)).copied()
        }

        fn expected_shift_term(&self, _state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
            core::iter::empty()
        }

        fn expected_shift_nonterm(
            &self,
            _state: usize,
        ) -> impl Iterator<Item = Self::NonTerm> + '_ {
            core::iter::empty()
        }

        fn expected_reduce_rule(&self, _state: usize) -> impl Iterator<Item = impl Index> + '_ {
            core::iter::empty::<u16>()
        }

        fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm> {
            &self.rules[rule]
        }

        fn state_count(&self) -> usize {
            self.state_count
        }

        fn rule_count(&self) -> usize {
            self.rules.len()
        }
    }

    fn single_rule(rule: u16) -> ArrayVec<u16, 4> {
        let mut v = ArrayVec::new();
        v.push(rule);
        v
    }

    fn two_rules(r0: u16, r1: u16) -> ArrayVec<u16, 4> {
        let mut v = ArrayVec::new();
        v.push(r0);
        v.push(r1);
        v
    }

    #[test]
    fn deep_linear_reduction_chain_runs_iteratively_without_stack_cloning() {
        // Right-recursive-like chain of `DEPTH` single-rule reductions (each popping 2 states
        // and pushing state 2), terminating with a shift once the base state 0 is reached.
        const DEPTH: usize = 4096;
        let mut tables = MockTables::new(4);
        // Rule 0: N0 -> len 2
        tables.rules.push(RuleInfo {
            lhs: PlanNonTerm::N0,
            len: 2,
        });
        // State 1 (pushed DEPTH times) reduces rule 0 on Eof; state 2 also reduces rule 0 on Eof;
        // goto(1, N0) = 2, goto(0, N0) = 3; state 3 shifts Eof to 3.
        tables
            .actions
            .insert((1, PlanTerm::Eof), TermAction::Reduce(single_rule(0)));
        tables
            .actions
            .insert((2, PlanTerm::Eof), TermAction::Reduce(single_rule(0)));
        tables.actions.insert(
            (3, PlanTerm::Eof),
            TermAction::Shift(ShiftTarget::new(3, true)),
        );
        tables
            .gotos
            .insert((1, PlanNonTerm::N0), ShiftTarget::new(2, false));
        tables
            .gotos
            .insert((0, PlanNonTerm::N0), ShiftTarget::new(3, false));

        // Stack has DEPTH+1 copies of state 1 so rule 0 reduces DEPTH times:
        // DEPTH+1 -> DEPTH -> ... -> 2 -> 0 + goto(0, N0)=3.
        let mut extra_state_stack = vec![1u16; DEPTH + 1];
        let pool = NodePool::<PlanData, u16>::default();
        let mut container = FeedPlanContainer::<PlanNonTerm, u16>::default();

        let root = container
            .plan_feed(
                &pool,
                &tables,
                &mut extra_state_stack,
                None,
                0,
                PlanTerm::Eof,
            )
            .unwrap()
            .expect("deep linear chain should succeed");

        assert_eq!(root, 0);
        assert_eq!(container.plans.len(), DEPTH + 1);
        assert_eq!(container.reductions.len(), DEPTH);
        // No auxiliary stacks were ever needed because there were no branch points.
        assert!(container.extra_state_stacks.is_empty());

        for i in 0..DEPTH {
            let plan = container.plans[i];
            assert!(plan.shift.is_none());
            assert_eq!(plan.first_reduction(), Some(i));
            assert_eq!(plan.next_sub_offset, 0);

            let red = container.reductions[i];
            assert_eq!(red.rule_index, 0);
            assert_eq!(red.tokens_len, 2);
            assert_eq!(red.lhs, PlanNonTerm::N0);
            assert_eq!(red.next_plan, i + 1);
            assert_eq!(red.next_sibling, None);
        }

        let terminal_plan = container.plans[DEPTH];
        assert_eq!(terminal_plan.shift, Some(ShiftTarget::new(3, true)));
        assert_eq!(terminal_plan.first_reduction(), None);
        assert_eq!(terminal_plan.next_sub_offset, 0);
    }

    #[test]
    fn recursive_conflicts_share_one_plan_per_depth() {
        const DEPTH: usize = 8;
        let mut tables = MockTables::new(4);
        tables.rules = vec![
            RuleInfo {
                lhs: PlanNonTerm::N0,
                len: 2
            };
            3
        ];
        for state in [1, 2] {
            tables.actions.insert(
                (state, PlanTerm::Eof),
                TermAction::Reduce([2, 0, 1].into_iter().collect()),
            );
        }
        tables
            .gotos
            .insert((1, PlanNonTerm::N0), ShiftTarget::new(2, false));
        tables
            .gotos
            .insert((0, PlanNonTerm::N0), ShiftTarget::new(3, false));
        let shift = ShiftTarget::new(3, true);
        tables
            .actions
            .insert((3, PlanTerm::Eof), TermAction::Shift(shift));

        let pool = NodePool::<PlanData, u16>::default();
        let mut plans = FeedPlanContainer::<PlanNonTerm, u16>::default();
        let mut stack = vec![1; DEPTH + 1];
        let root = plans
            .plan_feed(&pool, &tables, &mut stack, None, 0, PlanTerm::Eof)
            .unwrap();
        assert_eq!(root, Some(0));
        assert!(plans.extra_state_stacks.is_empty());
        assert_eq!(plans.plans.len(), DEPTH + 1);
        assert_eq!(plans.reductions.len(), DEPTH * 3);
        for depth in 0..DEPTH {
            let mut edge = plans.plans[depth].first_reduction();
            for rule in [2, 0, 1] {
                let r = plans.reductions[edge.unwrap()];
                assert_eq!((r.rule_index, r.next_plan), (rule, depth + 1));
                edge = r.next_sibling;
            }
            assert!(edge.is_none());
        }
        assert_eq!(plans.plans[DEPTH].shift, Some(shift));
    }

    #[test]
    fn dead_shared_suffix_rolls_back_to_the_nearest_shift() {
        let mut tables = MockTables::new(5);
        tables.rules = vec![
            RuleInfo {
                lhs: PlanNonTerm::N0,
                len: 0
            };
            2
        ];
        tables
            .gotos
            .insert((1, PlanNonTerm::N0), ShiftTarget::new(2, false));
        tables
            .gotos
            .insert((2, PlanNonTerm::N0), ShiftTarget::new(3, false));
        let shift = ShiftTarget::new(4, true);
        let rules = two_rules(0, 1);
        let pool = NodePool::<PlanData, u16>::default();
        let mut plans = FeedPlanContainer::<PlanNonTerm, u16>::default();
        for (action, order) in [
            (TermAction::Reduce(rules.clone()), None),
            (
                TermAction::ReduceThenShift(shift, rules.clone()),
                Some(ShiftReduceOrder::ReduceFirst),
            ),
            (
                TermAction::ShiftThenReduce(shift, rules.clone()),
                Some(ShiftReduceOrder::ShiftFirst),
            ),
        ] {
            tables.actions.insert((1, PlanTerm::A), action);
            tables
                .actions
                .insert((2, PlanTerm::A), TermAction::Reduce(rules.clone()));
            let root = plans
                .plan_feed(&pool, &tables, &mut vec![1], None, 0, PlanTerm::A)
                .unwrap();
            assert_eq!(root, order.map(|_| 0));
            assert!(plans.reductions.is_empty());
            assert_eq!(plans.plans.len(), usize::from(order.is_some()));
            if let Some(order) = order {
                let plan = plans.plans[0];
                assert_eq!(plan.shift, Some(shift));
                assert_eq!(plan.shift_reduce_order, order);
                assert!(plan.first_reduction().is_none());
            }
        }
    }

    #[test]
    fn equal_numeric_lhs_indices_do_not_override_different_gotos() {
        let mut tables = MockTables::new(5);
        for lhs in [PlanNonTerm::N1, PlanNonTerm::N2] {
            tables.rules.push(RuleInfo { lhs, len: 1 });
        }
        let rules = two_rules(0, 1);
        let pool = NodePool::<PlanData, u16>::default();
        let mut plans = FeedPlanContainer::<PlanNonTerm, u16>::default();
        tables
            .gotos
            .insert((0, PlanNonTerm::N1), ShiftTarget::new(2, false));
        for other in [ShiftTarget::new(3, false), ShiftTarget::new(2, true)] {
            tables.gotos.insert((0, PlanNonTerm::N2), other);
            let mut stack = vec![0, 1];
            assert!(
                !plans
                    .try_shared_reductions(&pool, &tables, &mut stack, &mut None, &rules)
                    .unwrap()
            );
            assert_eq!(stack, [0, 1]);
            assert!(plans.reductions.is_empty());
        }

        // Identical transitions permit sharing, but the edges still carry
        // the original symbols for tree construction and semantic actions.
        tables
            .gotos
            .insert((0, PlanNonTerm::N2), ShiftTarget::new(2, false));
        let mut stack = vec![0, 1];
        assert!(
            plans
                .try_shared_reductions(&pool, &tables, &mut stack, &mut None, &rules)
                .unwrap()
        );
        assert_eq!(stack, [0, 2]);
        assert_eq!(plans.reductions[0].lhs, PlanNonTerm::N1);
        assert_eq!(plans.reductions[1].lhs, PlanNonTerm::N2);
    }

    #[test]
    fn linear_chain_rolls_back_on_no_action_and_chain_mismatch() {
        let mut tables = MockTables::new(5);
        tables.rules.push(RuleInfo {
            lhs: PlanNonTerm::N0,
            len: 1,
        });
        // Stack [3, 1]: state 1 reduces rule 0 -> goto(3, N0) = 2 (NoAction on A).
        // Stack [4, 1]: state 1 reduces rule 0 -> goto(4, N0) = 4 (chain expecting A, next_offset=2).
        tables
            .actions
            .insert((1, PlanTerm::A), TermAction::Reduce(single_rule(0)));
        tables
            .actions
            .insert((1, PlanTerm::B), TermAction::Reduce(single_rule(0)));
        tables
            .gotos
            .insert((3, PlanNonTerm::N0), ShiftTarget::new(2, false));
        tables
            .gotos
            .insert((4, PlanNonTerm::N0), ShiftTarget::new(4, false));
        tables.chains.insert(
            (4, 0),
            ChainStep {
                expected: PlanTerm::A,
                target: ShiftTarget::new(4, false),
                next_offset: 2,
            },
        );

        let pool = NodePool::<PlanData, u16>::default();
        let mut container = FeedPlanContainer::<PlanNonTerm, u16>::default();

        // Linear reduction ending in NoAction rolls back completely.
        let mut extra = vec![3u16, 1u16];
        let plan = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::A)
            .unwrap();
        assert_eq!(plan, None);
        assert!(container.plans.is_empty());
        assert!(container.reductions.is_empty());

        // Linear reduction ending in chain_step mismatch rolls back completely.
        let mut extra = vec![4u16, 1u16];
        let plan = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::B)
            .unwrap();
        assert_eq!(plan, None);
        assert!(container.plans.is_empty());
        assert!(container.reductions.is_empty());

        // Linear reduction ending in chain_step match preserves next_sub_offset.
        let mut extra = vec![4u16, 1u16];
        let plan = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::A)
            .unwrap()
            .expect("chain step match after linear reduction should succeed");
        assert_eq!(plan, 0);
        assert_eq!(container.plans.len(), 2);
        assert_eq!(container.reductions.len(), 1);
        assert_eq!(container.plans[0].first_reduction(), Some(0));
        assert_eq!(container.reductions[0].next_plan, 1);
        assert_eq!(container.plans[1].shift, Some(ShiftTarget::new(4, false)));
        assert_eq!(container.plans[1].next_sub_offset, 2);
        assert_eq!(container.plans[1].first_reduction(), None);
    }

    #[test]
    fn linear_chain_into_branch_point_preserves_siblings_and_rollback() {
        let mut tables = MockTables::new(8);
        // Rule 0: N0 -> len 1 (linear prefix step)
        tables.rules.push(RuleInfo {
            lhs: PlanNonTerm::N0,
            len: 1,
        });
        // Rule 1: N1 -> len 1 (branch alternative 1)
        tables.rules.push(RuleInfo {
            lhs: PlanNonTerm::N1,
            len: 1,
        });
        // Rule 2: N2 -> len 1 (branch alternative 2)
        tables.rules.push(RuleInfo {
            lhs: PlanNonTerm::N2,
            len: 1,
        });
        // Rule 3: N0 -> len 2 (reduces inside branch alternative 2)
        tables.rules.push(RuleInfo {
            lhs: PlanNonTerm::N0,
            len: 2,
        });

        // Stack [0, 5, 1]:
        // - State 1 reduces rule 0 (linear, len 1) -> top=5 -> goto(5, N0) = 2.
        // - State 2 has reduce/reduce conflict [1, 2]:
        //   - On A: rule 1 -> goto(5, N1) = 3 (NoAction);
        //           rule 2 -> goto(5, N2) = 4 (ShiftThenReduce(5, [3])) -> rule 3 -> goto(0, N0) = 6 (Shift 7).
        //   - On B: both rule 1 and rule 2 lead to NoAction -> entire linear prefix rolls back.
        //   - On Eof: both rule 1 (state 3 shifts 7) and rule 2 (state 4 shifts 6) succeed -> linked siblings.
        tables
            .actions
            .insert((1, PlanTerm::A), TermAction::Reduce(single_rule(0)));
        tables
            .actions
            .insert((1, PlanTerm::B), TermAction::Reduce(single_rule(0)));
        tables
            .actions
            .insert((1, PlanTerm::Eof), TermAction::Reduce(single_rule(0)));
        tables
            .actions
            .insert((2, PlanTerm::A), TermAction::Reduce(two_rules(1, 2)));
        tables
            .actions
            .insert((2, PlanTerm::B), TermAction::Reduce(two_rules(1, 2)));
        tables
            .actions
            .insert((2, PlanTerm::Eof), TermAction::Reduce(two_rules(1, 2)));
        tables.actions.insert(
            (3, PlanTerm::Eof),
            TermAction::Shift(ShiftTarget::new(7, true)),
        );
        tables.actions.insert(
            (4, PlanTerm::A),
            TermAction::ShiftThenReduce(ShiftTarget::new(5, false), single_rule(3)),
        );
        tables.actions.insert(
            (4, PlanTerm::Eof),
            TermAction::Shift(ShiftTarget::new(6, true)),
        );
        tables.actions.insert(
            (6, PlanTerm::A),
            TermAction::Shift(ShiftTarget::new(7, false)),
        );

        tables
            .gotos
            .insert((5, PlanNonTerm::N0), ShiftTarget::new(2, false));
        tables
            .gotos
            .insert((5, PlanNonTerm::N1), ShiftTarget::new(3, false));
        tables
            .gotos
            .insert((5, PlanNonTerm::N2), ShiftTarget::new(4, false));
        tables
            .gotos
            .insert((0, PlanNonTerm::N0), ShiftTarget::new(6, false));

        let pool = NodePool::<PlanData, u16>::default();
        let mut container = FeedPlanContainer::<PlanNonTerm, u16>::default();

        // Failing branch point rolls back the linear prefix too.
        let mut extra = vec![0u16, 5u16, 1u16];
        let plan = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::B)
            .unwrap();
        assert_eq!(plan, None);
        assert!(container.plans.is_empty());
        assert!(container.reductions.is_empty());

        // Succeeding branch point preserves linear prefix, prunes failing sibling, and keeps
        // shift_reduce_order on the nested shift/reduce node.
        let mut extra = vec![0u16, 5u16, 1u16];
        let root = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::A)
            .unwrap()
            .expect("branch point after linear prefix should succeed");
        assert_eq!(root, 0);

        // Plan 0: linear reduction (rule 0) -> Plan 1
        let p0 = container.plans[0];
        assert_eq!(p0.shift, None);
        let r0_id = p0.first_reduction().unwrap();
        let r0 = container.reductions[r0_id];
        assert_eq!(r0.rule_index, 0);
        assert_eq!(r0.next_sibling, None);
        assert_eq!(r0.next_plan, 1);

        // Plan 1: branch point where rule 1 failed and rule 2 succeeded -> Plan 2
        let p1 = container.plans[1];
        assert_eq!(p1.shift, None);
        let r2_id = p1.first_reduction().unwrap();
        let r2 = container.reductions[r2_id];
        assert_eq!(r2.rule_index, 2);
        assert_eq!(r2.next_sibling, None);

        // Plan 2: ShiftThenReduce(shift=5, reduce=[3]) -> Plan 3 (Shift 7)
        let p2 = container.plans[r2.next_plan];
        assert_eq!(p2.shift, Some(ShiftTarget::new(5, false)));
        assert_eq!(p2.shift_reduce_order, ShiftReduceOrder::ShiftFirst);
        let r3_id = p2.first_reduction().unwrap();
        let r3 = container.reductions[r3_id];
        assert_eq!(r3.rule_index, 3);
        assert_eq!(r3.tokens_len, 2);
        assert_eq!(r3.next_sibling, None);

        let p3 = container.plans[r3.next_plan];
        assert_eq!(p3.shift, Some(ShiftTarget::new(7, false)));
        assert_eq!(p3.first_reduction(), None);

        // Both siblings succeeding after linear prefix links `next_sibling` properly.
        let mut extra = vec![0u16, 5u16, 1u16];
        let root = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::Eof)
            .unwrap()
            .expect("two succeeding siblings after linear prefix should succeed");
        assert_eq!(root, 0);
        let branch_plan = container.plans
            [container.reductions[container.plans[0].first_reduction().unwrap()].next_plan];
        let sib1_id = branch_plan.first_reduction().unwrap();
        let sib1 = container.reductions[sib1_id];
        assert_eq!(sib1.rule_index, 1);
        assert_eq!(
            container.plans[sib1.next_plan].shift,
            Some(ShiftTarget::new(7, true))
        );
        let sib2_id = sib1.next_sibling.unwrap();
        let sib2 = container.reductions[sib2_id];
        assert_eq!(sib2.rule_index, 2);
        assert_eq!(sib2.next_sibling, None);
        assert_eq!(
            container.plans[sib2.next_plan].shift,
            Some(ShiftTarget::new(6, true))
        );
    }

    #[test]
    fn plan_feed_empty_reduction_failing_last_sibling_and_shift_reduce_fallback() {
        // Rules:
        //   0: N0 -> (empty, len 0)
        //   1: N1 -> len 1 (succeeds on 'a')
        //   2: N2 -> len 1 (fails on 'a' via linear prefix into dead state 9)
        //   3: N2 -> len 1 (linear prefix step 2 -> dead state 9)
        let mut tables = MockTables::new(10);
        tables.rules = vec![
            RuleInfo {
                lhs: PlanNonTerm::N0,
                len: 0,
            },
            RuleInfo {
                lhs: PlanNonTerm::N1,
                len: 1,
            },
            RuleInfo {
                lhs: PlanNonTerm::N2,
                len: 1,
            },
            RuleInfo {
                lhs: PlanNonTerm::N2,
                len: 2,
            },
        ];

        // State 1 on 'a': empty reduction (rule 0) -> goto(1, N0) = state 2.
        // State 2 on 'a': Reduce([1, 2]) where sibling 1 succeeds (goto(1, N1)=3 -> shift 7),
        // and final sibling 2 runs a failing linear chain (goto(1, N2)=4 -> rule 3 -> goto(1, N2)=9 -> None).
        tables
            .actions
            .insert((1, PlanTerm::A), TermAction::Reduce(single_rule(0)));
        tables
            .actions
            .insert((2, PlanTerm::A), TermAction::Reduce(two_rules(1, 2)));
        tables.actions.insert(
            (3, PlanTerm::A),
            TermAction::Shift(ShiftTarget::new(7, true)),
        );
        tables
            .actions
            .insert((4, PlanTerm::A), TermAction::Reduce(single_rule(3)));

        // State 5 on 'b': ReduceThenShift (ReduceFirst) where the sole reduction (rule 2)
        // mutates `extra_state_stack` in-place and fails, leaving only the shift alternative.
        tables.actions.insert(
            (5, PlanTerm::B),
            TermAction::ReduceThenShift(ShiftTarget::new(8, false), single_rule(2)),
        );
        // State 6 on 'b': ShiftThenReduce (ShiftFirst) with the same failing sole reduction.
        tables.actions.insert(
            (6, PlanTerm::B),
            TermAction::ShiftThenReduce(ShiftTarget::new(8, true), single_rule(2)),
        );

        tables
            .gotos
            .insert((1, PlanNonTerm::N0), ShiftTarget::new(2, false));
        tables
            .gotos
            .insert((1, PlanNonTerm::N1), ShiftTarget::new(3, false));
        tables
            .gotos
            .insert((1, PlanNonTerm::N2), ShiftTarget::new(4, false));
        tables
            .gotos
            .insert((0, PlanNonTerm::N2), ShiftTarget::new(9, false));

        let pool = NodePool::<PlanData, u16>::default();
        let mut container = FeedPlanContainer::<PlanNonTerm, u16>::default();

        // 1. Empty reduction followed by failing final sibling truncates dead arena entries cleanly.
        let mut extra = vec![0u16, 1u16];
        let root = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::A)
            .unwrap()
            .expect("empty reduction + surviving first sibling should succeed");
        assert_eq!(root, 0);
        assert_eq!(container.plans.len(), 3);
        assert_eq!(container.reductions.len(), 2);
        let r0 = container.reductions[container.plans[0].first_reduction().unwrap()];
        assert_eq!(r0.rule_index, 0);
        assert_eq!(r0.tokens_len, 0);
        let r1 = container.reductions[container.plans[r0.next_plan].first_reduction().unwrap()];
        assert_eq!(r1.rule_index, 1);
        assert_eq!(r1.next_sibling, None);
        assert_eq!(
            container.plans[r1.next_plan].shift,
            Some(ShiftTarget::new(7, true))
        );

        // 2. ReduceThenShift (ReduceFirst) fallback to shift after failing in-place last reduction.
        let mut extra = vec![0u16, 5u16];
        let root = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::B)
            .unwrap()
            .expect("ReduceThenShift should keep shift when sole reduction fails");
        assert_eq!(root, 0);
        assert_eq!(container.plans.len(), 1);
        assert!(container.reductions.is_empty());
        assert_eq!(container.plans[0].shift, Some(ShiftTarget::new(8, false)));
        assert_eq!(container.plans[0].first_reduction(), None);
        assert_eq!(
            container.plans[0].shift_reduce_order,
            ShiftReduceOrder::ReduceFirst
        );

        // 3. ShiftThenReduce (ShiftFirst) fallback to shift after failing in-place last reduction.
        let mut extra = vec![0u16, 6u16];
        let root = container
            .plan_feed(&pool, &tables, &mut extra, None, 0, PlanTerm::B)
            .unwrap()
            .expect("ShiftThenReduce should keep shift when sole reduction fails");
        assert_eq!(root, 0);
        assert_eq!(container.plans.len(), 1);
        assert!(container.reductions.is_empty());
        assert_eq!(container.plans[0].shift, Some(ShiftTarget::new(8, true)));
        assert_eq!(container.plans[0].first_reduction(), None);
        assert_eq!(
            container.plans[0].shift_reduce_order,
            ShiftReduceOrder::ShiftFirst
        );
    }
}
