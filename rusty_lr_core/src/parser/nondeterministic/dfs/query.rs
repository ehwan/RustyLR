//! Read-only LR simulation for lookahead queries. A query needs the states
//! reachable after a shift, without the ordered execution plan used by DFS.
use super::*;
use alloc::alloc::Allocator;

// A replay often stays deterministic for the entire buffered suffix. Move
// that stack from token to token without hashing its growing prefix.
struct SimFrontier<I, A: Allocator> {
    first: Option<SimStack<I, A>>,
    others: Frontier<SimStack<I, A>, A>,
}

impl<I: Index, A: Allocator + Copy> SimFrontier<I, A> {
    fn new(allocator: A) -> Self {
        Self {
            first: None,
            others: empty_frontier(allocator),
        }
    }

    fn insert(&mut self, stack: SimStack<I, A>) -> AllocResult<()> {
        match &self.first {
            None => self.first = Some(stack),
            Some(first) if first != &stack => {
                self.others
                    .try_reserve(1)
                    .map_err(|_| crate::parser::AllocationError)?;
                self.others.insert(stack);
            }
            _ => {}
        }
        Ok(())
    }

    fn into_stacks(self) -> impl Iterator<Item = SimStack<I, A>> {
        self.first.into_iter().chain(self.others)
    }
}

enum Query<'a, I, N, A: Allocator> {
    CanShift,
    Expected(&'a mut Vec<N, A>),
    Replay(&'a mut SimFrontier<I, A>),
}

impl<I, A: Allocator> SimStack<I, A> {
    fn empty(allocator: A) -> Self {
        Self {
            node_range: None,
            extra: Vec::new_in(allocator),
            sub_offset: 0,
        }
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = I>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    I: Index,
    const N: usize,
    const L: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, I, N, L, Store>
{
    fn query_root(&self, node: NodeId) -> SimStack<I, Data::Allocator> {
        SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::node_subrange(
                &self.pool, node,
            ),
            extra: Vec::new_in(self.allocator),
            sub_offset: self.pool.sub_offset(node),
        }
    }

    fn query_state(&self, stack: &SimStack<I, Data::Allocator>) -> usize {
        FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::simulated_state(
            &self.pool,
            &stack.extra,
            stack.node_range,
        )
    }

    fn query_reduce(
        &self,
        stack: &mut SimStack<I, Data::Allocator>,
        rule: usize,
    ) -> AllocResult<()> {
        stack.node_range =
            FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::simulate_planned_reduction(
                &self.pool,
                self.tables,
                &mut stack.extra,
                stack.node_range,
                rule,
            )?
            .0;
        stack.sub_offset = 0;
        Ok(())
    }

    // The grammar excludes reduction cycles for a *single* lookahead.
    // Switching classes mid-path would invalidate that guarantee. Reuse
    // the current stack for forced reductions, saving only real siblings.
    fn simulate_lookahead(
        &self,
        stack: &mut SimStack<I, Data::Allocator>,
        class: P::TermClass,
        mut query: Query<'_, I, P::NonTerm, Data::Allocator>,
    ) -> AllocResult<bool> {
        let mut pending = Vec::new_in(self.allocator);
        let mut forks = empty_frontier(self.allocator);
        let mut shifted = false;
        loop {
            let state = self.query_state(stack);
            let action = self.tables.term_action(state, class);
            let reductions = action.and_then(TermActionRef::reduce);
            let shift = if let Some(action) = action {
                action
                    .shift_with_fold()
                    .map(|(target, fold)| (target, fold, 0))
            } else {
                self.tables
                    .chain_step(state, stack.sub_offset as usize)
                    .filter(|step| step.expected.to_usize() == class.to_usize())
                    .map(|step| (step.target, FoldAction::None, step.next_offset))
            };

            if let Some((target, fold, offset)) = shift {
                shifted = true;
                match &mut query {
                    Query::CanShift => return Ok(true),
                    Query::Expected(_) => {}
                    Query::Replay(out) => {
                        let mut next = if reductions.is_some() {
                            stack.try_copy()?
                        } else {
                            core::mem::replace(stack, SimStack::empty(self.allocator))
                        };
                        match fold {
                            FoldAction::AppendLoop { pop_extra, .. }
                            | FoldAction::AppendEmptyLoop { pop_extra, .. } => {
                                next.node_range = FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::pop_simulated(
                                    &self.pool, &mut next.extra, next.node_range, pop_extra as usize,
                                );
                            }
                            _ => next.extra.push_checked(target.state)?,
                        }
                        next.sub_offset = offset;
                        out.insert(next)?;
                    }
                }
            }

            // Different derivations can rejoin at the same reduce/reduce
            // conflict. The suffix from there has identical CFG behavior.
            // Only memoize forks, so a long forced path stays linear.
            let mut rules = reductions.map(ReduceRules::to_iter);
            if rules.as_ref().is_some_and(|r| r.len() > 1) {
                if forks.contains(&*stack) {
                    rules = None;
                } else {
                    forks
                        .try_reserve(1)
                        .map_err(|_| crate::parser::AllocationError)?;
                    forks.insert(stack.try_copy()?);
                }
            }
            let mut rules = rules.into_iter().flatten();
            let rule = if let Some(first) = rules.next() {
                for other in rules {
                    pending.push_checked((stack.try_copy()?, other.into_usize()))?;
                }
                first.into_usize()
            } else if let Some((saved, rule)) = pending.pop() {
                *stack = saved;
                rule
            } else {
                return Ok(shifted);
            };
            self.query_reduce(stack, rule)?;
            if let Query::Expected(nonterms) = &mut query {
                for symbol in self.tables.expected_shift_nonterm(self.query_state(stack)) {
                    nonterms.push_checked(symbol)?;
                }
            }
        }
    }

    // Recovery tries the deepest prefix that can shift the synthetic error
    // token. Failed reductions must leave the next prefix available.
    fn query_recovery(
        &self,
        mut stack: SimStack<I, Data::Allocator>,
        mut out: Option<&mut SimFrontier<I, Data::Allocator>>,
    ) -> AllocResult<bool> {
        let error = P::TermClass::ERROR;
        while stack.node_range.is_some() || !stack.extra.is_empty() {
            let state = self.query_state(&stack);
            if self.tables.term_action(state, error).is_some() || self.tables.is_chain_state(state)
            {
                let mode = match out.as_deref_mut() {
                    Some(frontier) => Query::Replay(frontier),
                    None => Query::CanShift,
                };
                if self.simulate_lookahead(&mut stack.try_copy()?, error, mode)? {
                    return Ok(true);
                }
            }
            stack.node_range = FeedPlanContainer::<P::NonTerm, I, Data::Allocator>::pop_simulated(
                &self.pool,
                &mut stack.extra,
                stack.node_range,
                1,
            );
            stack.sub_offset = stack.sub_offset.saturating_sub(1);
        }
        Ok(false)
    }

    fn simulate_checkpoint_to_current(
        &self,
        cp: &Checkpoint<Data::UserData, I, Data::Location, N>,
    ) -> AllocResult<SimFrontier<I, Data::Allocator>> {
        let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
        let recovering = !matches!(cp.kind, CheckpointKind::PendingActions { .. });
        let mut frontier = SimFrontier::new(self.allocator);
        match &cp.kind {
            CheckpointKind::PendingActions {
                remaining_reduces,
                pending_shift,
            }
            | CheckpointKind::PendingErrorActions {
                remaining_reduces,
                pending_shift,
                ..
            } => {
                let lookahead = if recovering {
                    P::TermClass::ERROR
                } else {
                    class
                };
                for &rule in remaining_reduces.iter().rev() {
                    let mut stack = self.query_root(cp.node);
                    self.query_reduce(&mut stack, rule)?;
                    self.simulate_lookahead(&mut stack, lookahead, Query::Replay(&mut frontier))?;
                }
                if let Some(shift) = pending_shift {
                    let mut stack = self.query_root(cp.node);
                    stack.extra.push_checked(shift.state)?;
                    stack.sub_offset = 0;
                    frontier.insert(stack)?;
                }
            }
            CheckpointKind::PanicRecovery => {
                self.query_recovery(self.query_root(cp.node), Some(&mut frontier))?;
            }
        }

        // A recovery shift retries the offending terminal once. Only that
        // retry can absorb an unshiftable token and keep the original stack.
        let start = if recovering {
            cp.input_index
        } else {
            cp.input_index + 1
        };
        for idx in start..self.next_input_index {
            if frontier.first.is_none() {
                break;
            }
            let class = self.input_buffer[idx - self.buffer_start_index].class;
            let mut next = SimFrontier::new(self.allocator);
            for mut stack in frontier.into_stacks() {
                if recovering && idx == cp.input_index {
                    if !self.simulate_lookahead(
                        &mut stack.try_copy()?,
                        class,
                        Query::Replay(&mut next),
                    )? {
                        next.insert(stack)?;
                    }
                } else {
                    self.simulate_lookahead(&mut stack, class, Query::Replay(&mut next))?;
                }
            }
            frontier = next;
        }
        Ok(frontier)
    }

    // Check the active branch first. Boolean queries can often answer
    // without replaying a single checkpoint.
    fn any_query_stack(
        &self,
        mut test: impl FnMut(SimStack<I, Data::Allocator>) -> AllocResult<bool>,
    ) -> AllocResult<bool> {
        let Some(active) = &self.active else {
            return Ok(false);
        };
        if test(self.query_root(active.node))? {
            return Ok(true);
        }
        for cp in self.checkpoints.iter().rev() {
            for stack in self.simulate_checkpoint_to_current(cp)?.into_stacks() {
                if test(stack)? {
                    return Ok(true);
                }
            }
        }
        Ok(false)
    }

    fn can_feed_class(&self, class: P::TermClass) -> AllocResult<bool> {
        self.any_query_stack(|mut stack| {
            // Reuse the scratch allocation on repeated active-branch queries.
            if stack.extra.is_empty() {
                let mut spare = self.query_scratch.borrow_mut();
                spare.clear();
                core::mem::swap(&mut stack.extra, &mut spare);
                let result = self.simulate_lookahead(&mut stack, class, Query::CanShift);
                core::mem::swap(&mut stack.extra, &mut spare);
                result
            } else {
                self.simulate_lookahead(&mut stack, class, Query::CanShift)
            }
        })
    }

    fn expected_from_stack(
        &self,
        stack: SimStack<I, Data::Allocator>,
        terms: &mut Vec<P::TermClass, Data::Allocator>,
        mut nonterms: Option<&mut Vec<P::NonTerm, Data::Allocator>>,
    ) -> AllocResult<()> {
        let state = self.query_state(&stack);
        if let Some(step) = self.tables.chain_step(state, stack.sub_offset as usize) {
            return terms.push_checked(step.expected);
        }
        if let Some(out) = &mut nonterms {
            for symbol in self.tables.expected_shift_nonterm(state) {
                out.push_checked(symbol)?;
            }
        }

        let mut trial = SimStack::empty(self.allocator);
        for class in self.tables.action_terminals(state) {
            // A caller cannot feed the synthetic recovery symbol.
            if nonterms.is_none() && class.to_usize() == P::TermClass::ERROR.to_usize() {
                continue;
            }
            // A pure shift needs no copy of a potentially long replay stack.
            if self.tables.reduce(state, class).is_none() {
                terms.push_checked(class)?;
                continue;
            }
            trial.node_range = stack.node_range;
            trial.sub_offset = stack.sub_offset;
            trial.extra.clear();
            trial.extra.try_reserve(stack.extra.len())?;
            trial.extra.extend_from_slice(&stack.extra);
            // A diagnostic needs only one successful shift, while the
            // public query reports gotos along every reachable reduction.
            let query = match &mut nonterms {
                Some(out) => Query::Expected(out),
                None => Query::CanShift,
            };
            if self.simulate_lookahead(&mut trial, class, query)? {
                terms.push_checked(class)?;
            }
        }
        Ok(())
    }

    /// Check if `term` can be fed to the current context according to CFG simulation.
    ///
    /// This method performs pure CFG simulation
    /// without executing reduce actions or panic-mode recovery. Because unvisited DFS checkpoints
    /// have not replayed earlier buffered tokens yet, they are simulated across buffered tokens
    /// using pure CFG transitions only. A checkpoint that would fail semantically on an
    /// earlier token may temporarily still make `can_feed` return `true`
    /// until replay occurs during `feed()`/`accept()`.
    ///
    /// # Panics
    ///
    /// Panics if simulation cannot allocate scratch storage.
    /// Use [`Self::try_can_feed`] to handle that failure.
    pub fn can_feed(&self, term: &P::Term) -> bool {
        self.try_can_feed(term).expect("failed to simulate a token")
    }

    /// Like [`Self::can_feed`], returning an allocation error if simulation
    /// cannot allocate scratch storage. The search is unchanged.
    pub fn try_can_feed(&self, term: &P::Term) -> AllocResult<bool> {
        Ok(!self.is_invalid() && self.can_feed_class(P::TermClass::from_term(term))?)
    }

    /// Check if the current context can accept `EOF` according to CFG simulation.
    ///
    /// Uses the same pure-CFG checkpoint simulation caveat as [`Context::can_feed`].
    ///
    /// # Panics
    ///
    /// Panics on allocation failure. See [`Self::try_can_accept`].
    pub fn can_accept(&self) -> bool {
        self.try_can_accept()
            .expect("failed to simulate end of input")
    }

    /// Like [`Self::can_accept`], reporting allocation failures.
    pub fn try_can_accept(&self) -> AllocResult<bool> {
        Ok(!self.is_invalid() && self.can_feed_class(P::TermClass::EOF)?)
    }

    /// Check if the current context can enter panic mode according to CFG simulation.
    ///
    /// Uses the same pure-CFG checkpoint simulation caveat as [`Context::can_feed`].
    ///
    /// # Panics
    ///
    /// Panics on allocation failure. See [`Self::try_can_panic`].
    pub fn can_panic(&self) -> bool {
        self.try_can_panic()
            .expect("failed to simulate error recovery")
    }

    /// Like [`Self::can_panic`], reporting allocation failures.
    pub fn try_can_panic(&self) -> AllocResult<bool> {
        Ok(P::ERROR_USED && self.any_query_stack(|stack| self.query_recovery(stack, None))?)
    }

    /// Get next expected `(terminals, non-terminals)` reachable from the active branch and any
    /// CFG-viable unvisited checkpoints.
    ///
    /// Because unvisited checkpoints have not replayed earlier buffered tokens yet, they are
    /// simulated using pure CFG transitions only (see [`Context::can_feed`]). Checkpoints that
    /// would be pruned by a semantic error (`Err`) on an earlier token may
    /// temporarily still contribute expected symbols here until replay occurs.
    /// A terminal class is expected when a shift is reachable on that same
    /// lookahead, as in [Self::can_feed] and [Self::can_accept]. Generated
    /// `u8` and `char` parsers omit the fallback class when no input maps
    /// to it. Custom token patterns can still leave a class unmatched.
    /// Nonterminals include the goto choices before and during these reductions.
    /// Both vectors are sorted and contain no duplicates. They use the
    /// context's allocator and can outlive the context.
    ///
    /// # Panics
    ///
    /// Panics on allocation failure. See [`Self::try_expected_token`].
    pub fn expected_token(
        &self,
    ) -> (
        Vec<P::TermClass, Data::Allocator>,
        Vec<P::NonTerm, Data::Allocator>,
    )
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        self.try_expected_token()
            .expect("failed to collect expected symbols")
    }

    /// Like [`Self::expected_token`], reporting allocation failures.
    ///
    /// # Errors
    ///
    /// If simulation or collection cannot allocate storage, returns
    /// [`AllocationError`](crate::parser::AllocationError). The original
    /// search remains usable. An empty result means no symbols are expected.
    pub fn try_expected_token(
        &self,
    ) -> AllocResult<(
        Vec<P::TermClass, Data::Allocator>,
        Vec<P::NonTerm, Data::Allocator>,
    )>
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let mut terms = Vec::new_in(self.allocator);
        let mut nonterms = Vec::new_in(self.allocator);

        self.any_query_stack(|stack| {
            self.expected_from_stack(stack, &mut terms, Some(&mut nonterms))?;
            Ok(false)
        })?;
        self.normalize_expected(&mut terms, |class| *class);
        nonterms.sort_unstable();
        nonterms.dedup();
        Ok((terms, nonterms))
    }

    fn normalize_expected<K: Ord>(
        &self,
        terms: &mut Vec<P::TermClass, Data::Allocator>,
        key: impl Fn(&P::TermClass) -> K,
    ) {
        // Filter both chain and ordinary shifts, without changing goto choices.
        if let Some(empty) = P::TermClass::EMPTY_FALLBACK {
            terms.retain(|class| class.to_usize() != empty.to_usize());
        }
        terms.sort_unstable_by_key(&key);
        terms.dedup_by_key(|class| key(class));
    }

    // The driver has exhausted the alternatives. Use only the stacks that
    // reached this position, before the pool is cleared. Table indices give
    // class order without imposing an Ord bound on hand-written parsers.
    #[cold]
    pub(super) fn failed_terminals(
        &self,
        nodes: impl Iterator<Item = NodeId>,
    ) -> AllocResult<Option<Vec<P::TermClass, Data::Allocator>>> {
        let mut terms = None;
        for node in nodes {
            let out = terms.get_or_insert_with(|| Vec::new_in(self.allocator));
            self.expected_from_stack(self.query_root(node), out, None)?;
        }
        if let Some(out) = &mut terms {
            self.normalize_expected(out, TerminalClass::to_usize);
        }
        Ok(terms)
    }

    /// Same as [`Context::expected_token`], returning printable `&'static str` iterators.
    ///
    /// # Panics
    ///
    /// Panics on allocation failure. See [`Self::try_expected_token_str`].
    pub fn expected_token_str(
        &self,
    ) -> (
        impl Iterator<Item = &'static str> + use<P, Data, Start, I, N, L, Store>,
        impl Iterator<Item = &'static str> + use<P, Data, Start, I, N, L, Store>,
    )
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        self.try_expected_token_str()
            .expect("failed to collect expected symbol names")
    }

    /// Like [`Self::expected_token_str`], reporting allocation failures
    /// before either iterator is returned.
    pub fn try_expected_token_str(
        &self,
    ) -> AllocResult<(
        impl Iterator<Item = &'static str> + use<P, Data, Start, I, N, L, Store>,
        impl Iterator<Item = &'static str> + use<P, Data, Start, I, N, L, Store>,
    )>
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let (terms, nonterms) = self.try_expected_token()?;
        Ok((
            terms.into_iter().map(|term| term.as_str()),
            nonterms.into_iter().map(|nonterm| nonterm.as_str()),
        ))
    }
}

#[cfg(feature = "repair")]
mod repair;
