use std::cell::RefCell;
use std::collections::BTreeSet;

use super::ParseError;
use crate::Location;

use crate::parser::Parser;
use crate::parser::nonterminal::NonTerminal;
use crate::parser::semantic_value::SemanticValue;
use crate::parser::semantic_value::StartExtractor;
use crate::parser::table::Index;
use crate::parser::table::ParserTables;
use crate::parser::terminalclass::TerminalClass;

use crate::TerminalSymbol;

/// One deterministic reduction captured during pre-feed simulation.
///
/// This stores the production and goto decision so the commit phase does not re-query the LR table
/// for the same reduce step.
#[derive(Clone, Copy)]
pub(crate) struct PlannedReduction<NonTerm, StateIndex> {
    rule_index: usize,
    tokens_len: usize,
    #[allow(dead_code)]
    lhs: NonTerm,
    next_nonterm_shift: crate::parser::table::ShiftTarget<StateIndex>,
    next_nonterm_fold: crate::parser::table::FoldAction,
}

/// Terminal shift decision produced by deterministic pre-feed CFG simulation.
///
/// Reductions discovered before this shift are recorded in `Context::planned_reductions` so
/// planning reuses heap capacity across feeds without per-token allocations.
#[derive(Clone, Copy)]
struct PlannedTerminalShift<StateIndex> {
    terminal_shift: crate::parser::table::ShiftTarget<StateIndex>,
    terminal_fold: crate::parser::table::FoldAction,
    next_sub_offset: u16,
}

/// Minimal syntax failure captured by the simulation before the original terminal is moved.
///
/// Keeping only the failed state lets the caller build `NoAction` without cloning the terminal
/// during planning.
struct FeedPlanError {
    state: usize,
}

struct NoActionFailure<Term, Location> {
    term: TerminalSymbol<Term>,
    location: Location,
    state: usize,
}

enum FeedLocationError<Term, Location, ReduceAction, UserData> {
    NoAction(NoActionFailure<Term, Location>),
    ReduceAction(ParseError<Term, Location, ReduceAction, UserData>),
}

/// A struct that maintains the current state and the values associated with each symbol.
pub struct Context<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex,
> {
    /// stacks hold the values associated with each shifted symbol.
    pub state_stack: Vec<StateIndex>,
    /// Offset cursor inside a compressed linear terminal-shift chain state (`0` for normal states
    /// and when freshly entering a chain state).
    pub(crate) sub_offset: u16,
    pub(crate) data_stack: Vec<Data>,
    pub(crate) location_stack: Vec<Data::Location>,
    /// User data owned by this deterministic parse path.
    ///
    /// `NoAction` is detected before semantic actions run, so it leaves this value in place and
    /// the context can be fed again. A reduce-action error may leave semantic state partially
    /// mutated, so it moves this value into `ParseError::ReduceAction` and consumes the context.
    pub(crate) userdata: Option<Data::UserData>,
    /// Decoded parser tables initialized when the context is created.
    ///
    /// Keeping this reference in the context avoids repeated `Parser::get_tables()` calls in the
    /// token-feeding hot path.
    pub(crate) tables: &'static P::Tables,
    /// Reusable simulation stack for deterministic pre-feed planning.
    ///
    /// `can_feed` only has `&self`, so this scratch buffer uses interior mutability to avoid
    /// allocating a fresh `Vec` for each grammatical simulation; `&mut self` feed paths access it
    /// via `RefCell::get_mut()` with zero runtime borrow checking.
    pub(crate) feed_extra_state_stack: RefCell<Vec<StateIndex>>,
    /// Reusable reduction commit log for deterministic pre-feed planning.
    ///
    /// Kept on `Context` so tokens that trigger reductions reuse heap capacity across feeds
    /// instead of allocating a fresh `Vec` per token.
    pub(crate) planned_reductions: Vec<PlannedReduction<P::NonTerm, StateIndex>>,
    /// Tree stack for tree representation of the parse.
    #[cfg(feature = "tree")]
    pub(crate) tree_stack: crate::tree::TreeList<Data::Term, Data::NonTerm>,
    pub(crate) _phantom: std::marker::PhantomData<(P, Start)>,
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index + Copy,
> Context<P, Data, Start, StateIndex>
{
    /// Create a new context.
    /// The state stack is initialized with the selected start state.
    pub fn new(userdata: Data::UserData) -> Self {
        P::__assert_rusty_lr_parser_version_compatible();
        let mut ctx = Context {
            state_stack: Vec::new(),
            sub_offset: 0,

            data_stack: Vec::new(),
            location_stack: Vec::new(),
            userdata: Some(userdata),
            tables: P::get_tables(),
            feed_extra_state_stack: RefCell::new(Vec::new()),
            planned_reductions: Vec::new(),

            #[cfg(feature = "tree")]
            tree_stack: crate::tree::TreeList::new(),
            _phantom: std::marker::PhantomData,
        };
        ctx.init_start_branch(Start::BRANCH_INDEX);
        ctx
    }
    /// Create a new context using `Default::default()` as user data.
    pub fn with_default_userdata() -> Self
    where
        Data::UserData: Default,
    {
        Self::new(Default::default())
    }
    fn init_start_branch(&mut self, branch_idx: u32) {
        let class = P::TermClass::from_virtual_start(branch_idx);
        let shift_to = self.tables.shift_goto_class(0, class).unwrap_or_else(|| {
            panic!(
                "Failed to resolve shift for virtual start branch {}",
                branch_idx
            )
        });
        self.state_stack.push(shift_to.state);
        self.data_stack.push(Data::new_empty());
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            self.location_stack
                .push(Data::Location::new(std::iter::empty(), 0));
        }
        #[cfg(feature = "tree")]
        {
            self.tree_stack.push(crate::tree::Tree::new_terminal(
                TerminalSymbol::VirtualStart(branch_idx),
            ));
        }
    }
    /// Create a new context with given capacity of `state_stack` and `data_stack`.
    /// The state stack is initialized with the selected start state.
    pub fn with_capacity(capacity: usize, userdata: Data::UserData) -> Self {
        P::__assert_rusty_lr_parser_version_compatible();
        let mut ctx = Context {
            state_stack: Vec::with_capacity(capacity),
            sub_offset: 0,

            data_stack: Vec::with_capacity(capacity),
            location_stack: if Data::ELIDE_NOOP_LOCATION_STACK {
                Vec::new()
            } else {
                Vec::with_capacity(capacity)
            },
            userdata: Some(userdata),
            tables: P::get_tables(),
            feed_extra_state_stack: RefCell::new(Vec::with_capacity(capacity)),
            planned_reductions: Vec::new(),

            #[cfg(feature = "tree")]
            tree_stack: crate::tree::TreeList::new(),
            _phantom: std::marker::PhantomData,
        };
        ctx.init_start_branch(Start::BRANCH_INDEX);
        ctx
    }
    /// Create a new context with capacity using `Default::default()` as user data.
    pub fn with_capacity_and_default_userdata(capacity: usize) -> Self
    where
        Data::UserData: Default,
    {
        Self::with_capacity(capacity, Default::default())
    }
    fn userdata_ref(&self) -> &Data::UserData {
        self.userdata
            .as_ref()
            .expect("parser context userdata was moved into a previous reduce-action parse error")
    }

    fn userdata_mut_ref(&mut self) -> &mut Data::UserData {
        self.userdata
            .as_mut()
            .expect("parser context userdata was moved into a previous reduce-action parse error")
    }

    fn take_userdata(&mut self) -> Data::UserData {
        self.userdata
            .take()
            .expect("parser context userdata was moved into a previous reduce-action parse error")
    }

    fn is_consumed(&self) -> bool {
        self.userdata.is_none()
    }

    /// Borrow the user data owned by this context.
    pub fn userdata(&self) -> &Data::UserData {
        self.userdata_ref()
    }

    /// Borrow the user data owned by this context as an iterator.
    pub fn userdata_all(&self) -> impl Iterator<Item = &Data::UserData> {
        self.userdata.iter()
    }

    /// Mutably borrow the user data owned by this context.
    pub fn userdata_mut(&mut self) -> &mut Data::UserData {
        self.userdata_mut_ref()
    }

    /// Mutably borrow the user data owned by this context as an iterator.
    pub fn userdata_all_mut(&mut self) -> impl Iterator<Item = &mut Data::UserData> {
        self.userdata.iter_mut()
    }

    #[inline]
    fn state_from_slice(state_stack: &[StateIndex], stack_len: usize) -> usize {
        if stack_len == 0 {
            0
        } else {
            state_stack[stack_len - 1].into_usize()
        }
    }

    #[inline]
    fn state_from_len(&self, stack_len: usize) -> usize {
        Self::state_from_slice(&self.state_stack, stack_len)
    }

    #[inline]
    fn simulated_state_from_slices(
        state_stack: &[StateIndex],
        extra_state_stack: &[StateIndex],
        stack_len: usize,
    ) -> usize {
        extra_state_stack
            .last()
            .copied()
            .map(Index::into_usize)
            .unwrap_or_else(|| Self::state_from_slice(state_stack, stack_len))
    }

    #[inline]
    fn simulated_state(&self, extra_state_stack: &[StateIndex], stack_len: usize) -> usize {
        Self::simulated_state_from_slices(&self.state_stack, extra_state_stack, stack_len)
    }

    #[inline]
    fn pop_simulated_states(
        extra_state_stack: &mut Vec<StateIndex>,
        stack_len: &mut usize,
        count: usize,
    ) {
        if count <= extra_state_stack.len() {
            extra_state_stack.truncate(extra_state_stack.len() - count);
        } else {
            let left = count - extra_state_stack.len();
            extra_state_stack.clear();
            *stack_len -= left;
        }
    }

    /// End this context and pop the value of the start symbol from the data stack.
    ///
    /// `ParseError::NoAction` leaves the context reusable, so callers may feed more tokens and
    /// call `accept` again. Successful acceptance moves the start value and user data out of the
    /// context, consuming it. A reduce-action failure also consumes the context.
    pub fn accept(
        &mut self,
    ) -> Result<
        (Start::StartType, Data::UserData),
        ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        Data::Term: Clone,
        Data::NonTerm: std::fmt::Debug,
    {
        self.feed_eof()?;

        // pop eof
        self.data_stack.pop();
        let start = self.data_stack.pop().unwrap();
        let start = Start::extract(start).unwrap_or_else(|| {
            panic!(
                "Failed to extract start value for branch {}",
                Start::BRANCH_INDEX
            )
        });
        Ok((
            start,
            self.userdata.take().expect(
                "parser context userdata was moved into a previous reduce-action parse error",
            ),
        ))
    }

    /// End this context and return an iterator with the start symbol and final user data.
    pub fn accept_all(
        &mut self,
    ) -> Result<
        impl Iterator<Item = (Start::StartType, Data::UserData)>,
        ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        Data::Term: Clone,
        Data::NonTerm: std::fmt::Debug,
    {
        Ok(std::iter::once(self.accept()?))
    }

    pub fn can_accept(&self) -> bool {
        // EOF acceptance uses the same grammatical feed simulation as regular terminals.
        if self.is_consumed() {
            return false;
        }
        self.can_feed_from_stack_len(self.state_stack.len(), P::TermClass::EOF)
    }

    /// Get current state index
    #[inline]
    pub fn state(&self) -> usize {
        self.state_from_len(self.state_stack.len())
    }
    /// Get iterator of state stack.
    /// The implicit root state is not included.
    pub fn state_stack(&self) -> impl Iterator<Item = usize> + '_ {
        self.state_stack.iter().map(|s| s.into_usize())
    }

    /// For debugging.
    /// Get `TreeList` that current context holds.
    #[cfg(feature = "tree")]
    pub fn to_tree_list(&self) -> crate::tree::TreeList<Data::Term, Data::NonTerm>
    where
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        self.tree_stack.clone()
    }
    /// For debugging.
    /// Get `TreeList` that current context holds.
    #[cfg(feature = "tree")]
    pub fn into_tree_list(self) -> crate::tree::TreeList<Data::Term, Data::NonTerm> {
        self.tree_stack
    }

    /// Simulate parser and get next expected (terminals, non-terminals) for current context.
    pub fn expected_token(&self) -> (BTreeSet<P::TermClass>, BTreeSet<P::NonTerm>)
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let mut terms = BTreeSet::new();
        let mut nonterms = BTreeSet::new();
        let mut extra_state_stack = Vec::new();
        let mut visited = BTreeSet::new();
        self.expected_token_impl(
            &mut extra_state_stack,
            self.state_stack.len(),
            self.sub_offset,
            &mut terms,
            &mut nonterms,
            &mut visited,
        );

        (terms, nonterms)
    }
    /// Same as `expected_token()`, but returns as printable type.
    pub fn expected_token_str<'a>(
        &self,
    ) -> (
        impl Iterator<Item = &'static str> + use<P, Data, Start, StateIndex>,
        impl Iterator<Item = &'static str> + use<P, Data, Start, StateIndex>,
    )
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let (terms, nonterms) = self.expected_token();
        (
            terms.into_iter().map(|term| term.as_str()),
            nonterms.into_iter().map(|nonterm| nonterm.as_str()),
        )
    }

    fn expected_token_impl(
        &self,
        extra_state_stack: &mut Vec<StateIndex>,
        stack_len: usize,
        sub_offset: u16,
        terms: &mut BTreeSet<P::TermClass>,
        nonterms: &mut BTreeSet<P::NonTerm>,
        visited: &mut BTreeSet<(usize, usize, Vec<usize>)>,
    ) where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        use crate::parser::table::FoldAction;

        let state = self.simulated_state(extra_state_stack, stack_len);
        if P::HAS_CHAINS {
            if let Some(step) = self.tables.chain_step(state, sub_offset as usize) {
                terms.insert(step.expected);
                return;
            }
        }

        let visit_key = (
            state,
            stack_len,
            extra_state_stack.iter().map(|s| s.into_usize()).collect(),
        );
        if !visited.insert(visit_key) {
            return;
        }

        terms.extend(self.tables.expected_shift_term(state));
        nonterms.extend(self.tables.expected_shift_nonterm(state));

        let mut reduce_nonterms = BTreeSet::new();
        for reduce_rule in self.tables.expected_reduce_rule(state) {
            let prod_rule = self.tables.rule(reduce_rule.into_usize());
            reduce_nonterms.insert((prod_rule.len, prod_rule.lhs));
        }
        for &(tokens_len, nonterm) in reduce_nonterms.iter() {
            let mut next_stack_len = stack_len;
            let mut next_extra = extra_state_stack.clone();
            Self::pop_simulated_states(&mut next_extra, &mut next_stack_len, tokens_len);
            let parent_state = self.simulated_state(&next_extra, next_stack_len);
            if let Some((next_state, fold)) = self
                .tables
                .shift_goto_nonterm_with_fold(parent_state, nonterm)
            {
                match fold {
                    FoldAction::None | FoldAction::Init { .. } | FoldAction::InitEmpty { .. } => {
                        next_extra.push(next_state.state);
                    }
                    FoldAction::AppendLoop { pop_extra, .. }
                    | FoldAction::AppendEmptyLoop { pop_extra, .. } => {
                        Self::pop_simulated_states(
                            &mut next_extra,
                            &mut next_stack_len,
                            pop_extra as usize,
                        );
                        debug_assert_eq!(
                            self.simulated_state(&next_extra, next_stack_len),
                            next_state.state.into_usize()
                        );
                    }
                }
                self.expected_token_impl(
                    &mut next_extra,
                    next_stack_len,
                    0,
                    terms,
                    nonterms,
                    visited,
                );
            }
        }
    }

    /// Feed one terminal to parser, and update stacks.
    /// This will use `Default::default()` for location.
    pub fn feed(
        &mut self,
        term: Data::Term,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
        Data::Location: Default,
    {
        self.feed_location(term, Default::default())
    }

    /// Feed one terminal with location to parser, and update stacks.
    ///
    /// If this returns `ParseError::NoAction`, no reduce action has run for the lookahead and the
    /// context remains reusable. If this returns `ParseError::ReduceAction`, the user data has
    /// been moved into the error and this context is consumed. Calling `feed` or `accept` on a
    /// consumed context returns `ParseError::ConsumedContext`.
    pub fn feed_location(
        &mut self,
        term: P::Term,
        location: Data::Location,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        if self.is_consumed() {
            return Err(self.consumed_context_error(TerminalSymbol::Terminal(term), location));
        }

        let class = P::TermClass::from_term(&term);

        match self.feed_location_impl(TerminalSymbol::Terminal(term), class, location) {
            Ok(()) => Ok(()),
            Err(FeedLocationError::NoAction(err)) => {
                // if `error` token was not used in the grammar, early return here
                if !P::ERROR_USED {
                    return Err(Self::no_action_error(err));
                }
                self.recover_from_no_action(err, class)
            }
            Err(FeedLocationError::ReduceAction(err)) => Err(err),
        }
    }

    #[cold]
    fn recover_from_no_action(
        &mut self,
        err: NoActionFailure<P::Term, Data::Location>,
        class: P::TermClass,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        use crate::Location;

        let initial_stack_len = self.state_stack.len();
        let mut pop_count = 0;
        let mut error_shift = None;
        while pop_count < initial_stack_len {
            // try feeding `error` token to check if we can go to panic mode
            if let Ok(shift) = self
                .plan_feed_from_stack_len_mut(initial_stack_len - pop_count, P::TermClass::ERROR)
            {
                error_shift = Some(shift);
                break;
            }

            pop_count += 1;
        }

        let Some(error_shift) = error_shift else {
            return Err(Self::no_action_error(err));
        };

        let error_location = if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(std::iter::empty(), 0)
        } else {
            let loc = Data::Location::new(self.location_stack.iter().rev(), pop_count);
            self.location_stack
                .truncate(self.location_stack.len() - pop_count);
            loc
        };
        self.data_stack.truncate(self.data_stack.len() - pop_count);
        self.state_stack
            .truncate(self.state_stack.len() - pop_count);
        // Chain states have no `ERROR` transition or reductions, so panic unwinding
        // always pops strictly past any active chain before `error_shift` can succeed.
        self.sub_offset = 0;
        debug_assert!(
            !self.tables.is_chain_state(self.state()),
            "panic-mode unwind stopped on chain state {}",
            self.state()
        );

        #[cfg(feature = "tree")]
        {
            let l = self.tree_stack.len() - pop_count;
            self.tree_stack.truncate(l);
        }

        self.apply_planned_feed(error_shift, TerminalSymbol::Error, error_location)?;
        // `error` was fed, now check with the original terminal symbol again.
        // If the original terminal is still not accepted, it is part of the `error`.
        match self.feed_location_impl(err.term, class, err.location) {
            Ok(()) => Ok(()),
            Err(FeedLocationError::ReduceAction(err)) => Err(err),
            Err(FeedLocationError::NoAction(err)) => {
                // The terminal symbol is still not feedable, so it belongs to the `error` token.
                // merge term with previous error
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    let error_location = Data::Location::new(
                        std::iter::once(&err.location).chain(self.location_stack.iter().rev()),
                        2, // error node
                    );
                    if let Some(err_loc) = self.location_stack.last_mut() {
                        *err_loc = error_location;
                    } else {
                        unreachable!("location stack must have at least one element");
                    }
                }
                Ok(())
            }
        }
    }

    #[inline]
    fn feed_location_impl(
        &mut self,
        term: TerminalSymbol<P::Term>,
        class: P::TermClass,
        location: Data::Location,
    ) -> Result<
        (),
        FeedLocationError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        use super::super::table::FoldAction;
        use super::super::table::ReduceRules;
        use super::super::table::TermActionRef;

        let state = self.state();

        // Direct-shift fast path: commit pure terminal shifts (or fail immediately on syntax
        // error) without touching scratch buffers or planning state.
        // Chain states always have empty terminal action rows (`term_action` returns `None`),
        // so deferring `chain_step` to the `None` arm avoids an extra per-token lookup on all
        // non-chain states.
        let first_rule_index = match self.tables.term_action(state, class) {
            Some(TermActionRef::Shift(target)) => {
                self.commit_terminal_shift(term, location, target, FoldAction::None, 0);
                return Ok(());
            }
            Some(TermActionRef::ShiftFold(target, fold)) => {
                if P::HAS_FOLDS {
                    #[cfg(not(feature = "tree"))]
                    if P::HAS_EMPTY_LOOP_FOLDS {
                        if let FoldAction::AppendEmptyLoop { pop_extra, .. } = fold {
                            self.commit_append_empty_loop(
                                location,
                                target.state,
                                pop_extra as usize,
                            );
                            return Ok(());
                        }
                    }
                    self.commit_terminal_shift(term, location, target, fold, 0);
                    return Ok(());
                } else {
                    unreachable!("ShiftFold encountered when Parser::HAS_FOLDS is false");
                }
            }
            Some(
                TermActionRef::Reduce(reduce_rules)
                | TermActionRef::ReduceThenShift(_, reduce_rules)
                | TermActionRef::ShiftThenReduce(_, reduce_rules),
            ) => reduce_rules.to_iter().next().unwrap().into_usize(),
            None => {
                if P::HAS_CHAINS {
                    if let Some(step) = self.tables.chain_step(state, self.sub_offset as usize) {
                        if class.to_usize() == step.expected.to_usize() {
                            self.commit_terminal_shift(
                                term,
                                location,
                                step.target,
                                FoldAction::None,
                                step.next_offset,
                            );
                            return Ok(());
                        }
                    }
                }
                return Err(FeedLocationError::NoAction(NoActionFailure {
                    term,
                    location,
                    state,
                }));
            }
        };

        // At least one reduction is required: plan the complete reduce chain into reusable scratch
        // buffers before mutating semantic stacks, so late `NoAction` cannot leave partially
        // reduced stacks behind.
        self.feed_with_reductions(term, class, location, first_rule_index)
    }

    fn feed_with_reductions(
        &mut self,
        term: TerminalSymbol<P::Term>,
        class: P::TermClass,
        location: Data::Location,
        first_rule_index: usize,
    ) -> Result<
        (),
        FeedLocationError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        let mut stack_len = self.state_stack.len();
        let extra_state_stack = self.feed_extra_state_stack.get_mut();
        extra_state_stack.clear();
        let planned_reductions = &mut self.planned_reductions;
        planned_reductions.clear();

        Self::simulate_reduction_step(
            self.tables,
            &self.state_stack,
            extra_state_stack,
            &mut stack_len,
            first_rule_index,
            Some(planned_reductions),
        );

        let planned_shift = match Self::simulate_feed_loop(
            self.tables,
            &self.state_stack,
            stack_len,
            0,
            class,
            extra_state_stack,
            Some(planned_reductions),
        ) {
            Ok(shift) => shift,
            Err(err) => {
                return Err(FeedLocationError::NoAction(NoActionFailure {
                    term,
                    location,
                    state: err.state,
                }));
            }
        };

        self.apply_planned_feed(planned_shift, term, location)
            .map_err(FeedLocationError::ReduceAction)
    }

    fn no_action_error(
        err: NoActionFailure<P::Term, Data::Location>,
    ) -> ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData> {
        // NoAction is raised by CFG-only planning before any semantic action runs, so user data
        // stays in the context and the caller may recover by feeding another token.
        ParseError::NoAction(super::error::NoActionError {
            term: err.term,
            location: err.location,
            state: err.state,
        })
    }

    fn consumed_context_error(
        &self,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
    ) -> ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData> {
        ParseError::ConsumedContext(super::error::ConsumedContextError {
            term,
            location,
            state: self.state(),
        })
    }

    /// Plan feeding `class` on a prefix of the current stack into `self.planned_reductions`,
    /// accessing `self.feed_extra_state_stack` via `RefCell::get_mut()` with zero borrow overhead.
    fn plan_feed_from_stack_len_mut(
        &mut self,
        stack_len: usize,
        class: P::TermClass,
    ) -> Result<PlannedTerminalShift<StateIndex>, FeedPlanError> {
        let extra_state_stack = self.feed_extra_state_stack.get_mut();
        extra_state_stack.clear();
        let planned_reductions = &mut self.planned_reductions;
        planned_reductions.clear();

        let pop_count = self.state_stack.len() - stack_len;
        let sim_offset = self
            .sub_offset
            .saturating_sub(pop_count.min(u16::MAX as usize) as u16);

        Self::simulate_feed_loop(
            self.tables,
            &self.state_stack,
            stack_len,
            sim_offset,
            class,
            extra_state_stack,
            Some(planned_reductions),
        )
    }

    /// Check grammatically whether `class` can be fed from a prefix of the current stack without
    /// recording planned reductions.
    fn can_feed_from_stack_len(&self, stack_len: usize, class: P::TermClass) -> bool {
        use super::super::table::ReduceRules;
        use super::super::table::TermActionRef;

        let pop_count = self.state_stack.len() - stack_len;
        let sim_offset = self
            .sub_offset
            .saturating_sub(pop_count.min(u16::MAX as usize) as u16);

        let state = Self::state_from_slice(&self.state_stack, stack_len);
        let first_rule_index = match self.tables.term_action(state, class) {
            Some(TermActionRef::Shift(_) | TermActionRef::ShiftFold(_, _)) => return true,
            Some(
                TermActionRef::Reduce(reduce_rules)
                | TermActionRef::ReduceThenShift(_, reduce_rules)
                | TermActionRef::ShiftThenReduce(_, reduce_rules),
            ) => reduce_rules.to_iter().next().unwrap().into_usize(),
            None => {
                if P::HAS_CHAINS {
                    if let Some(step) = self.tables.chain_step(state, sim_offset as usize) {
                        return class.to_usize() == step.expected.to_usize();
                    }
                }
                return false;
            }
        };

        let mut extra_state_stack = self.feed_extra_state_stack.borrow_mut();
        extra_state_stack.clear();
        let mut sim_stack_len = stack_len;
        Self::simulate_reduction_step(
            self.tables,
            &self.state_stack,
            &mut extra_state_stack,
            &mut sim_stack_len,
            first_rule_index,
            None,
        );
        Self::simulate_feed_loop(
            self.tables,
            &self.state_stack,
            sim_stack_len,
            0,
            class,
            &mut extra_state_stack,
            None,
        )
        .is_ok()
    }

    #[inline]
    fn simulate_reduction_step(
        tables: &P::Tables,
        state_stack: &[StateIndex],
        extra_state_stack: &mut Vec<StateIndex>,
        stack_len: &mut usize,
        rule_index: usize,
        planned_reductions: Option<&mut Vec<PlannedReduction<P::NonTerm, StateIndex>>>,
    ) {
        use super::super::table::FoldAction;

        let rule = *tables.rule(rule_index);
        let tokens_len = rule.len;

        // Simulate popping the RHS of the production across already-simulated states and
        // the original stack prefix.
        Self::pop_simulated_states(extra_state_stack, stack_len, tokens_len);

        let parent_state =
            Self::simulated_state_from_slices(state_stack, extra_state_stack, *stack_len);
        let (next_nonterm_shift, next_nonterm_fold) = if P::HAS_FOLDS {
            let Some(res) = tables.shift_goto_nonterm_with_fold(parent_state, rule.lhs) else {
                unreachable!(
                    "Failed to shift nonterminal: {} in state {}",
                    rule.lhs.as_str(),
                    parent_state
                );
            };
            res
        } else {
            let Some(shift) = tables.shift_goto_nonterm(parent_state, rule.lhs) else {
                unreachable!(
                    "Failed to shift nonterminal: {} in state {}",
                    rule.lhs.as_str(),
                    parent_state
                );
            };
            (shift, FoldAction::None)
        };

        // Record the reduce and goto decision now so commit can replay it without
        // re-running table selection.
        if let Some(reductions) = planned_reductions {
            reductions.push(PlannedReduction {
                rule_index,
                tokens_len,
                lhs: rule.lhs,
                next_nonterm_shift,
                next_nonterm_fold,
            });
        }
        if !P::HAS_FOLDS {
            extra_state_stack.push(next_nonterm_shift.state);
        } else {
            match next_nonterm_fold {
                FoldAction::None | FoldAction::Init { .. } | FoldAction::InitEmpty { .. } => {
                    extra_state_stack.push(next_nonterm_shift.state);
                }
                FoldAction::AppendLoop { pop_extra, .. }
                | FoldAction::AppendEmptyLoop { pop_extra, .. } => {
                    Self::pop_simulated_states(extra_state_stack, stack_len, pop_extra as usize);
                    debug_assert_eq!(
                        Self::simulated_state_from_slices(
                            state_stack,
                            extra_state_stack,
                            *stack_len
                        ),
                        next_nonterm_shift.state.into_usize()
                    );
                }
            }
        }
    }

    /// Walk the deterministic reduce chain in `extra_state_stack` until a terminal shift or
    /// `NoAction` is reached, leaving the real parser stack untouched.
    #[inline]
    fn simulate_feed_loop(
        tables: &P::Tables,
        state_stack: &[StateIndex],
        mut stack_len: usize,
        mut sim_offset: u16,
        class: P::TermClass,
        extra_state_stack: &mut Vec<StateIndex>,
        mut planned_reductions: Option<&mut Vec<PlannedReduction<P::NonTerm, StateIndex>>>,
    ) -> Result<PlannedTerminalShift<StateIndex>, FeedPlanError> {
        use super::super::table::FoldAction;
        use super::super::table::ReduceRules;
        use super::super::table::TermActionRef;

        let terminal_shift = loop {
            let state =
                Self::simulated_state_from_slices(state_stack, extra_state_stack, stack_len);
            match tables.term_action(state, class) {
                Some(TermActionRef::Shift(target)) => {
                    break Some(PlannedTerminalShift {
                        terminal_shift: target,
                        terminal_fold: FoldAction::None,
                        next_sub_offset: 0,
                    });
                }
                Some(TermActionRef::ShiftFold(target, fold)) => {
                    break Some(PlannedTerminalShift {
                        terminal_shift: target,
                        terminal_fold: fold,
                        next_sub_offset: 0,
                    });
                }
                Some(
                    TermActionRef::Reduce(reduce_rules)
                    | TermActionRef::ReduceThenShift(_, reduce_rules)
                    | TermActionRef::ShiftThenReduce(_, reduce_rules),
                ) => {
                    let rule_index = reduce_rules.to_iter().next().unwrap().into_usize();
                    Self::simulate_reduction_step(
                        tables,
                        state_stack,
                        extra_state_stack,
                        &mut stack_len,
                        rule_index,
                        planned_reductions.as_deref_mut(),
                    );
                    sim_offset = 0;
                }
                None => {
                    if P::HAS_CHAINS {
                        if let Some(step) = tables.chain_step(state, sim_offset as usize) {
                            if class.to_usize() == step.expected.to_usize() {
                                break Some(PlannedTerminalShift {
                                    terminal_shift: step.target,
                                    terminal_fold: FoldAction::None,
                                    next_sub_offset: step.next_offset,
                                });
                            }
                        }
                    }
                    break None;
                }
            }
        };

        // A feed is grammatically possible only if the simulated reduce chain reaches a terminal
        // shift. Otherwise this is a syntax `NoAction`, not a semantic failure.
        match terminal_shift {
            Some(shift) => Ok(shift),
            None => Err(FeedPlanError {
                state: Self::simulated_state_from_slices(state_stack, extra_state_stack, stack_len),
            }),
        }
    }

    /// Apply a shift or goto target's state transition and any folded pure pattern reduction.
    ///
    /// Expects the incoming symbol's value, location, and optional tree node to already sit at
    /// the top of `data_stack`, `location_stack`, and `tree_stack`.
    #[inline(always)]
    fn apply_shift_fold(
        &mut self,
        target: crate::parser::table::ShiftTarget<StateIndex>,
        fold: crate::parser::table::FoldAction,
    ) {
        Self::apply_shift_fold_fields(
            &mut self.state_stack,
            &mut self.data_stack,
            &mut self.location_stack,
            self.tables,
            #[cfg(feature = "tree")]
            &mut self.tree_stack,
            target,
            fold,
        );
    }

    #[inline(always)]
    fn apply_shift_fold_fields(
        state_stack: &mut Vec<StateIndex>,
        data_stack: &mut Vec<Data>,
        location_stack: &mut Vec<Data::Location>,
        tables: &P::Tables,
        #[cfg(feature = "tree")] tree_stack: &mut crate::tree::TreeList<Data::Term, Data::NonTerm>,
        target: crate::parser::table::ShiftTarget<StateIndex>,
        fold: crate::parser::table::FoldAction,
    ) {
        use crate::parser::table::FoldAction;

        if !P::HAS_FOLDS || matches!(fold, FoldAction::None) {
            state_stack.push(target.state);
            return;
        }
        Self::apply_shift_fold_action_fields(
            state_stack,
            data_stack,
            location_stack,
            tables,
            #[cfg(feature = "tree")]
            tree_stack,
            target,
            fold,
        );
    }

    #[inline]
    fn apply_shift_fold_action_fields(
        state_stack: &mut Vec<StateIndex>,
        data_stack: &mut Vec<Data>,
        location_stack: &mut Vec<Data::Location>,
        tables: &P::Tables,
        #[cfg(feature = "tree")] tree_stack: &mut crate::tree::TreeList<Data::Term, Data::NonTerm>,
        target: crate::parser::table::ShiftTarget<StateIndex>,
        fold: crate::parser::table::FoldAction,
    ) {
        use crate::parser::table::FoldAction;

        #[cfg(not(feature = "tree"))]
        let _ = tables;

        match fold {
            FoldAction::None => unreachable!(),
            FoldAction::Init { rule } => {
                state_stack.push(target.state);
                Data::fold_init(data_stack, rule as usize);
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    let merged = Data::Location::new(location_stack.iter().rev(), 1);
                    *location_stack.last_mut().unwrap() = merged;
                }
                #[cfg(feature = "tree")]
                {
                    let child = tree_stack.pop().unwrap();
                    tree_stack.push(crate::tree::Tree::new_nonterminal(
                        tables.rule(rule as usize).lhs,
                        vec![child],
                    ));
                }
            }
            FoldAction::InitEmpty { rule } => {
                #[cfg(not(feature = "tree"))]
                let _ = rule;
                state_stack.push(target.state);
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    let merged = Data::Location::new(location_stack.iter().rev(), 1);
                    *location_stack.last_mut().unwrap() = merged;
                }
                #[cfg(feature = "tree")]
                {
                    let child = tree_stack.pop().unwrap();
                    tree_stack.push(crate::tree::Tree::new_nonterminal(
                        tables.rule(rule as usize).lhs,
                        vec![child],
                    ));
                }
            }
            FoldAction::AppendLoop { rule, pop_extra } => {
                let pop_extra = pop_extra as usize;
                state_stack.truncate(state_stack.len() - pop_extra);
                debug_assert_eq!(
                    Self::state_from_slice(state_stack, state_stack.len()),
                    target.state.into_usize()
                );
                Data::fold_append(data_stack, rule as usize, pop_extra);
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    let merged = Data::Location::new(location_stack.iter().rev(), 2 + pop_extra);
                    let new_loc_len = location_stack.len() - (1 + pop_extra);
                    location_stack.truncate(new_loc_len);
                    *location_stack.last_mut().unwrap() = merged;
                }
                #[cfg(feature = "tree")]
                {
                    let split_at = tree_stack.len() - (2 + pop_extra);
                    let children = tree_stack.split_off(split_at);
                    tree_stack.push(crate::tree::Tree::new_nonterminal(
                        tables.rule(rule as usize).lhs,
                        children,
                    ));
                }
            }
            FoldAction::AppendEmptyLoop { rule, pop_extra } => {
                #[cfg(not(feature = "tree"))]
                let _ = rule;
                let pop_extra = pop_extra as usize;
                state_stack.truncate(state_stack.len() - pop_extra);
                debug_assert_eq!(
                    Self::state_from_slice(state_stack, state_stack.len()),
                    target.state.into_usize()
                );
                let new_data_len = data_stack.len() - (1 + pop_extra);
                data_stack.truncate(new_data_len);
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    let merged = Data::Location::new(location_stack.iter().rev(), 2 + pop_extra);
                    let new_loc_len = location_stack.len() - (1 + pop_extra);
                    location_stack.truncate(new_loc_len);
                    *location_stack.last_mut().unwrap() = merged;
                }
                #[cfg(feature = "tree")]
                {
                    let split_at = tree_stack.len() - (2 + pop_extra);
                    let children = tree_stack.split_off(split_at);
                    tree_stack.push(crate::tree::Tree::new_nonterminal(
                        tables.rule(rule as usize).lhs,
                        children,
                    ));
                }
            }
        }
    }

    #[inline(always)]
    fn commit_terminal_shift(
        &mut self,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
        terminal_shift: crate::parser::table::ShiftTarget<StateIndex>,
        terminal_fold: crate::parser::table::FoldAction,
        next_sub_offset: u16,
    ) where
        P::Term: Clone,
    {
        #[cfg(feature = "tree")]
        self.tree_stack
            .push(crate::tree::Tree::new_terminal(term.clone()));

        if terminal_shift.push {
            match term {
                TerminalSymbol::Terminal(t) => self.data_stack.push(Data::new_terminal(t)),
                TerminalSymbol::Error | TerminalSymbol::Eof | TerminalSymbol::VirtualStart(_) => {
                    self.data_stack.push(Data::new_empty())
                }
            }
        } else {
            self.data_stack.push(Data::new_empty());
        }

        if !Data::ELIDE_NOOP_LOCATION_STACK {
            self.location_stack.push(location);
        }
        debug_assert!(
            terminal_fold == crate::parser::table::FoldAction::None || next_sub_offset == 0
        );
        if P::HAS_CHAINS {
            self.sub_offset = next_sub_offset;
        }
        self.apply_shift_fold(terminal_shift, terminal_fold);
    }

    /// Zero-stack-traffic fast path for `FoldAction::AppendEmptyLoop` when `tree` is disabled.
    ///
    /// Called *instead of* [`Self::commit_terminal_shift`]: nothing has been pushed onto
    /// `state_stack`, `data_stack`, or `location_stack` yet, and `FoldAction::AppendEmptyLoop`
    /// guarantees `target.push == false` with `Data::Empty` already sitting on top of the loop
    /// state's `data_stack`. Compiled only for parsers with `P::HAS_EMPTY_LOOP_FOLDS == true`.
    #[cfg(not(feature = "tree"))]
    #[inline(always)]
    fn commit_append_empty_loop(
        &mut self,
        location: Data::Location,
        target_state: StateIndex,
        pop_extra: usize,
    ) {
        use crate::Location;

        debug_assert_eq!(self.sub_offset, 0);
        if pop_extra == 0 && Data::Location::IS_NOOP {
            debug_assert_eq!(
                Self::state_from_slice(&self.state_stack, self.state_stack.len()),
                target_state.into_usize()
            );
            return;
        }
        self.commit_append_empty_loop_slow(location, target_state, pop_extra);
    }

    #[cfg(not(feature = "tree"))]
    #[inline(never)]
    fn commit_append_empty_loop_slow(
        &mut self,
        location: Data::Location,
        target_state: StateIndex,
        pop_extra: usize,
    ) {
        use crate::Location;

        if pop_extra > 0 {
            self.state_stack
                .truncate(self.state_stack.len() - pop_extra);
            self.data_stack.truncate(self.data_stack.len() - pop_extra);
        }
        debug_assert_eq!(
            Self::state_from_slice(&self.state_stack, self.state_stack.len()),
            target_state.into_usize()
        );
        if Data::ELIDE_NOOP_LOCATION_STACK {
            return;
        }
        if Data::Location::IS_NOOP {
            if pop_extra > 0 {
                self.location_stack
                    .truncate(self.location_stack.len() - pop_extra);
            }
        } else {
            let merged = Data::Location::new(
                std::iter::once(&location).chain(self.location_stack.iter().rev()),
                2 + pop_extra,
            );
            if pop_extra > 0 {
                self.location_stack
                    .truncate(self.location_stack.len() - pop_extra);
            }
            *self.location_stack.last_mut().unwrap() = merged;
        }
    }

    /// Apply previously simulated reductions in `self.planned_reductions` and commit the final
    /// terminal shift to the real parser stacks.
    ///
    /// At this point CFG-level success is known.
    /// Remaining errors can only come from user reduce actions, so they are reported as semantic reduce-action failures.
    fn apply_planned_feed(
        &mut self,
        planned_shift: PlannedTerminalShift<StateIndex>,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        use crate::Location;

        let mut reduce_err = None;
        {
            let Context {
                state_stack,
                data_stack,
                location_stack,
                userdata: userdata_slot,
                tables,
                planned_reductions,
                #[cfg(feature = "tree")]
                tree_stack,
                ..
            } = self;

            let userdata = userdata_slot.as_mut().expect(
                "parser context userdata was moved into a previous reduce-action parse error",
            );

            for &reduction in planned_reductions.iter() {
                // Replay the simulated RHS pop before invoking the generated reduce action, matching
                // the stack shape that the generated action expects.
                state_stack.truncate(state_stack.len() - reduction.tokens_len);

                let mut shift = false;
                let mut new_location = if Data::ELIDE_NOOP_LOCATION_STACK {
                    Data::Location::new(std::iter::empty(), 0)
                } else {
                    Data::Location::new(location_stack.iter().rev(), reduction.tokens_len)
                };

                match Data::reduce_action(
                    data_stack,
                    location_stack,
                    reduction.next_nonterm_shift.push,
                    reduction.rule_index,
                    &mut shift,
                    &term,
                    userdata,
                    &mut new_location,
                ) {
                    Ok(_) => {}
                    Err(err) => {
                        reduce_err =
                            Some((Self::state_from_slice(state_stack, state_stack.len()), err));
                        break;
                    }
                };
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.push(new_location);
                }

                #[cfg(feature = "tree")]
                {
                    // Mirror the same reduction in the optional syntax tree stack.
                    let l = tree_stack.len() - reduction.tokens_len;
                    let children = tree_stack.split_off(l);

                    tree_stack.push(crate::tree::Tree::new_nonterminal(reduction.lhs, children));
                }

                Self::apply_shift_fold_fields(
                    state_stack,
                    data_stack,
                    location_stack,
                    tables,
                    #[cfg(feature = "tree")]
                    tree_stack,
                    reduction.next_nonterm_shift,
                    reduction.next_nonterm_fold,
                );
            }
        }

        if let Some((state, source)) = reduce_err {
            // A user reduce action may have mutated stacks or user data before failing.
            // Move user data into the error and leave the context unusable.
            let userdata = self.take_userdata();
            return Err(ParseError::ReduceAction(super::error::ReduceActionError {
                term,
                location,
                state,
                source,
                userdata,
            }));
        }

        // Commit the terminal shift only after all planned reductions have been replayed.
        self.commit_terminal_shift(
            term,
            location,
            planned_shift.terminal_shift,
            planned_shift.terminal_fold,
            planned_shift.next_sub_offset,
        );

        Ok(())
    }

    /// Check if `term` can be feeded to current state.
    /// This does not simulate for reduce action error, or panic mode.
    /// So this function will return `false` even if term can be shifted as `error` token,
    /// and will return `true` if `Err` variant is returned by `reduce_action`.
    pub fn can_feed(&self, term: &Data::Term) -> bool {
        if self.is_consumed() {
            return false;
        }
        let class = P::TermClass::from_term(term);

        self.can_feed_from_stack_len(self.state_stack.len(), class)
    }

    /// Check if current context can enter panic mode
    pub fn can_panic(&self) -> bool {
        if self.is_consumed() {
            return false;
        }
        // if `error` token was not used in the grammar, early return here
        if !P::ERROR_USED {
            return false;
        }

        let error = P::TermClass::ERROR;
        let mut stack_len = self.state_stack.len();

        loop {
            if self.can_feed_from_stack_len(stack_len, error) {
                break true; // successfully shifted `error`
            }
            if stack_len == 0 {
                break false;
            } else {
                stack_len -= 1;
            }
        }
    }

    fn feed_eof(
        &mut self,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        let eof_location = Data::Location::new(self.location_stack.iter().rev(), 0);
        if self.is_consumed() {
            return Err(self.consumed_context_error(TerminalSymbol::Eof, eof_location));
        }

        match self.feed_location_impl(TerminalSymbol::Eof, P::TermClass::EOF, eof_location) {
            Ok(()) => Ok(()),
            Err(FeedLocationError::NoAction(err)) => Err(Self::no_action_error(err)),
            Err(FeedLocationError::ReduceAction(err)) => Err(err),
        }
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index + Copy,
> Default for Context<P, Data, Start, StateIndex>
where
    Data::UserData: Default,
{
    fn default() -> Self {
        Self::with_default_userdata()
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index + Copy,
> Clone for Context<P, Data, Start, StateIndex>
where
    Data: Clone,
    Data::Term: Clone,
    Data::NonTerm: Clone,
    Data::UserData: Clone,
{
    fn clone(&self) -> Self {
        Context {
            state_stack: self.state_stack.clone(),
            sub_offset: self.sub_offset,
            data_stack: self.data_stack.clone(),
            location_stack: self.location_stack.clone(),
            userdata: self.userdata.clone(),
            tables: self.tables,

            #[cfg(feature = "tree")]
            tree_stack: self.tree_stack.clone(),
            feed_extra_state_stack: RefCell::new(Vec::new()),
            planned_reductions: Vec::new(),
            _phantom: std::marker::PhantomData,
        }
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index + Copy,
> std::fmt::Debug for Context<P, Data, Start, StateIndex>
where
    Data: std::fmt::Debug,
    Data::UserData: std::fmt::Debug,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let state_stack: Vec<_> = self.state_stack().collect();
        f.debug_struct("Context")
            .field("state", &self.state())
            .field("state_stack", &state_stack)
            .field("data_stack", &self.data_stack)
            .field("userdata", &self.userdata)
            .finish()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::DefaultLocation;
    use crate::parser::table::ShiftTarget;
    use crate::parser::table::TermActionRef;

    #[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
    enum TestTermClass {
        Error,
        Eof,
        Start,
        A,
        B,
    }

    impl TerminalClass for TestTermClass {
        type Term = char;

        const ERROR: Self = TestTermClass::Error;
        const EOF: Self = TestTermClass::Eof;

        fn as_str(&self) -> &'static str {
            match self {
                TestTermClass::Error => "error",
                TestTermClass::Eof => "eof",
                TestTermClass::Start => "start",
                TestTermClass::A => "a",
                TestTermClass::B => "b",
            }
        }

        fn to_usize(&self) -> usize {
            *self as usize
        }

        fn from_term(term: &Self::Term) -> Self {
            match term {
                'a' => TestTermClass::A,
                'b' => TestTermClass::B,
                _ => TestTermClass::Error,
            }
        }

        fn from_virtual_start(_branch_idx: u32) -> Self {
            TestTermClass::Start
        }
    }

    #[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
    enum TestNonTerm {
        N,
    }

    impl NonTerminal for TestNonTerm {
        fn nonterm_type(&self) -> Option<crate::parser::nonterminal::NonTerminalType> {
            None
        }

        fn as_str(&self) -> &'static str {
            "N"
        }

        fn to_usize(&self) -> usize {
            0
        }
    }

    struct TestTables;

    impl ParserTables for TestTables {
        type TermClass = TestTermClass;
        type NonTerm = TestNonTerm;
        type ReduceRules = usize;
        type StateIndex = usize;

        fn term_action(
            &self,
            state: usize,
            class: Self::TermClass,
        ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
            // This table intentionally reduces on lookahead `b`, but the state after reducing has
            // no `b` shift. It exercises late `NoAction` after a planned reduction.
            match (state, class) {
                (0, TestTermClass::Start) => Some(TermActionRef::Shift(ShiftTarget::new(1, false))),
                (1, TestTermClass::A) => Some(TermActionRef::Shift(ShiftTarget::new(2, true))),
                (2, TestTermClass::B) => Some(TermActionRef::Reduce(&0)),
                _ => None,
            }
        }

        fn shift_goto_nonterm(
            &self,
            state: usize,
            nonterm: Self::NonTerm,
        ) -> Option<ShiftTarget<Self::StateIndex>> {
            match (state, nonterm) {
                (1, TestNonTerm::N) => Some(ShiftTarget::new(3, true)),
                _ => None,
            }
        }

        fn is_accept(&self, _state: usize) -> bool {
            false
        }

        fn expected_shift_term(&self, _state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
            std::iter::empty()
        }

        fn expected_shift_nonterm(
            &self,
            _state: usize,
        ) -> impl Iterator<Item = Self::NonTerm> + '_ {
            std::iter::empty()
        }

        fn expected_reduce_rule(&self, _state: usize) -> impl Iterator<Item = impl Index> + '_ {
            std::iter::empty::<usize>()
        }

        fn rule(&self, rule: usize) -> &crate::parser::table::RuleInfo<Self::NonTerm> {
            static RULES: [crate::parser::table::RuleInfo<TestNonTerm>; 1] =
                [crate::parser::table::RuleInfo {
                    lhs: TestNonTerm::N,
                    len: 1,
                }];
            &RULES[rule]
        }

        fn state_count(&self) -> usize {
            4
        }

        fn rule_count(&self) -> usize {
            1
        }
    }

    struct TestParser;

    impl Parser for TestParser {
        const ERROR_USED: bool = false;

        type Term = char;
        type TermClass = TestTermClass;
        type NonTerm = TestNonTerm;
        type StateIndex = usize;
        type ReduceRules = usize;
        type Tables = TestTables;

        fn get_tables() -> &'static Self::Tables {
            &TestTables
        }

        fn __rusty_lr_parser_version() -> (usize, usize, usize) {
            crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
        }
    }

    struct RecoveryTables;

    impl ParserTables for RecoveryTables {
        type TermClass = TestTermClass;
        type NonTerm = TestNonTerm;
        type ReduceRules = usize;
        type StateIndex = usize;

        fn term_action(
            &self,
            state: usize,
            class: Self::TermClass,
        ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
            // Recovery from state 2 must reduce before the synthetic `error` token can shift.
            match (state, class) {
                (0, TestTermClass::Start) => Some(TermActionRef::Shift(ShiftTarget::new(1, false))),
                (1, TestTermClass::A) => Some(TermActionRef::Shift(ShiftTarget::new(2, true))),
                (2, TestTermClass::Error) => Some(TermActionRef::Reduce(&0)),
                (3, TestTermClass::Error) => Some(TermActionRef::Shift(ShiftTarget::new(4, false))),
                (4, TestTermClass::B) => Some(TermActionRef::Shift(ShiftTarget::new(5, true))),
                _ => None,
            }
        }

        fn shift_goto_nonterm(
            &self,
            state: usize,
            nonterm: Self::NonTerm,
        ) -> Option<ShiftTarget<Self::StateIndex>> {
            match (state, nonterm) {
                (1, TestNonTerm::N) => Some(ShiftTarget::new(3, true)),
                _ => None,
            }
        }

        fn is_accept(&self, _state: usize) -> bool {
            false
        }

        fn expected_shift_term(&self, _state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
            std::iter::empty()
        }

        fn expected_shift_nonterm(
            &self,
            _state: usize,
        ) -> impl Iterator<Item = Self::NonTerm> + '_ {
            std::iter::empty()
        }

        fn expected_reduce_rule(&self, _state: usize) -> impl Iterator<Item = impl Index> + '_ {
            std::iter::empty::<usize>()
        }

        fn rule(&self, rule: usize) -> &crate::parser::table::RuleInfo<Self::NonTerm> {
            static RULES: [crate::parser::table::RuleInfo<TestNonTerm>; 1] =
                [crate::parser::table::RuleInfo {
                    lhs: TestNonTerm::N,
                    len: 1,
                }];
            &RULES[rule]
        }

        fn state_count(&self) -> usize {
            6
        }

        fn rule_count(&self) -> usize {
            1
        }
    }

    struct RecoveryParser;

    impl Parser for RecoveryParser {
        const ERROR_USED: bool = true;

        type Term = char;
        type TermClass = TestTermClass;
        type NonTerm = TestNonTerm;
        type StateIndex = usize;
        type ReduceRules = usize;
        type Tables = RecoveryTables;

        fn get_tables() -> &'static Self::Tables {
            &RecoveryTables
        }

        fn __rusty_lr_parser_version() -> (usize, usize, usize) {
            crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
        }
    }

    #[derive(Clone, Debug, PartialEq, Eq)]
    enum TestData {
        Empty,
        Terminal(char),
        N,
    }

    impl SemanticValue for TestData {
        type Term = char;
        type NonTerm = TestNonTerm;
        type UserData = Vec<&'static str>;
        type ReduceActionError = ();
        type Location = DefaultLocation;

        fn new_empty() -> Self {
            TestData::Empty
        }

        fn new_terminal(term: Self::Term) -> Self {
            TestData::Terminal(term)
        }

        fn reduce_action(
            data_stack: &mut Vec<Self>,
            location_stack: &mut Vec<Self::Location>,
            push_data: bool,
            rule_index: usize,
            _shift: &mut bool,
            _lookahead: &TerminalSymbol<Self::Term>,
            userdata: &mut Self::UserData,
            _location0: &mut Self::Location,
        ) -> Result<(), Self::ReduceActionError> {
            assert_eq!(rule_index, 0);
            assert_eq!(data_stack.pop(), Some(TestData::Terminal('a')));
            location_stack.pop();
            userdata.push("reduced");
            if push_data {
                data_stack.push(TestData::N);
            } else {
                data_stack.push(TestData::Empty);
            }
            Ok(())
        }
    }

    struct TestStart;

    impl StartExtractor<TestData> for TestStart {
        type StartType = ();

        const BRANCH_INDEX: u32 = 0;

        fn extract(_value: TestData) -> Option<Self::StartType> {
            Some(())
        }
    }

    #[test]
    fn feed_failure_after_planned_reductions_does_not_commit_stack_changes() {
        let mut ctx = Context::<TestParser, TestData, TestStart, usize>::new(Vec::new());
        ctx.feed('a').unwrap();

        // `b` would trigger a reduction before discovering that it cannot be shifted. The context
        // must remain byte-for-byte equivalent to its pre-feed state.
        let state_stack = ctx.state_stack.clone();
        let data_stack = ctx.data_stack.clone();
        let location_stack = ctx.location_stack.clone();

        let err = ctx.feed('b').unwrap_err();

        assert_eq!(err.state(), 3);
        assert_eq!(ctx.state_stack, state_stack);
        assert_eq!(ctx.data_stack, data_stack);
        assert_eq!(ctx.location_stack, location_stack);
        assert!(err.userdata().is_none());
        assert!(ctx.userdata.as_ref().unwrap().is_empty());
    }

    #[test]
    fn error_token_recovery_commits_the_precomputed_plan() {
        let mut ctx = Context::<RecoveryParser, TestData, TestStart, usize>::new(Vec::new());
        ctx.feed('a').unwrap();

        // Feeding `b` has no direct action, so recovery shifts `error`. That recovery shift must
        // use the reduction discovered by pre-feed simulation.
        ctx.feed('b').unwrap();

        assert_eq!(ctx.userdata.as_ref().unwrap(), &vec!["reduced"]);
        assert_eq!(ctx.state_stack, vec![1, 3, 4, 5]);
        assert_eq!(
            ctx.data_stack,
            vec![
                TestData::Empty,
                TestData::N,
                TestData::Empty,
                TestData::Terminal('b')
            ]
        );
    }

    #[test]
    fn direct_shift_and_immediate_no_action_skip_planning_buffers() {
        let mut ctx = Context::<TestParser, TestData, TestStart, usize>::new(Vec::new());

        // Immediate `NoAction` on state 1 (`b`) and direct shift (`a`) should never allocate
        // planning buffers.
        assert!(!ctx.can_feed(&'b'));
        assert!(ctx.can_feed(&'a'));
        assert_eq!(ctx.feed('b').unwrap_err().state(), 1);
        assert_eq!(ctx.planned_reductions.capacity(), 0);
        assert_eq!(ctx.feed_extra_state_stack.borrow().capacity(), 0);

        ctx.feed('a').unwrap();
        assert_eq!(ctx.planned_reductions.capacity(), 0);
        assert_eq!(ctx.feed_extra_state_stack.borrow().capacity(), 0);

        // `can_feed` on a reducing lookahead does not allocate `planned_reductions`.
        assert!(!ctx.can_feed(&'b'));
        assert_eq!(ctx.planned_reductions.capacity(), 0);
    }

    #[test]
    fn planned_reductions_buffer_is_reused_and_cloned_empty() {
        let mut ctx = Context::<TestParser, TestData, TestStart, usize>::new(Vec::new());
        ctx.feed('a').unwrap();

        // First reducing lookahead allocates the reusable planning buffer.
        assert_eq!(ctx.feed('b').unwrap_err().state(), 3);
        let first_cap = ctx.planned_reductions.capacity();
        let first_ptr = ctx.planned_reductions.as_ptr();
        assert!(first_cap > 0);

        // Repeated reducing lookaheads reuse the same allocation without reallocating.
        assert_eq!(ctx.feed('b').unwrap_err().state(), 3);
        assert_eq!(ctx.planned_reductions.capacity(), first_cap);
        assert_eq!(ctx.planned_reductions.as_ptr(), first_ptr);

        // Cloned contexts start with empty scratch buffers.
        let cloned = ctx.clone();
        assert_eq!(cloned.planned_reductions.capacity(), 0);
        assert_eq!(cloned.feed_extra_state_stack.borrow().capacity(), 0);
    }

    #[test]
    fn append_empty_loop_fast_path_preserves_stacks_and_custom_locations() {
        use crate::parser::table::FoldAction;

        struct EmptyLoopTables;
        impl ParserTables for EmptyLoopTables {
            type TermClass = TestTermClass;
            type NonTerm = TestNonTerm;
            type ReduceRules = usize;
            type StateIndex = usize;

            fn term_action(
                &self,
                state: usize,
                class: Self::TermClass,
            ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
                match (state, class) {
                    (0, TestTermClass::Start) => {
                        Some(TermActionRef::Shift(ShiftTarget::new(1, false)))
                    }
                    // InitEmpty into loop state 2 on first 'a'
                    (1, TestTermClass::A) => Some(TermActionRef::ShiftFold(
                        ShiftTarget::new(2, false),
                        FoldAction::InitEmpty { rule: 0 },
                    )),
                    // pop_extra == 0 self-loop on 'a'
                    (2, TestTermClass::A) => Some(TermActionRef::ShiftFold(
                        ShiftTarget::new(2, false),
                        FoldAction::AppendEmptyLoop {
                            rule: 0,
                            pop_extra: 0,
                        },
                    )),
                    // Separator 'b' moves to intermediate state 3, then 'a' folds with pop_extra == 1
                    (2, TestTermClass::B) => Some(TermActionRef::Shift(ShiftTarget::new(3, false))),
                    (3, TestTermClass::A) => Some(TermActionRef::ShiftFold(
                        ShiftTarget::new(2, false),
                        FoldAction::AppendEmptyLoop {
                            rule: 0,
                            pop_extra: 1,
                        },
                    )),
                    _ => None,
                }
            }

            fn shift_goto_nonterm(
                &self,
                _state: usize,
                _nonterm: Self::NonTerm,
            ) -> Option<ShiftTarget<Self::StateIndex>> {
                None
            }
            fn is_accept(&self, _state: usize) -> bool {
                false
            }
            fn expected_shift_term(
                &self,
                _state: usize,
            ) -> impl Iterator<Item = Self::TermClass> + '_ {
                std::iter::empty()
            }
            fn expected_shift_nonterm(
                &self,
                _state: usize,
            ) -> impl Iterator<Item = Self::NonTerm> + '_ {
                std::iter::empty()
            }
            fn expected_reduce_rule(&self, _state: usize) -> impl Iterator<Item = impl Index> + '_ {
                std::iter::empty::<usize>()
            }
            fn rule(&self, _rule: usize) -> &crate::parser::table::RuleInfo<Self::NonTerm> {
                static RULES: [crate::parser::table::RuleInfo<TestNonTerm>; 1] =
                    [crate::parser::table::RuleInfo {
                        lhs: TestNonTerm::N,
                        len: 1,
                    }];
                &RULES[0]
            }
            fn state_count(&self) -> usize {
                4
            }
            fn rule_count(&self) -> usize {
                1
            }
        }

        struct EmptyLoopParser;
        impl Parser for EmptyLoopParser {
            const ERROR_USED: bool = false;
            const HAS_CHAINS: bool = false;
            const HAS_FOLDS: bool = true;
            const HAS_EMPTY_LOOP_FOLDS: bool = true;

            type Term = char;
            type TermClass = TestTermClass;
            type NonTerm = TestNonTerm;
            type StateIndex = usize;
            type ReduceRules = usize;
            type Tables = EmptyLoopTables;

            fn get_tables() -> &'static Self::Tables {
                &EmptyLoopTables
            }
            fn __rusty_lr_parser_version() -> (usize, usize, usize) {
                crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
            }
            fn __rustylr_version() -> (usize, usize, usize) {
                crate::versions::COMPATIBLE_RUSTYLR_VERSION
            }
            fn __rusty_lr_version() -> (usize, usize, usize) {
                crate::versions::COMPATIBLE_RUSTY_LR_VERSION
            }
        }

        #[derive(Clone, Debug, PartialEq, Eq)]
        struct RangeData;
        impl SemanticValue for RangeData {
            type Term = char;
            type NonTerm = TestNonTerm;
            type ReduceActionError = ();
            type UserData = ();
            type Location = std::ops::Range<usize>;

            fn new_empty() -> Self {
                RangeData
            }
            fn new_terminal(_term: Self::Term) -> Self {
                RangeData
            }
            fn reduce_action(
                _data_stack: &mut Vec<Self>,
                _location_stack: &mut Vec<Self::Location>,
                _push_data: bool,
                _rule_index: usize,
                _shift: &mut bool,
                _lookahead: &TerminalSymbol<Self::Term>,
                _user_data: &mut Self::UserData,
                _location0: &mut Self::Location,
            ) -> Result<(), Self::ReduceActionError> {
                Ok(())
            }
        }
        struct RangeStart;
        impl StartExtractor<RangeData> for RangeStart {
            type StartType = ();
            const BRANCH_INDEX: u32 = 0;
            fn extract(_: RangeData) -> Option<()> {
                Some(())
            }
        }

        // 1. DefaultLocation (IS_NOOP == true): pop_extra == 0 and pop_extra == 1 keep exact stack lengths.
        let mut noop_ctx = Context::<EmptyLoopParser, TestData, TestStart, usize>::new(Vec::new());
        noop_ctx.feed('a').unwrap();
        noop_ctx.feed('a').unwrap();
        noop_ctx.feed('a').unwrap();
        noop_ctx.feed('b').unwrap();
        noop_ctx.feed('a').unwrap();
        assert_eq!(noop_ctx.state_stack, vec![1, 2]);
        assert_eq!(noop_ctx.data_stack.len(), 2);
        assert_eq!(noop_ctx.location_stack.len(), 2);

        // 2. Range<usize> (IS_NOOP == false): merges exact span without double-merging incoming loc.
        let mut range_ctx = Context::<EmptyLoopParser, RangeData, RangeStart, usize>::new(());
        range_ctx.feed_location('a', 10..11).unwrap();
        assert_eq!(range_ctx.location_stack.last(), Some(&(10..11)));
        range_ctx.feed_location('a', 11..13).unwrap();
        assert_eq!(range_ctx.state_stack, vec![1, 2]);
        assert_eq!(range_ctx.data_stack.len(), 2);
        assert_eq!(range_ctx.location_stack.len(), 2);
        assert_eq!(range_ctx.location_stack.last(), Some(&(10..13)));
        range_ctx.feed_location('b', 13..15).unwrap();
        assert_eq!(range_ctx.location_stack.len(), 3);
        range_ctx.feed_location('a', 15..20).unwrap();
        assert_eq!(range_ctx.state_stack, vec![1, 2]);
        assert_eq!(range_ctx.data_stack.len(), 2);
        assert_eq!(range_ctx.location_stack.len(), 2);
        assert_eq!(range_ctx.location_stack.last(), Some(&(10..20)));
    }
}
