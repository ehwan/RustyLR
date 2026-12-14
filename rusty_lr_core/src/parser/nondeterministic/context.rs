use std::cell::RefCell;
use std::num::NonZeroUsize;

use super::Node;
use super::NodeId;
use super::ParseError;
use super::error::FeedSuccess;
use super::error::ParseErrorBranch;
use super::node::NodePool;
use super::plan::FeedPlanContainer;
use super::plan::NodeSubRange;
use super::plan::PlannedGlrReduction;
use super::plan::expected_token_from_simulated_stack;

use crate::Location;
use crate::TerminalSymbol;
use crate::parser::Parser;
use crate::parser::nonterminal::NonTerminal;
use crate::parser::semantic_value::SemanticValue;
use crate::parser::semantic_value::StartExtractor;
use crate::parser::table::Index;
use crate::parser::table::ParserTables;
use crate::parser::terminalclass::TerminalClass;

struct BranchDebug<'a, Data: SemanticValue> {
    index: usize,
    state: usize,
    state_stack: Vec<usize>,
    data_stack: Vec<&'a Data>,
    userdata: &'a Data::UserData,
}

impl<Data> std::fmt::Debug for BranchDebug<'_, Data>
where
    Data: SemanticValue + std::fmt::Debug,
    Data::UserData: std::fmt::Debug,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Branch")
            .field("index", &self.index)
            .field("state", &self.state)
            .field("state_stack", &self.state_stack)
            .field("data_stack", &self.data_stack)
            .field("userdata", self.userdata)
            .finish()
    }
}

#[derive(Clone)]
struct Branch<UserData> {
    node: NodeId,
    userdata: UserData,
}

/// Branch state returned when a GLR feed path reaches no terminal shift, but its
/// graph node is still live and must be removed by the caller.
///
/// The caller only needs the graph node to discard that branch; the lookahead terminal, location,
/// and user data are owned by the failed attempt and do not need to be returned.
struct FailedBranchToRemove {
    node: NodeId,
}

enum FailedFeedPlan {
    FailedAndNeedsRemoval(FailedBranchToRemove),
    FailedAndAlreadyRemoved,
}

struct ReduceFailure<Source> {
    state: usize,
    source: Source,
}

impl<UserData> Branch<UserData> {
    fn new(node: NodeId, userdata: UserData) -> Self {
        Branch { node, userdata }
    }
}

/// A struct that maintains the current state and the values associated with each symbol.
/// This handles the divergence and merging of the parser in breadth-first order.
pub struct Context<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex,
    const MAX_REDUCE_RULES: usize,
> {
    pub(super) pool: NodePool<Data, StateIndex>,

    /// Each element represents an active GLR branch and its tail node.
    current_branches: Vec<Branch<Data::UserData>>,

    /// temporary storage
    next_branches: Vec<Branch<Data::UserData>>,

    /// For recovery from error
    fallback_branches: Vec<Branch<Data::UserData>>,

    /// Reusable branch-scoped errors returned while processing one lookahead.
    ///
    /// Keeping this buffer on the context avoids reallocating on every `feed` call.
    pub(crate) branch_errors: Vec<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,

    /// Whether this context has been consumed by successful accept or by a failure that moved or
    /// mutated every active branch.
    consumed: bool,

    /// Reusable container for CFG-only GLR feed plans.
    feed_plan_container: FeedPlanContainer<P::NonTerm, StateIndex>,

    /// Reusable plan container for `can_feed`/`can_accept`/`can_panic`.
    ///
    /// These queries share the same CFG-only planner as real feeds, but keep their buffers
    /// separate because they only borrow the context immutably.
    can_feed_plan_container: RefCell<FeedPlanContainer<P::NonTerm, StateIndex>>,

    /// Decoded parser tables shared by every active GLR branch.
    ///
    /// Branches clone stack/userdata state, but they all read the same immutable runtime tables.
    pub(crate) tables: &'static P::Tables,
    pub(crate) _phantom: std::marker::PhantomData<(P, Start)>,
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
> Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES>
{
    /// Create a new context.
    /// `current_branches` is initialized with a root node.
    pub fn new(userdata: Data::UserData) -> Self {
        P::__assert_rusty_lr_parser_version_compatible();
        let mut context = Context {
            pool: Default::default(),
            current_branches: Default::default(),
            next_branches: Default::default(),
            branch_errors: Default::default(),
            consumed: false,
            fallback_branches: Default::default(),
            feed_plan_container: Default::default(),
            can_feed_plan_container: Default::default(),
            tables: P::get_tables(),
            _phantom: std::marker::PhantomData,
        };
        let root_node = context.pool.new_node();
        context
            .current_branches
            .push(Branch::new(root_node, userdata));
        context.init_start_branch(Start::BRANCH_INDEX);
        context
    }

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
        let root_node_idx = self.current_branches[0].node;
        let root_node = self.pool.node_mut(root_node_idx);
        root_node.state_stack.push(shift_to.state);
        root_node.data_stack.push(Data::new_empty());
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            root_node
                .location_stack
                .push(Data::Location::new(std::iter::empty(), 0));
        }
        #[cfg(feature = "tree")]
        {
            root_node.tree_stack.push(crate::tree::Tree::new_terminal(
                TerminalSymbol::VirtualStart(branch_idx),
            ));
        }
    }

    /// Borrow the user data for the first active path.
    ///
    /// In GLR mode, each forked branch owns an independently cloned user data value.
    pub fn userdata(&self) -> &Data::UserData {
        self.current_branches
            .first()
            .map(|branch| &branch.userdata)
            .expect("userdata() requires at least one active GLR path")
    }

    /// Borrow the user data for every active path.
    ///
    /// In GLR mode, each forked branch owns an independently cloned user data value.
    pub fn userdata_all(&self) -> impl Iterator<Item = &Data::UserData> {
        self.current_branches.iter().map(|branch| &branch.userdata)
    }

    /// Mutably borrow the user data for the first active path.
    ///
    /// In GLR mode, each forked branch owns an independently cloned user data value.
    pub fn userdata_mut(&mut self) -> &mut Data::UserData {
        self.current_branches
            .first_mut()
            .map(|branch| &mut branch.userdata)
            .expect("userdata_mut() requires at least one active GLR path")
    }

    /// Mutably borrow the user data for every active path.
    ///
    /// In GLR mode, each forked branch owns an independently cloned user data value.
    pub fn userdata_all_mut(&mut self) -> impl Iterator<Item = &mut Data::UserData> {
        self.current_branches
            .iter_mut()
            .map(|branch| &mut branch.userdata)
    }

    /// for debugging; checks for memory leak, not freed nodes, etc.
    pub fn debug_check(&self) {
        self.pool.debug_check(
            self.current_branches.iter().map(|branch| branch.node),
            std::iter::empty(),
        );
    }

    /// Get current states in every diverged paths.
    pub fn states(&self) -> impl Iterator<Item = usize> + '_ {
        self.current_branches
            .iter()
            .map(|branch| self.pool.state(branch.node))
    }

    /// Get iterators of state stacks in all diverged paths.
    pub fn state_stacks(&self) -> impl Iterator<Item = impl Iterator<Item = usize> + '_> + '_ {
        self.current_branches
            .iter()
            .map(move |branch| self.pool.state_iter(branch.node))
    }

    fn reduce_planned(
        &mut self,
        reduction: PlannedGlrReduction<P::NonTerm, StateIndex>,
        node: NodeId,
        term: &crate::TerminalSymbol<P::Term>,
        shift: &mut bool,
        can_reuse_node_for_reduce: bool,
        userdata: &mut Data::UserData,
    ) -> Result<NodeId, ReduceFailure<Data::ReduceActionError>>
    where
        Data: Clone,
        P::Term: Clone,
    {
        use crate::Location;
        let count = reduction.tokens_len;
        let mut new_location = if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(std::iter::empty(), 0)
        } else {
            Data::Location::new(self.pool.location_iter(node), count)
        };

        let node_to_shift =
            self.pool
                .prepare_reduce_node(node, count, count, can_reuse_node_for_reduce);

        let node = self.pool.node_mut(node_to_shift);
        #[cfg(feature = "tree")]
        let trees = node.tree_stack.split_off(node.tree_stack.len() - count);

        match Data::reduce_action(
            &mut node.data_stack,
            &mut node.location_stack,
            reduction.next_nonterm_shift.push,
            reduction.rule_index,
            shift,
            term,
            userdata,
            &mut new_location,
        ) {
            Ok(_) => {
                node.state_stack.push(reduction.next_nonterm_shift.state);
                node.sub_offset = 0;
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    node.location_stack.push(new_location);
                }
                #[cfg(feature = "tree")]
                {
                    node.tree_stack
                        .push(crate::tree::Tree::new_nonterminal(reduction.lhs, trees));
                }
                Ok(node_to_shift)
            }
            Err(err) => {
                let state = self.pool.state(node_to_shift);
                self.pool.try_remove_node_recursive(node_to_shift);
                Err(ReduceFailure { state, source: err })
            }
        }
    }

    /// Get number of diverged paths
    pub fn len_paths(&self) -> usize {
        self.current_branches.len()
    }

    /// Is there any path alive?
    pub fn is_empty(&self) -> bool {
        self.current_branches.is_empty()
    }

    fn is_consumed(&self) -> bool {
        self.consumed
    }

    fn context_consumed_error(
        &self,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
    ) -> ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData> {
        ParseError {
            term,
            location,
            branch_errors: Vec::new(),
            context_consumed: true,
        }
    }

    /// End this context and return the first successful start symbol and user data pair.
    ///
    /// `ParseError` from EOF leaves branches that only saw `NoAction` reusable. Successful
    /// acceptance moves accepted branch values out and consumes the context. If every branch is
    /// consumed by reduce-action failure or failed recovery, later feeds or accepts return a
    /// consumed-context error.
    pub fn accept(
        &mut self,
    ) -> Result<
        (Start::StartType, Data::UserData),
        ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        Ok(self.accept_all()?.next().unwrap())
    }

    /// End this context and return iterator of the start value and user data from each successful path.
    ///
    /// EOF is handled with the same branch lifecycle as a normal feed: branches that only see
    /// `NoAction` remain reusable, branches that fail during reduce-action replay are consumed, and
    /// successful acceptance moves all accepted branch values out and consumes the context.
    pub fn accept_all(
        &mut self,
    ) -> Result<
        impl Iterator<Item = (Start::StartType, Data::UserData)>,
        ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        if let Err(err) = self.feed_eof() {
            return Err(err);
        }
        // since `eof` is feeded, every node graph should be like this:
        // Root <- Start <- EOF
        //                  ^^^ here, current_node
        let mut nodes_pool = std::mem::take(&mut self.pool.nodes);
        let current_branches = std::mem::take(&mut self.current_branches);

        let mut accepted = Vec::with_capacity(current_branches.len());
        for Branch { node, userdata } in current_branches {
            let mut data_stack = std::mem::take(&mut nodes_pool[node.index()].data_stack);
            data_stack.pop(); // eof
            let start_value = data_stack.pop().unwrap_or_else(|| {
                panic!(
                    "Accepted GLR path for virtual start branch {} has no start value",
                    Start::BRANCH_INDEX
                )
            });
            let start_value = Start::extract(start_value).unwrap_or_else(|| {
                panic!(
                    "Accepted GLR path produced a value that does not match virtual start branch {}",
                    Start::BRANCH_INDEX
                )
            });
            accepted.push((start_value, userdata));
        }

        self.pool.empty_indices.clear();
        self.next_branches.clear();
        self.fallback_branches.clear();
        self.branch_errors.clear();
        self.consumed = true;

        Ok(accepted.into_iter())
    }

    /// For debugging.
    /// Get all sequence of token trees (from root to current node) for every diverged path.
    #[cfg(feature = "tree")]
    pub fn to_tree_lists(
        &self,
    ) -> impl Iterator<Item = crate::tree::TreeList<Data::Term, Data::NonTerm>> + '_
    where
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        self.current_branches.iter().map(|branch| {
            let mut trees: Vec<_> = self.pool.tree_iter(branch.node).cloned().collect();
            trees.reverse();
            crate::tree::TreeList { trees }
        })
    }

    /// Get next expected (terminals, non-terminals) for current context.
    pub fn expected_token(
        &self,
    ) -> (
        std::collections::BTreeSet<P::TermClass>,
        std::collections::BTreeSet<P::NonTerm>,
    )
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let mut terms = std::collections::BTreeSet::new();
        let mut nonterms = std::collections::BTreeSet::new();
        let mut extra_state_stack = Vec::new();

        for branch in self.current_branches.iter() {
            let node_range =
                FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, branch.node);
            extra_state_stack.clear();

            expected_token_from_simulated_stack(
                &self.pool,
                self.tables,
                &mut extra_state_stack,
                node_range,
                self.pool.sub_offset(branch.node),
                &mut terms,
                &mut nonterms,
            );
        }

        (terms, nonterms)
    }

    /// Same as `expected_token()`, but returns as printable type.
    pub fn expected_token_str(
        &self,
    ) -> (
        impl Iterator<Item = &'static str> + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES>,
        impl Iterator<Item = &'static str> + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES>,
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

    /// Feed one terminal to parser, and update stacks.
    /// This will use `Default::default()` for location.
    pub fn feed(
        &mut self,
        term: Data::Term,
    ) -> Result<
        FeedSuccess<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
        ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
        Data::Location: Default,
    {
        self.feed_location(term, Default::default())
    }

    fn shift_terminal_for_plan(
        &mut self,
        node: NodeId,
        shift: crate::parser::table::ShiftTarget<StateIndex>,
        next_sub_offset: u16,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
        userdata: Data::UserData,
    ) where
        P::Term: Clone,
    {
        let shift_node = if self.pool.node(node).is_exclusive() {
            node
        } else {
            let new_node_idx = self.pool.new_node_with_capacity(1);
            self.pool.add_child(node, new_node_idx);
            new_node_idx
        };

        let node_ = self.pool.node_mut(shift_node);
        node_.state_stack.push(shift.state);
        node_.sub_offset = next_sub_offset;
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            node_.location_stack.push(location);
        }
        #[cfg(feature = "tree")]
        {
            if shift.push {
                node_
                    .tree_stack
                    .push(crate::tree::Tree::new_terminal(term.clone()));
                match term {
                    TerminalSymbol::Terminal(term) => {
                        node_.data_stack.push(Data::new_terminal(term));
                    }
                    TerminalSymbol::Error
                    | TerminalSymbol::Eof
                    | TerminalSymbol::VirtualStart(_) => {
                        node_.data_stack.push(Data::new_empty());
                    }
                }
            } else {
                node_.tree_stack.push(crate::tree::Tree::new_terminal(term));
                node_.data_stack.push(Data::new_empty());
            }
        }
        #[cfg(not(feature = "tree"))]
        {
            if shift.push {
                match term {
                    TerminalSymbol::Terminal(term) => {
                        node_.data_stack.push(Data::new_terminal(term));
                    }
                    TerminalSymbol::Error
                    | TerminalSymbol::Eof
                    | TerminalSymbol::VirtualStart(_) => {
                        node_.data_stack.push(Data::new_empty());
                    }
                }
            } else {
                node_.data_stack.push(Data::new_empty());
            }
        }

        self.next_branches.push(Branch::new(shift_node, userdata));
    }

    fn apply_feed_plan(
        &mut self,
        container: &FeedPlanContainer<P::NonTerm, StateIndex>,
        mut plan_id: usize,
        mut node: NodeId,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
        mut userdata: Data::UserData,
        mut error_input: Option<&mut Option<(TerminalSymbol<P::Term>, Data::Location)>>,
    ) -> Result<(), FailedFeedPlan>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        loop {
            let plan = container.plans[plan_id];

            let Some(mut reduction_id) = plan.first_reduction else {
                let Some(shift) = plan.shift else {
                    unreachable!("GLR feed plan must contain at least one shift or reduction")
                };
                self.shift_terminal_for_plan(
                    node,
                    shift,
                    plan.next_sub_offset,
                    term,
                    location,
                    userdata,
                );
                return Ok(());
            };

            // Linear reduction with no competing shift or sibling reductions: move `userdata`,
            // `term`, and `location` directly and advance iteratively to avoid cloning and extra
            // recursion frames.
            let first_reduction = container.reductions[reduction_id];
            if first_reduction.next_sibling.is_none() && plan.shift.is_none() {
                let mut pass = false;
                match self.reduce_planned(
                    first_reduction,
                    node,
                    &term,
                    &mut pass,
                    true,
                    &mut userdata,
                ) {
                    Ok(next_node) => {
                        plan_id = first_reduction.next_plan;
                        node = next_node;
                        continue;
                    }
                    Err(err) => {
                        self.branch_errors.push(ParseErrorBranch::reduce_action(
                            err.state, err.source, userdata,
                        ));
                        if let Some(slot) = error_input {
                            if slot.is_none() {
                                *slot = Some((term, location));
                            }
                        }
                        return Err(FailedFeedPlan::FailedAndAlreadyRemoved);
                    }
                }
            }

            let mut shifted = false;
            let mut failed_branch = None;
            let mut shift_allowed = false;
            let mut node_removed = false;
            let mut reused_node_kept = false;

            let mut term = Some(term);
            let mut location = Some(location);
            let mut userdata = Some(userdata);

            loop {
                let reduction = container.reductions[reduction_id];
                let mut pass = plan.shift.is_some();
                let can_reuse_node_for_reduce =
                    reduction.next_sibling.is_none() && plan.shift.is_none();

                if can_reuse_node_for_reduce {
                    // Last reduction alternative with no competing shift: move instead of cloning.
                    let mut branch_userdata = userdata.take().unwrap();
                    let branch_term = term.take().unwrap();
                    let branch_location = location.take().unwrap();

                    match self.reduce_planned(
                        reduction,
                        node,
                        &branch_term,
                        &mut pass,
                        true,
                        &mut branch_userdata,
                    ) {
                        Ok(next_node) => {
                            shift_allowed |= pass;
                            let mut branch_accepted = false;
                            match self.apply_feed_plan(
                                container,
                                reduction.next_plan,
                                next_node,
                                branch_term,
                                branch_location,
                                branch_userdata,
                                error_input.as_deref_mut(),
                            ) {
                                Ok(()) => {
                                    shifted = true;
                                    branch_accepted = true;
                                }
                                Err(FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove)) => {
                                    if let Some(previous) = failed_branch.replace(branch_to_remove)
                                    {
                                        self.pool.try_remove_node_subtree_recursive(previous.node);
                                    }
                                }
                                Err(FailedFeedPlan::FailedAndAlreadyRemoved) => {
                                    node_removed = true;
                                }
                            }
                            reused_node_kept = branch_accepted;
                        }
                        Err(err) => {
                            shift_allowed |= pass;
                            node_removed = true;
                            self.branch_errors.push(ParseErrorBranch::reduce_action(
                                err.state,
                                err.source,
                                branch_userdata,
                            ));
                            if let Some(slot) = error_input.as_deref_mut() {
                                if slot.is_none() {
                                    *slot = Some((branch_term, branch_location));
                                }
                            }
                        }
                    }
                } else {
                    let mut branch_userdata = userdata.as_ref().unwrap().clone();

                    match self.reduce_planned(
                        reduction,
                        node,
                        term.as_ref().unwrap(),
                        &mut pass,
                        false,
                        &mut branch_userdata,
                    ) {
                        Ok(next_node) => {
                            shift_allowed |= pass;
                            match self.apply_feed_plan(
                                container,
                                reduction.next_plan,
                                next_node,
                                term.as_ref().unwrap().clone(),
                                location.as_ref().unwrap().clone(),
                                branch_userdata,
                                error_input.as_deref_mut(),
                            ) {
                                Ok(()) => {
                                    shifted = true;
                                }
                                Err(FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove)) => {
                                    if let Some(previous) = failed_branch.replace(branch_to_remove)
                                    {
                                        self.pool.try_remove_node_subtree_recursive(previous.node);
                                    }
                                }
                                Err(FailedFeedPlan::FailedAndAlreadyRemoved) => {}
                            }
                        }
                        Err(err) => {
                            shift_allowed |= pass;
                            self.branch_errors.push(ParseErrorBranch::reduce_action(
                                err.state,
                                err.source,
                                branch_userdata,
                            ));
                            if let Some(slot) = error_input.as_deref_mut() {
                                if slot.is_none() {
                                    *slot = Some((
                                        term.as_ref().unwrap().clone(),
                                        location.as_ref().unwrap().clone(),
                                    ));
                                }
                            }
                        }
                    }
                }

                if let Some(next_sibling) = reduction.next_sibling {
                    reduction_id = next_sibling;
                } else {
                    break;
                }
            }

            let mut shift = plan.shift;
            if !shift_allowed && shift.is_some() {
                self.pool.try_remove_node_recursive(node);
                node_removed = true;
                shift = None;
            }

            if let Some(shift) = shift {
                if let Some(branch_to_remove) = failed_branch {
                    self.pool
                        .try_remove_node_subtree_recursive(branch_to_remove.node);
                }
                self.shift_terminal_for_plan(
                    node,
                    shift,
                    plan.next_sub_offset,
                    term.unwrap(),
                    location.unwrap(),
                    userdata.unwrap(),
                );
                return Ok(());
            } else if shifted {
                if let Some(branch_to_remove) = failed_branch {
                    self.pool
                        .try_remove_node_subtree_recursive(branch_to_remove.node);
                }
                if !node_removed
                    && !reused_node_kept
                    && self.pool.node_is_live(node)
                    && self.pool.node(node).is_exclusive()
                {
                    self.pool.try_remove_node_recursive(node);
                }
                return Ok(());
            } else {
                if let (Some(slot), Some(term), Some(location)) = (error_input, term, location) {
                    if slot.is_none() {
                        *slot = Some((term, location));
                    }
                }
                return match failed_branch {
                    Some(failed_branch) => {
                        Err(FailedFeedPlan::FailedAndNeedsRemoval(failed_branch))
                    }
                    None if node_removed => Err(FailedFeedPlan::FailedAndAlreadyRemoved),
                    None => Err(FailedFeedPlan::FailedAndNeedsRemoval(
                        FailedBranchToRemove { node },
                    )),
                };
            }
        }
    }

    fn discard_branch_node(&mut self, node: NodeId) {
        self.pool.try_remove_node_subtree_recursive(node);
    }

    fn cloned_no_action_branch_errors_from<'a>(
        &'a self,
        branches: impl Iterator<Item = &'a Branch<Data::UserData>>,
    ) -> Vec<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>
    where
        Data::UserData: Clone,
    {
        branches
            .map(|branch| {
                ParseErrorBranch::no_action(self.pool.state(branch.node), branch.userdata.clone())
            })
            .collect()
    }

    fn push_no_action_branch_error(&mut self, branch: Branch<Data::UserData>) {
        let state = self.pool.state(branch.node);
        self.discard_branch_node(branch.node);
        self.branch_errors
            .push(ParseErrorBranch::no_action(state, branch.userdata));
    }

    fn push_fallback_no_action_branch_errors(&mut self) {
        while let Some(branch) = self.fallback_branches.pop() {
            self.push_no_action_branch_error(branch);
        }
    }

    fn take_branch_errors(
        &mut self,
    ) -> Vec<ParseErrorBranch<Data::ReduceActionError, Data::UserData>> {
        std::mem::take(&mut self.branch_errors)
    }

    fn discard_fallback_branches(&mut self) {
        while let Some(branch) = self.fallback_branches.pop() {
            self.discard_branch_node(branch.node);
        }
    }

    fn panic_mode(
        &mut self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex>,
        mut node: NodeId,
        userdata: Data::UserData,
        extra_state_stack: &mut Vec<StateIndex>,
    ) where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
    {
        use crate::Location;
        let mut error_location_preserved = None;
        let start_sub_offset = self.pool.sub_offset(node);
        let mut total_popped = 0usize;

        let (pop_count, plan_id) = loop {
            if !self.pool.node(node).is_exclusive() {
                self.pool.try_remove_node(node);
                return;
            }

            let node_len = self.pool.node(node).len();
            let mut pop_count = 0;
            let mut found_plan = None;

            for retained_len in (1..=node_len).rev() {
                extra_state_stack.clear();
                let eff_offset =
                    start_sub_offset.saturating_sub(total_popped.min(u16::MAX as usize) as u16);

                if let Some(plan_id) = container.plan_feed(
                    &self.pool,
                    self.tables,
                    extra_state_stack,
                    Some(NodeSubRange::new(
                        node,
                        NonZeroUsize::new(retained_len).unwrap(),
                    )),
                    eff_offset,
                    P::TermClass::ERROR,
                ) {
                    found_plan = Some(plan_id);
                    break;
                }

                pop_count += 1;
                total_popped += 1;
            }

            if let Some(plan_id) = found_plan {
                break (pop_count, plan_id);
            } else {
                error_location_preserved = Some(if let Some(prev) = error_location_preserved {
                    Data::Location::new(
                        std::iter::once(&prev).chain(self.pool.location_iter(node)),
                        pop_count + 1,
                    )
                } else {
                    Data::Location::new(self.pool.location_iter(node), pop_count)
                });

                if let Some(parent) = self.pool.try_remove_node(node) {
                    node = parent;
                    continue;
                } else {
                    return;
                }
            }
        };

        let error_location = if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(std::iter::empty(), 0)
        } else if let Some(prev) = error_location_preserved {
            Data::Location::new(
                std::iter::once(&prev).chain(self.pool.location_iter(node)),
                pop_count + 1,
            )
        } else {
            Data::Location::new(self.pool.location_iter(node), pop_count)
        };
        let node_ = self.pool.node_mut(node);
        let l = node_.len() - pop_count;
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            node_.location_stack.truncate(l);
        }
        node_.state_stack.truncate(l);
        // Chain states have no `ERROR` transition or reductions, so panic unwinding
        // always pops strictly past any active chain before `plan_id` can succeed.
        node_.sub_offset = 0;
        node_.data_stack.truncate(l);
        #[cfg(feature = "tree")]
        {
            let l = node_.tree_stack.len() - pop_count;
            node_.tree_stack.truncate(l);
        }
        debug_assert!(
            !self.tables.is_chain_state(self.pool.state(node)),
            "panic-mode unwind stopped on chain state {}",
            self.pool.state(node)
        );
        match self.apply_feed_plan(
            container,
            plan_id,
            node,
            TerminalSymbol::Error,
            error_location,
            userdata,
            None,
        ) {
            Ok(()) => {}
            Err(FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove)) => {
                self.pool
                    .try_remove_node_subtree_recursive(branch_to_remove.node);
            }
            Err(FailedFeedPlan::FailedAndAlreadyRemoved) => {}
        }
    }

    /// Feed one terminal with location to parser, and update state stack.
    ///
    /// Each active GLR branch is first checked with the same CFG simulation used by `can_feed`.
    /// Branches rejected by that simulation are `NoAction` branches and are the only branches
    /// eligible for panic-mode recovery. If at least one branch can grammatically shift the
    /// terminal, recovery is not entered; failed sibling branches are returned in
    /// `FeedSuccess::errors`.
    ///
    /// Branch lifecycle for one lookahead:
    ///
    /// - A branch that only reaches `NoAction` has not mutated its stack or user data. If no branch
    ///   succeeds, it is restored into `current_branches` and the context remains reusable.
    /// - A branch that fails in a reduce action is consumed; its user data moves into
    ///   `ParseErrorBranch::ReduceAction`.
    /// - If any branch succeeds, only successful branches remain active. Failed sibling branches
    ///   are reported in `FeedSuccess::errors`.
    /// - If no branch succeeds and no reusable `NoAction` branch remains, the whole context is
    ///   consumed and later feeds or accepts return a consumed-context error.
    pub fn feed_location(
        &mut self,
        term: P::Term,
        location: Data::Location,
    ) -> Result<
        FeedSuccess<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
        ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>,
    >
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        use crate::Location;

        if self.is_consumed() {
            return Err(self.context_consumed_error(TerminalSymbol::Terminal(term), location));
        }

        let class = P::TermClass::from_term(&term);

        // Fast path: single active exclusive branch with a pure terminal shift (no reductions).
        // Shift directly onto the exclusive node by move without building a feed plan or cloning.
        if self.current_branches.len() == 1 {
            let branch_node = self.current_branches[0].node;
            let node_ref = self.pool.node(branch_node);
            if node_ref.is_exclusive() {
                let (last_state, sub_offset) = if let Some(&top_state) = node_ref.state_stack.last()
                {
                    (top_state.into_usize(), node_ref.sub_offset)
                } else {
                    (
                        self.pool.state(branch_node),
                        self.pool.sub_offset(branch_node),
                    )
                };

                let direct_shift = match self.tables.term_action(last_state, class) {
                    Some(action) => {
                        if action.reduce().is_none() {
                            action.shift().map(|shift| (shift, 0u16))
                        } else {
                            None
                        }
                    }
                    None => {
                        if P::HAS_CHAINS {
                            if let Some(step) =
                                self.tables.chain_step(last_state, sub_offset as usize)
                            {
                                if class.to_usize() == step.expected.to_usize() {
                                    Some((step.target, step.next_offset))
                                } else {
                                    None
                                }
                            } else {
                                None
                            }
                        } else {
                            None
                        }
                    }
                };

                if let Some((shift, next_sub_offset)) = direct_shift {
                    debug_assert!(self.branch_errors.is_empty());
                    debug_assert!(self.fallback_branches.is_empty());
                    debug_assert!(self.next_branches.is_empty());

                    let node_ = self.pool.node_mut(branch_node);
                    node_.state_stack.push(shift.state);
                    node_.sub_offset = next_sub_offset;
                    if !Data::ELIDE_NOOP_LOCATION_STACK {
                        node_.location_stack.push(location);
                    }
                    #[cfg(feature = "tree")]
                    {
                        if shift.push {
                            node_.tree_stack.push(crate::tree::Tree::new_terminal(
                                TerminalSymbol::Terminal(term.clone()),
                            ));
                            node_.data_stack.push(Data::new_terminal(term));
                        } else {
                            node_.tree_stack.push(crate::tree::Tree::new_terminal(
                                TerminalSymbol::Terminal(term),
                            ));
                            node_.data_stack.push(Data::new_empty());
                        }
                    }
                    #[cfg(not(feature = "tree"))]
                    {
                        if shift.push {
                            node_.data_stack.push(Data::new_terminal(term));
                        } else {
                            node_.data_stack.push(Data::new_empty());
                        }
                    }

                    return Ok(FeedSuccess { errors: None });
                }
            }
        }

        self.branch_errors.clear();
        self.fallback_branches.clear();
        self.next_branches.clear();

        let mut feedable_branch_found = false;
        let mut accepted_branch_found = false;
        let mut container = std::mem::take(&mut self.feed_plan_container);
        let mut extra_state_stack = container.take_extra_state_stack();
        if self.current_branches.len() == 1 {
            // Single active branch: move `term` and `location` into `apply_feed_plan` without
            // pre-cloning, recovering them only if a reduce action or branch failure needs them.
            let Branch { node, userdata } = self.current_branches.pop().unwrap();
            let node_range =
                FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, node);

            let plan_id = if P::HAS_CHAINS {
                container.plan_feed_with::<true, _, _>(
                    &self.pool,
                    self.tables,
                    &mut extra_state_stack,
                    node_range,
                    self.pool.sub_offset(node),
                    class,
                )
            } else {
                container.plan_feed_with::<false, _, _>(
                    &self.pool,
                    self.tables,
                    &mut extra_state_stack,
                    node_range,
                    0,
                    class,
                )
            };
            if let Some(plan_id) = plan_id {
                container.put_extra_state_stack(extra_state_stack);
                let mut saved_error_input = None;
                let applied = self.apply_feed_plan(
                    &container,
                    plan_id,
                    node,
                    TerminalSymbol::Terminal(term),
                    location,
                    userdata,
                    Some(&mut saved_error_input),
                );
                self.feed_plan_container = container;

                return match applied {
                    Ok(()) => {
                        debug_assert!(!self.next_branches.is_empty());
                        let errors = if self.branch_errors.is_empty() {
                            None
                        } else {
                            let (saved_term, saved_location) = saved_error_input.expect(
                                "saved error input must be populated when branch_errors is non-empty",
                            );
                            Some(ParseError {
                                term: saved_term,
                                location: saved_location,
                                branch_errors: self.take_branch_errors(),
                                context_consumed: false,
                            })
                        };
                        std::mem::swap(&mut self.current_branches, &mut self.next_branches);
                        Ok(FeedSuccess { errors })
                    }
                    Err(failed) => {
                        if let FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove) = failed {
                            self.pool
                                .try_remove_node_subtree_recursive(branch_to_remove.node);
                        }
                        debug_assert!(self.next_branches.is_empty());
                        self.consumed = true;
                        let (saved_term, saved_location) = saved_error_input
                            .expect("saved error input must be populated when feed plan fails");
                        Err(ParseError {
                            term: saved_term,
                            location: saved_location,
                            branch_errors: self.take_branch_errors(),
                            context_consumed: false,
                        })
                    }
                };
            } else {
                self.fallback_branches.push(Branch::new(node, userdata));
            }
        } else {
            while let Some(Branch { node, userdata }) = self.current_branches.pop() {
                // Plan before mutating the graph-structured stack so syntax failures stay cleanly
                // separated from semantic reduce-action failures.
                extra_state_stack.clear();
                let node_range =
                    FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, node);

                let plan_id = if P::HAS_CHAINS {
                    container.plan_feed_with::<true, _, _>(
                        &self.pool,
                        self.tables,
                        &mut extra_state_stack,
                        node_range,
                        self.pool.sub_offset(node),
                        class,
                    )
                } else {
                    container.plan_feed_with::<false, _, _>(
                        &self.pool,
                        self.tables,
                        &mut extra_state_stack,
                        node_range,
                        0,
                        class,
                    )
                };
                if let Some(plan_id) = plan_id {
                    feedable_branch_found = true;

                    // Once the CFG admits this terminal, later failures are semantic/runtime branch
                    // pruning and must not be reclassified as syntax recovery input.
                    match self.apply_feed_plan(
                        &container,
                        plan_id,
                        node,
                        TerminalSymbol::Terminal(term.clone()),
                        location.clone(),
                        userdata,
                        None,
                    ) {
                        Ok(()) => {
                            accepted_branch_found = true;
                        }
                        Err(FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove)) => {
                            self.pool
                                .try_remove_node_subtree_recursive(branch_to_remove.node);
                        }
                        Err(FailedFeedPlan::FailedAndAlreadyRemoved) => {}
                    }
                } else {
                    // Keep grammatical `NoAction` branches only as recovery candidates; a surviving
                    // sibling branch makes recovery inappropriate for this lookahead.
                    self.fallback_branches.push(Branch::new(node, userdata));
                }
            }
        }
        container.put_extra_state_stack(extra_state_stack);

        if !accepted_branch_found {
            debug_assert!(self.next_branches.is_empty());

            if !P::ERROR_USED || feedable_branch_found {
                // Recovery is reserved for pure syntax failure. Branches that only saw `NoAction`
                // have not mutated their stacks, so they are restored even when sibling branches
                // were consumed by reduce-action failures.
                let no_action_branch_errors =
                    self.cloned_no_action_branch_errors_from(self.fallback_branches.iter());
                std::mem::swap(&mut self.current_branches, &mut self.fallback_branches);
                self.branch_errors.extend(no_action_branch_errors);
                if self.current_branches.is_empty() {
                    self.consumed = true;
                }
                self.feed_plan_container = container;

                return Err(ParseError {
                    term: TerminalSymbol::Terminal(term),
                    location,
                    branch_errors: self.take_branch_errors(),
                    context_consumed: false,
                });
            }

            let no_action_branch_errors =
                self.cloned_no_action_branch_errors_from(self.fallback_branches.iter());
            let mut extra_state_stack = container.take_extra_state_stack();
            while let Some(Branch { node, userdata }) = self.fallback_branches.pop() {
                // Recovery searches only concrete branch stacks; the implicit root state precedes
                // the virtual start symbol and cannot accept a synthetic `error`.
                self.panic_mode(&mut container, node, userdata, &mut extra_state_stack);
            }
            container.put_extra_state_stack(extra_state_stack);

            if self.next_branches.is_empty() {
                self.branch_errors.extend(no_action_branch_errors);
                self.feed_plan_container = container;
                self.consumed = true;
                Err(ParseError {
                    term: TerminalSymbol::Terminal(term),
                    location,
                    branch_errors: self.take_branch_errors(),
                    context_consumed: false,
                })
            } else {
                debug_assert!(self.current_branches.is_empty());
                std::mem::swap(&mut self.current_branches, &mut self.next_branches);
                let mut extra_state_stack = container.take_extra_state_stack();
                // `error` was feed, now check with the original terminal symbol again.
                // If the original terminal is still not accepted, it is part of the `error`.
                while let Some(Branch {
                    node: error_node,
                    userdata,
                }) = self.current_branches.pop()
                {
                    extra_state_stack.clear();
                    let node_range = FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(
                        &self.pool, error_node,
                    );

                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut extra_state_stack,
                        node_range,
                        self.pool.sub_offset(error_node),
                        class,
                    ) {
                        // After shifting `error`, the original lookahead is a normal feed again:
                        // it may need nullable reductions before the terminal shift is visible.
                        match self.apply_feed_plan(
                            &container,
                            plan_id,
                            error_node,
                            TerminalSymbol::Terminal(term.clone()),
                            location.clone(),
                            userdata,
                            None,
                        ) {
                            Ok(()) => {}
                            Err(FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove)) => {
                                self.pool
                                    .try_remove_node_subtree_recursive(branch_to_remove.node);
                            }
                            Err(FailedFeedPlan::FailedAndAlreadyRemoved) => {}
                        }
                    } else {
                        // Otherwise the lookahead is part of the `error`; merge it so
                        // diagnostics report the full discarded range.
                        if !Data::ELIDE_NOOP_LOCATION_STACK {
                            let new_location = Data::Location::new(
                                std::iter::once(&location)
                                    .chain(self.pool.location_iter(error_node)),
                                2, // error node + fed token
                            );
                            let node = self.pool.node_mut(error_node);
                            *node.location_stack.last_mut().unwrap() = new_location;
                        }

                        self.next_branches.push(Branch::new(error_node, userdata));
                    }
                }
                container.put_extra_state_stack(extra_state_stack);

                if self.next_branches.is_empty() {
                    self.feed_plan_container = container;
                    self.consumed = true;
                    Err(ParseError {
                        term: TerminalSymbol::Terminal(term),
                        location,
                        branch_errors: self.take_branch_errors(),
                        context_consumed: false,
                    })
                } else {
                    // A recovered branch keeps the feed successful. Semantic failures from sibling
                    // recovery branches are still surfaced, matching ordinary GLR branch pruning.
                    let errors = if self.branch_errors.is_empty() {
                        None
                    } else {
                        Some(ParseError {
                            term: TerminalSymbol::Terminal(term),
                            location: location.clone(),
                            branch_errors: self.take_branch_errors(),
                            context_consumed: false,
                        })
                    };

                    std::mem::swap(&mut self.current_branches, &mut self.next_branches);
                    // Recovery consumed or absorbed the lookahead, so the original syntax failure
                    // has been transformed into live recovery branches.
                    self.feed_plan_container = container;
                    Ok(FeedSuccess { errors })
                }
            }
        } else {
            debug_assert!(!self.next_branches.is_empty());
            // Surviving original branches define feed success; sibling failures are diagnostics,
            // not a fatal parse result.
            let errors = if self.fallback_branches.is_empty() && self.branch_errors.is_empty() {
                None
            } else {
                self.push_fallback_no_action_branch_errors();
                self.discard_fallback_branches();
                Some(ParseError {
                    term: TerminalSymbol::Terminal(term),
                    location,
                    branch_errors: self.take_branch_errors(),
                    context_consumed: false,
                })
            };
            std::mem::swap(&mut self.current_branches, &mut self.next_branches);
            self.feed_plan_container = container;
            Ok(FeedSuccess { errors })
        }
    }

    /// Check if `term` can be feeded to current state.
    /// This does not simulate for reduce action error, or panic mode.
    /// So this function will return `false` even if term can be shifted as `error` token,
    /// and will return `true` if `Err` variant is returned by `reduce_action`.
    pub fn can_feed(&self, term: &P::Term) -> bool {
        !self.is_consumed() && self.can_feed_class(P::TermClass::from_term(term))
    }

    fn can_feed_class(&self, class: P::TermClass) -> bool {
        let mut container = self.can_feed_plan_container.borrow_mut();
        let mut extra_state_stack = container.take_extra_state_stack();
        let can_feed = self.current_branches.iter().any(|branch| {
            let node = branch.node;
            extra_state_stack.clear();

            let node_range =
                FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, node);
            container
                .plan_feed(
                    &self.pool,
                    self.tables,
                    &mut extra_state_stack,
                    node_range,
                    self.pool.sub_offset(node),
                    class,
                )
                .is_some()
        });
        container.put_extra_state_stack(extra_state_stack);
        can_feed
    }

    /// Check if current context can enter panic mode.
    pub fn can_panic(&self) -> bool {
        if self.is_consumed() {
            return false;
        }
        // if `error` token was not used in the grammar, early return here
        if !P::ERROR_USED {
            return false;
        }

        let mut container = self.can_feed_plan_container.borrow_mut();
        let mut extra_state_stack = container.take_extra_state_stack();

        let can_panic = self.current_branches.iter().any(|branch| {
            let mut node = branch.node;
            let mut len = self.pool.node(node).len();
            let start_sub_offset = self.pool.sub_offset(node);
            let mut total_popped = 0usize;

            if len > 0 {
                loop {
                    extra_state_stack.clear();
                    let eff_offset =
                        start_sub_offset.saturating_sub(total_popped.min(u16::MAX as usize) as u16);

                    if container
                        .plan_feed(
                            &self.pool,
                            self.tables,
                            &mut extra_state_stack,
                            Some(NodeSubRange::new(node, NonZeroUsize::new(len).unwrap())),
                            eff_offset,
                            P::TermClass::ERROR,
                        )
                        .is_some()
                    {
                        return true;
                    } else {
                        len -= 1;
                        total_popped += 1;
                        if len == 0 {
                            if let Some(parent) = self.pool.node(node).parent {
                                node = parent;
                                len = self.pool.node(parent).len();
                            } else {
                                break;
                            }
                        }
                    }
                }
            }

            // State 0 is the implicit root before virtual start and cannot accept `error`.
            false
        });
        container.put_extra_state_stack(extra_state_stack);
        can_panic
    }

    /// Feed eof symbol with default zero-length location from the end of stream.
    ///
    /// EOF uses the same branch lifecycle as `feed_location`: successful branches move to
    /// `next_branches`; `NoAction` branches are restored when no branch accepts; reduce-action
    /// failures consume only their branch. The context is consumed only when no reusable branch
    /// remains, or when acceptance succeeds and accepted values are moved out.
    fn feed_eof(
        &mut self,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        use crate::location::Location;

        let eof_location = if let Some(branch) = self.current_branches.first() {
            Data::Location::new(self.pool.location_iter(branch.node), 0)
        } else {
            Data::Location::new(std::iter::empty(), 0)
        };

        if self.is_consumed() {
            return Err(self.context_consumed_error(TerminalSymbol::Eof, eof_location));
        }

        self.branch_errors.clear();
        self.fallback_branches.clear();
        self.next_branches.clear();

        let mut container = std::mem::take(&mut self.feed_plan_container);
        let mut feedable_branch_found = false;
        let mut extra_state_stack = container.take_extra_state_stack();
        while let Some(Branch { node, userdata }) = self.current_branches.pop() {
            let node_eof_location = Data::Location::new(self.pool.location_iter(node), 0);

            extra_state_stack.clear();
            let node_range =
                FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, node);

            if let Some(plan_id) = container.plan_feed(
                &self.pool,
                self.tables,
                &mut extra_state_stack,
                node_range,
                self.pool.sub_offset(node),
                P::TermClass::EOF,
            ) {
                feedable_branch_found = true;
                match self.apply_feed_plan(
                    &container,
                    plan_id,
                    node,
                    TerminalSymbol::Eof,
                    node_eof_location,
                    userdata,
                    None,
                ) {
                    Ok(()) => {}
                    Err(FailedFeedPlan::FailedAndNeedsRemoval(branch_to_remove)) => {
                        self.pool
                            .try_remove_node_subtree_recursive(branch_to_remove.node);
                    }
                    Err(FailedFeedPlan::FailedAndAlreadyRemoved) => {}
                }
            } else {
                self.fallback_branches.push(Branch::new(node, userdata));
            }
        }
        container.put_extra_state_stack(extra_state_stack);

        // next_branches is empty; invalid terminal was given
        // check for panic mode
        // and restore nodes to original state from fallback_branches
        if self.next_branches.is_empty() {
            let no_action_branch_errors =
                self.cloned_no_action_branch_errors_from(self.fallback_branches.iter());
            std::mem::swap(&mut self.current_branches, &mut self.fallback_branches);
            self.branch_errors.extend(no_action_branch_errors);
            if self.current_branches.is_empty() {
                debug_assert!(feedable_branch_found);
                self.consumed = true;
            }
            self.feed_plan_container = container;

            Err(ParseError {
                term: TerminalSymbol::Eof,
                location: eof_location,
                branch_errors: self.take_branch_errors(),
                context_consumed: false,
            })
        } else {
            self.discard_fallback_branches();
            std::mem::swap(&mut self.current_branches, &mut self.next_branches);
            self.feed_plan_container = container;
            Ok(())
        }
    }

    /// Check if current context can be terminated and get the start value.
    pub fn can_accept(&self) -> bool {
        !self.is_consumed() && self.can_feed_class(P::TermClass::EOF)
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
> Default for Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES>
where
    Data::UserData: Default,
{
    fn default() -> Self {
        Self::new(Default::default())
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
> Clone for Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES>
where
    Node<Data, StateIndex>: Clone,
    Data::UserData: Clone,
{
    fn clone(&self) -> Self {
        Context {
            pool: self.pool.clone(),
            current_branches: self.current_branches.clone(),
            next_branches: Default::default(),
            branch_errors: Default::default(),
            consumed: self.consumed,
            fallback_branches: Default::default(),
            feed_plan_container: Default::default(),
            can_feed_plan_container: Default::default(),
            tables: self.tables,
            _phantom: std::marker::PhantomData,
        }
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
> std::fmt::Debug for Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES>
where
    Data: std::fmt::Debug,
    Data::UserData: std::fmt::Debug,
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let branches: Vec<_> = self
            .current_branches
            .iter()
            .enumerate()
            .map(|(index, branch)| {
                let node = branch.node;
                let userdata = &branch.userdata;
                let mut state_stack: Vec<_> = self.pool.state_iter(node).collect();
                state_stack.reverse();
                let mut data_stack: Vec<_> = self.pool.data_iter(node).collect();
                data_stack.reverse();

                BranchDebug {
                    index,
                    state: self.pool.state(node),
                    state_stack,
                    data_stack,
                    userdata,
                }
            })
            .collect();

        f.debug_struct("Context")
            .field("branch_count", &self.current_branches.len())
            .field("branches", &branches)
            .finish()
    }
}

#[cfg(all(test, feature = "builder"))]
mod tests {
    use std::cell::Cell;
    use std::sync::OnceLock;

    use super::*;
    use crate::builder::{DiagnosticCollector, Grammar as BuilderGrammar};
    use crate::parser::state::IntermediateState;
    use crate::parser::table::{ArrayVec, IntermediateTables, RuleInfo, SparseFlatTables};
    use crate::production::Precedence;
    use crate::symbol::Symbol;

    thread_local! {
        static TERM_CLONES: Cell<usize> = const { Cell::new(0) };
        static LOCATION_CLONES: Cell<usize> = const { Cell::new(0) };
        static USERDATA_CLONES: Cell<usize> = const { Cell::new(0) };
        static DATA_CLONES: Cell<usize> = const { Cell::new(0) };
    }

    #[derive(Debug, PartialEq, Eq)]
    struct CountedTerm(char);

    impl Clone for CountedTerm {
        fn clone(&self) -> Self {
            TERM_CLONES.with(|c| c.set(c.get() + 1));
            CountedTerm(self.0)
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    struct CountedLocation(u32);

    impl Clone for CountedLocation {
        fn clone(&self) -> Self {
            LOCATION_CLONES.with(|c| c.set(c.get() + 1));
            CountedLocation(self.0)
        }
    }

    impl Location for CountedLocation {
        fn new<'a>(mut stack: impl Iterator<Item = &'a Self> + Clone, len: usize) -> Self
        where
            Self: 'a,
        {
            if len == 0 {
                CountedLocation(0)
            } else {
                CountedLocation(stack.next().map(|l| l.0).unwrap_or(0))
            }
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    struct CountedUserData {
        fail_rule: Option<usize>,
        suppress_shift: bool,
        steps: Vec<usize>,
    }

    impl Clone for CountedUserData {
        fn clone(&self) -> Self {
            USERDATA_CLONES.with(|c| c.set(c.get() + 1));
            CountedUserData {
                fail_rule: self.fail_rule,
                suppress_shift: self.suppress_shift,
                steps: self.steps.clone(),
            }
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
    enum TestTerm {
        A,
        B,
        C,
        Error,
        Eof,
        Start,
    }

    impl TerminalClass for TestTerm {
        type Term = CountedTerm;
        const ERROR: Self = TestTerm::Error;
        const EOF: Self = TestTerm::Eof;

        fn from_term(term: &Self::Term) -> Self {
            match term.0 {
                'a' => TestTerm::A,
                'b' => TestTerm::B,
                'c' => TestTerm::C,
                _ => TestTerm::Error,
            }
        }

        fn from_virtual_start(_branch_idx: u32) -> Self {
            TestTerm::Start
        }

        fn to_usize(&self) -> usize {
            *self as usize
        }

        fn as_str(&self) -> &'static str {
            match self {
                TestTerm::A => "'a'",
                TestTerm::B => "'b'",
                TestTerm::C => "'c'",
                TestTerm::Error => "error",
                TestTerm::Eof => "eof",
                TestTerm::Start => "start",
            }
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
    enum TestNonTerm {
        Aug,
        S,
        B,
        A,
    }

    impl NonTerminal for TestNonTerm {
        fn to_usize(&self) -> usize {
            *self as usize
        }

        fn as_str(&self) -> &'static str {
            match self {
                TestNonTerm::Aug => "Aug",
                TestNonTerm::S => "S",
                TestNonTerm::B => "B",
                TestNonTerm::A => "A",
            }
        }

        fn nonterm_type(&self) -> Option<crate::parser::nonterminal::NonTerminalType> {
            None
        }
    }

    #[derive(Debug, PartialEq, Eq)]
    enum TestData {
        Token(CountedTerm),
        Tag(&'static str),
        Empty,
    }

    impl Clone for TestData {
        fn clone(&self) -> Self {
            DATA_CLONES.with(|c| c.set(c.get() + 1));
            match self {
                TestData::Token(t) => TestData::Token(t.clone()),
                TestData::Tag(s) => TestData::Tag(s),
                TestData::Empty => TestData::Empty,
            }
        }
    }

    struct StartS;
    impl StartExtractor<TestData> for StartS {
        type StartType = &'static str;
        const BRANCH_INDEX: u32 = 0;

        fn extract(value: TestData) -> Option<Self::StartType> {
            match value {
                TestData::Tag(s) => Some(s),
                _ => None,
            }
        }
    }

    impl SemanticValue for TestData {
        type Term = CountedTerm;
        type NonTerm = TestNonTerm;
        type ReduceActionError = &'static str;
        type UserData = CountedUserData;
        type Location = CountedLocation;

        fn new_empty() -> Self {
            TestData::Empty
        }

        fn new_terminal(term: Self::Term) -> Self {
            TestData::Token(term)
        }

        fn reduce_action(
            data_stack: &mut Vec<Self>,
            location_stack: &mut Vec<Self::Location>,
            _push_data: bool,
            rule_index: usize,
            shift: &mut bool,
            _lookahead: &TerminalSymbol<Self::Term>,
            user_data: &mut Self::UserData,
            _location0: &mut Self::Location,
        ) -> Result<(), Self::ReduceActionError> {
            user_data.steps.push(rule_index);
            if user_data.suppress_shift {
                *shift = false;
            }
            if user_data.fail_rule == Some(rule_index) {
                return Err("forced_reduce_failure");
            }
            match rule_index {
                0 => {
                    data_stack.truncate(data_stack.len() - 3);
                    location_stack.truncate(location_stack.len() - 3);
                    data_stack.push(TestData::Empty);
                }
                1 => {
                    // S -> B 'b' 'c'
                    data_stack.truncate(data_stack.len() - 3);
                    location_stack.truncate(location_stack.len() - 3);
                    data_stack.push(TestData::Tag("linear"));
                }
                2 => {
                    // B -> A
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    data_stack.push(TestData::Tag("b"));
                }
                3 => {
                    // A -> 'a'
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    data_stack.push(TestData::Tag("a"));
                }
                4 => {
                    // S -> 'a' 'b' 'c' (shift/reduce or fork alternative)
                    data_stack.truncate(data_stack.len() - 3);
                    location_stack.truncate(location_stack.len() - 3);
                    data_stack.push(TestData::Tag("shift_branch"));
                }
                _ => unreachable!(),
            }
            Ok(())
        }
    }

    fn build_tables(
        with_sr_conflict: bool,
    ) -> SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<usize, 4>, usize> {
        let mut g = BuilderGrammar::<TerminalSymbol<char>, TestNonTerm>::new();
        let a = Symbol::Terminal(TerminalSymbol::Terminal('a'));
        let b = Symbol::Terminal(TerminalSymbol::Terminal('b'));
        let c = Symbol::Terminal(TerminalSymbol::Terminal('c'));
        let start = Symbol::Terminal(TerminalSymbol::VirtualStart(0));
        let eof = Symbol::Terminal(TerminalSymbol::Eof);

        g.add_rule(
            TestNonTerm::Aug,
            vec![start, Symbol::NonTerminal(TestNonTerm::S), eof],
            Precedence::None,
            0,
        );
        g.add_rule(
            TestNonTerm::S,
            vec![Symbol::NonTerminal(TestNonTerm::B), b, c],
            Precedence::None,
            0,
        );
        g.add_rule(
            TestNonTerm::B,
            vec![Symbol::NonTerminal(TestNonTerm::A)],
            Precedence::None,
            0,
        );
        g.add_rule(TestNonTerm::A, vec![a], Precedence::None, 0);
        if with_sr_conflict {
            g.add_rule(TestNonTerm::S, vec![a, b, c], Precedence::None, 0);
        }

        let mut diags = DiagnosticCollector::new(true);
        let states = g.build(TestNonTerm::Aug, &mut diags).unwrap().states;

        let map_term = |t: TerminalSymbol<char>| match t {
            TerminalSymbol::Terminal('a') => TestTerm::A,
            TerminalSymbol::Terminal('b') => TestTerm::B,
            TerminalSymbol::Terminal('c') => TestTerm::C,
            TerminalSymbol::Terminal(_) | TerminalSymbol::Error => TestTerm::Error,
            TerminalSymbol::Eof => TestTerm::Eof,
            TerminalSymbol::VirtualStart(_) => TestTerm::Start,
        };

        let state_rows = states
            .into_iter()
            .map(|s| {
                let raw: IntermediateState<_, _> = s.into();
                IntermediateState {
                    shift_goto_map_term: raw
                        .shift_goto_map_term
                        .into_iter()
                        .map(|(t, target)| (map_term(t), target))
                        .collect(),
                    shift_goto_map_nonterm: raw.shift_goto_map_nonterm,
                    reduce_map: raw
                        .reduce_map
                        .into_iter()
                        .map(|(t, rules)| (map_term(t), rules))
                        .collect(),
                    shift_first_terms: raw.shift_first_terms.into_iter().map(map_term).collect(),
                    chain: raw.chain.map(|ch| crate::parser::state::IntermediateChain {
                        steps: ch
                            .steps
                            .into_iter()
                            .map(|(t, p)| (map_term(t), p))
                            .collect(),
                        target: ch.target,
                    }),
                    ruleset: raw.ruleset,
                }
            })
            .collect();

        let rules = g
            .rules
            .iter()
            .map(|r| RuleInfo {
                lhs: r.rule.lhs,
                len: r.rule.rhs.len(),
            })
            .collect();

        SparseFlatTables::from(IntermediateTables { state_rows, rules })
    }

    struct LinearParser;
    impl Parser for LinearParser {
        type Term = CountedTerm;
        type TermClass = TestTerm;
        type NonTerm = TestNonTerm;
        type StateIndex = usize;
        type ReduceRules = ArrayVec<usize, 4>;
        type Tables = SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<usize, 4>, usize>;
        const ERROR_USED: bool = false;

        fn get_tables() -> &'static Self::Tables {
            static TABLES: OnceLock<
                SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<usize, 4>, usize>,
            > = OnceLock::new();
            TABLES.get_or_init(|| build_tables(false))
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

    struct ConflictParser;
    impl Parser for ConflictParser {
        type Term = CountedTerm;
        type TermClass = TestTerm;
        type NonTerm = TestNonTerm;
        type StateIndex = usize;
        type ReduceRules = ArrayVec<usize, 4>;
        type Tables = SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<usize, 4>, usize>;
        const ERROR_USED: bool = false;

        fn get_tables() -> &'static Self::Tables {
            static TABLES: OnceLock<
                SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<usize, 4>, usize>,
            > = OnceLock::new();
            TABLES.get_or_init(|| build_tables(true))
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

    #[test]
    fn single_branch_direct_shift_and_linear_reduce_perform_zero_clones() {
        let mut ctx = Context::<LinearParser, TestData, StartS, usize, 4>::new(CountedUserData {
            fail_rule: None,
            suppress_shift: false,
            steps: Vec::new(),
        });

        TERM_CLONES.with(|c| c.set(0));
        LOCATION_CLONES.with(|c| c.set(0));
        USERDATA_CLONES.with(|c| c.set(0));
        DATA_CLONES.with(|c| c.set(0));

        // Pure shift on 'a' (direct-shift fast path).
        let r = ctx
            .feed_location(CountedTerm('a'), CountedLocation(1))
            .unwrap();
        assert!(r.errors.is_none());
        ctx.debug_check();

        // Linear 2-step reduction (A -> 'a', B -> A) followed by shift on 'b'.
        let r = ctx
            .feed_location(CountedTerm('b'), CountedLocation(2))
            .unwrap();
        assert!(r.errors.is_none());
        ctx.debug_check();

        // Pure shift on 'c' (direct-shift fast path).
        let r = ctx
            .feed_location(CountedTerm('c'), CountedLocation(3))
            .unwrap();
        assert!(r.errors.is_none());
        ctx.debug_check();

        let (val, userdata) = ctx.accept().unwrap();
        assert_eq!(val, "linear");
        assert_eq!(userdata.steps, vec![3, 2, 1]);

        #[cfg(not(feature = "tree"))]
        assert_eq!(TERM_CLONES.with(Cell::get), 0);
        assert_eq!(LOCATION_CLONES.with(Cell::get), 0);
        assert_eq!(USERDATA_CLONES.with(Cell::get), 0);
        assert_eq!(DATA_CLONES.with(Cell::get), 0);
    }

    #[test]
    fn single_branch_move_recovers_error_input_on_linear_reduce_failure_and_no_action() {
        let mut ctx = Context::<LinearParser, TestData, StartS, usize, 4>::new(CountedUserData {
            fail_rule: Some(2),
            suppress_shift: false,
            steps: Vec::new(),
        });

        // NoAction on single branch preserves term/location and restores the branch.
        let no_act = ctx
            .feed_location(CountedTerm('c'), CountedLocation(99))
            .unwrap_err();
        assert_eq!(no_act.term, TerminalSymbol::Terminal(CountedTerm('c')));
        assert_eq!(no_act.location, CountedLocation(99));
        assert!(!no_act.context_consumed);
        assert_eq!(ctx.len_paths(), 1);
        ctx.debug_check();

        ctx.feed_location(CountedTerm('a'), CountedLocation(1))
            .unwrap();

        // Linear reduction fails on rule 2 (B -> A): must return moved term & location and consume.
        let err = ctx
            .feed_location(CountedTerm('b'), CountedLocation(42))
            .unwrap_err();
        assert_eq!(err.term, TerminalSymbol::Terminal(CountedTerm('b')));
        assert_eq!(err.location, CountedLocation(42));
        assert!(!err.context_consumed);
        assert_eq!(err.branch_errors.len(), 1);

        let consumed = ctx
            .feed_location(CountedTerm('c'), CountedLocation(43))
            .unwrap_err();
        assert!(consumed.context_consumed);
    }

    #[test]
    fn single_branch_move_recovers_error_input_on_fork_partial_error_and_shift_suppress() {
        // 1. Shift/reduce conflict where reduction fails on rule 3 (A -> 'a'), shift survives:
        //    must return Ok(FeedSuccess { errors: Some(ParseError) }) with exact term/location.
        let mut ctx = Context::<ConflictParser, TestData, StartS, usize, 4>::new(CountedUserData {
            fail_rule: Some(3),
            suppress_shift: false,
            steps: Vec::new(),
        });
        ctx.feed_location(CountedTerm('a'), CountedLocation(1))
            .unwrap();
        let res = ctx
            .feed_location(CountedTerm('b'), CountedLocation(77))
            .unwrap();
        let partial = res
            .errors
            .expect("pruned failing reduction must be reported in FeedSuccess::errors");
        assert_eq!(partial.term, TerminalSymbol::Terminal(CountedTerm('b')));
        assert_eq!(partial.location, CountedLocation(77));
        assert_eq!(partial.branch_errors.len(), 1);
        ctx.debug_check();

        ctx.feed_location(CountedTerm('c'), CountedLocation(78))
            .unwrap();
        let (val, _) = ctx.accept().unwrap();
        assert_eq!(val, "shift_branch");

        // 2. Shift/reduce conflict where reduction sets `*shift = false` and fails on rule 3:
        //    both reduction and suppressed shift fail, returning Err(ParseError) with exact term/location.
        let mut ctx = Context::<ConflictParser, TestData, StartS, usize, 4>::new(CountedUserData {
            fail_rule: Some(3),
            suppress_shift: true,
            steps: Vec::new(),
        });
        ctx.feed_location(CountedTerm('a'), CountedLocation(1))
            .unwrap();
        let err = ctx
            .feed_location(CountedTerm('b'), CountedLocation(88))
            .unwrap_err();
        assert_eq!(err.term, TerminalSymbol::Terminal(CountedTerm('b')));
        assert_eq!(err.location, CountedLocation(88));
        assert!(!err.context_consumed);
        assert_eq!(err.branch_errors.len(), 1);
        assert!(
            ctx.feed_location(CountedTerm('c'), CountedLocation(89))
                .unwrap_err()
                .context_consumed
        );
    }
}
