use std::cell::RefCell;
use std::collections::BTreeSet;
use std::collections::VecDeque;
use std::hash::Hash;
use std::hash::Hasher;
use std::num::NonZeroUsize;

use arrayvec::ArrayVec;
use rustc_hash::FxHashSet;

use super::Node;
use super::NodeId;
use super::ParseError;
use super::ParseErrorBranch;
use super::node::NodePool;
use super::plan::FeedPlanContainer;
use super::plan::NodeSubRange;
use super::plan::expected_token_from_simulated_stack;

use crate::Location;
use crate::TerminalSymbol;
use crate::parser::Parser;
use crate::parser::nonterminal::NonTerminal;
use crate::parser::semantic_value::SemanticValue;
use crate::parser::semantic_value::StartExtractor;
use crate::parser::table::Index;
use crate::parser::table::ParserTables;
use crate::parser::table::ShiftTarget;
use crate::parser::terminalclass::TerminalClass;
use crate::production::ShiftReduceOrder;

#[derive(Clone)]
struct ActiveBranch<UserData> {
    node: NodeId,
    userdata: UserData,
}

#[derive(Clone)]
struct BufferedInput<Term, TermClass, Location> {
    term: TerminalSymbol<Term>,
    class: TermClass,
    location: Location,
}

#[derive(Clone)]
enum CheckpointKind<StateIndex, Location, const MAX_REDUCE_RULES: usize> {
    /// Choice point created mid-feed for a lookahead terminal at `input_index`.
    ///
    /// For `ReduceFirst` conflicts, untried reductions (`remaining_reduces`) are attempted before
    /// `pending_shift` so reduce actions can dynamically suppress shifts via `*shift = false`.
    /// For `ShiftFirst` conflicts, the shift is executed immediately and `pending_shift` is `None`
    /// while all reductions are saved in `remaining_reduces`.
    PendingActions {
        remaining_reduces: ArrayVec<usize, MAX_REDUCE_RULES>,
        pending_shift: Option<ShiftTarget<StateIndex>>,
        shift_allowed: bool,
    },
    /// Branch already materialized at `input_index` before consuming that lookahead.
    ///
    /// Created when a failed `feed`/`accept` restores multiple `NoAction` branches so future
    /// feeds can retry every restored branch without replaying earlier tokens.
    FreshLookahead,
    /// `NoAction` branch saved for lazy panic-mode recovery at `input_index`.
    PanicRecovery,
    /// Mid-panic-mode choice point while shifting `TerminalSymbol::Error` at `input_index`.
    ///
    /// After shifting `error`, the branch still needs to feed or absorb `input_buffer[input_index]`.
    PendingErrorActions {
        remaining_reduces: ArrayVec<usize, MAX_REDUCE_RULES>,
        pending_shift: Option<ShiftTarget<StateIndex>>,
        shift_allowed: bool,
        error_location: Location,
    },
}

#[derive(Clone)]
struct Checkpoint<UserData, StateIndex, Location, const MAX_REDUCE_RULES: usize> {
    node: NodeId,
    userdata: UserData,
    /// Logical token index in the input stream where this checkpoint resumes.
    ///
    /// Because DFS always advances forward from the top checkpoint, `input_index` is
    /// monotonically non-decreasing from `checkpoints[0]` to `checkpoints[last]`.
    input_index: usize,
    kind: CheckpointKind<StateIndex, Location, MAX_REDUCE_RULES>,
}

enum StepEntry<StateIndex> {
    Fresh,
    SingleReduction {
        rule_index: usize,
        /// Continuation plan index in `self.feed_plan_container` when advancing within the same
        /// token step; `None` when resuming from a checkpoint (where `feed_plan_container` may
        /// have been overwritten by later tokens).
        next_plan: Option<usize>,
    },
    BranchReduction {
        rule_index: usize,
        checkpoint_idx: usize,
        has_shift: bool,
        /// Continuation plan index in `self.feed_plan_container` within the same token step, or
        /// `None` when resuming from a checkpoint.
        next_plan: Option<usize>,
    },
    ResumeShift(ShiftTarget<StateIndex>, u16),
}

enum StepOutcome<UserData, ReduceActionError> {
    Shifted(ActiveBranch<UserData>),
    NoAction(ActiveBranch<UserData>),
    ReduceError {
        state: usize,
        source: ReduceActionError,
        userdata: UserData,
    },
}

struct ReduceFailure<Source> {
    state: usize,
    source: Source,
}

enum ReplayTarget<'a, Term, TermClass, Location> {
    /// Target is an owned newly fed terminal at `next_input_index`.
    Terminal {
        input: &'a mut Option<BufferedInput<Term, TermClass, Location>>,
    },
    /// Target is EOF at `next_input_index`.
    Eof,
    /// Target is just reaching `next_input_index` without feeding a new token (used by `discard_branch`).
    None,
}

/// Deduplication key for pure-CFG checkpoint simulation in `can_feed` / `expected_token`.
#[derive(Clone)]
struct SimStack<StateIndex> {
    node_range: Option<NodeSubRange>,
    extra: Vec<StateIndex>,
    sub_offset: u16,
}

impl<StateIndex: Index> PartialEq for SimStack<StateIndex> {
    fn eq(&self, other: &Self) -> bool {
        self.node_range == other.node_range
            && self.sub_offset == other.sub_offset
            && self.extra.len() == other.extra.len()
            && self
                .extra
                .iter()
                .zip(other.extra.iter())
                .all(|(a, b)| a.into_usize() == b.into_usize())
    }
}

impl<StateIndex: Index> Eq for SimStack<StateIndex> {}

impl<StateIndex: Index> Hash for SimStack<StateIndex> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.node_range.hash(state);
        self.sub_offset.hash(state);
        self.extra.len().hash(state);
        for s in &self.extra {
            s.into_usize().hash(state);
        }
    }
}

/// Backtracking depth-first GLR parsing context.
///
/// Unlike the breadth-first [`super::BfsContext`], this
/// context advances only one active parse branch at a time and records choice points as checkpoints
/// whenever a lookahead encounters multiple valid CFG actions. If the active branch fails on a
/// later token (or is explicitly discarded via [`Context::discard_branch`]), the context backtracks
/// to the most recent checkpoint and replays buffered inputs from that point.
///
/// # Performance Characteristics
///
/// On deterministic spans with no live checkpoints, stack segments, `UserData`, and fed tokens are
/// mutated or moved in place with **zero token buffering and zero cloning**, approaching
/// deterministic parser performance. The trade-off is that if the active branch fails after a long
/// ambiguous span, buffered tokens must be replayed from the checkpoint.
///
/// # Query Semantics
///
/// `&self` query methods ([`Context::can_feed`], [`Context::can_accept`], [`Context::can_panic`],
/// and [`Context::expected_token`]) simulate unvisited checkpoints across buffered tokens using
/// **pure CFG transitions only** without replaying `reduce_action`s. Consequently, an unvisited
/// checkpoint that would be pruned by a semantic error (`Err` or `*shift = false`) on an earlier
/// buffered token may temporarily still contribute to those query results until replay occurs
/// during `feed()`/`accept()`.
pub struct Context<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex,
    const MAX_REDUCE_RULES: usize,
> {
    pool: NodePool<Data, StateIndex>,

    /// The single currently active parse branch, or `None` once the context is consumed.
    active: Option<ActiveBranch<Data::UserData>>,

    /// Stack of DFS backtracking checkpoints sorted non-decreasingly by `input_index`.
    checkpoints: Vec<Checkpoint<Data::UserData, StateIndex, Data::Location, MAX_REDUCE_RULES>>,

    /// Ring buffer of accepted tokens from `buffer_start_index` up to `next_input_index`.
    ///
    /// Kept empty whenever no live checkpoint exists so deterministic spans pay zero buffering
    /// and zero token cloning overhead.
    input_buffer: VecDeque<BufferedInput<P::Term, P::TermClass, Data::Location>>,

    /// Logical token index of `input_buffer[0]` (equals `next_input_index` when buffer is empty).
    buffer_start_index: usize,

    /// Logical token index of the next token to be fed.
    next_input_index: usize,

    /// Reusable CFG-only feed plan container.
    feed_plan_container: FeedPlanContainer<P::NonTerm, StateIndex>,

    /// Reusable plan container for `&self` query methods (`can_feed`, `can_accept`, `can_panic`).
    can_feed_plan_container: RefCell<FeedPlanContainer<P::NonTerm, StateIndex>>,

    /// Decoded parser tables shared across all branches.
    tables: &'static P::Tables,
    _phantom: std::marker::PhantomData<(P, Start)>,
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
> Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES>
{
    /// Create a new DFS GLR parsing context initialized with `userdata`.
    pub fn new(userdata: Data::UserData) -> Self {
        P::__assert_rusty_lr_parser_version_compatible();
        let mut context = Context {
            pool: Default::default(),
            active: None,
            checkpoints: Vec::new(),
            input_buffer: VecDeque::new(),
            buffer_start_index: 0,
            next_input_index: 0,
            feed_plan_container: Default::default(),
            can_feed_plan_container: Default::default(),
            tables: P::get_tables(),
            _phantom: std::marker::PhantomData,
        };
        let root_node = context.pool.new_node();
        context.active = Some(ActiveBranch {
            node: root_node,
            userdata,
        });
        context.init_start_branch(Start::BRANCH_INDEX);
        context
    }

    /// Create a new DFS GLR parsing context using `Default::default()` as user data.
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
        let root_node_idx = self.active.as_ref().unwrap().node;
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

    /// Returns `true` when no active parse branch remains (the context has been consumed).
    pub fn is_empty(&self) -> bool {
        self.active.is_none()
    }

    fn is_consumed(&self) -> bool {
        self.active.is_none()
    }

    /// Returns the number of live backtracking checkpoints currently held by this context.
    pub fn checkpoint_count(&self) -> usize {
        self.checkpoints.len()
    }

    /// Borrow the user data for the current active parse branch.
    pub fn userdata(&self) -> &Data::UserData {
        self.active
            .as_ref()
            .map(|branch| &branch.userdata)
            .expect("userdata() requires an active DFS GLR branch")
    }

    /// Borrow the user data for the current active branch as an iterator.
    pub fn userdata_all(&self) -> impl Iterator<Item = &Data::UserData> {
        self.active.iter().map(|branch| &branch.userdata)
    }

    /// Mutably borrow the user data for the current active parse branch.
    pub fn userdata_mut(&mut self) -> &mut Data::UserData {
        self.active
            .as_mut()
            .map(|branch| &mut branch.userdata)
            .expect("userdata_mut() requires an active DFS GLR branch")
    }

    /// Mutably borrow the user data for the current active branch as an iterator.
    pub fn userdata_all_mut(&mut self) -> impl Iterator<Item = &mut Data::UserData> {
        self.active.iter_mut().map(|branch| &mut branch.userdata)
    }

    /// Get the current parser state of the active branch.
    pub fn state(&self) -> usize {
        self.active
            .as_ref()
            .map(|branch| self.pool.state(branch.node))
            .expect("state() requires an active DFS GLR branch")
    }

    /// Get the current parser state of the active branch as an iterator (for symmetry with BFS).
    pub fn states(&self) -> impl Iterator<Item = usize> + '_ {
        self.active
            .iter()
            .map(|branch| self.pool.state(branch.node))
    }

    /// Get an iterator over the active branch's state stack (from top to root).
    pub fn state_stack(&self) -> impl Iterator<Item = usize> + '_ {
        self.active
            .iter()
            .flat_map(|branch| self.pool.state_iter(branch.node))
    }

    /// For debugging: get the syntax tree list of the active branch from root to top.
    #[cfg(feature = "tree")]
    pub fn to_tree_list(&self) -> crate::tree::TreeList<Data::Term, Data::NonTerm>
    where
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        let branch = self
            .active
            .as_ref()
            .expect("to_tree_list() requires an active DFS GLR branch");
        let mut trees: Vec<_> = self.pool.tree_iter(branch.node).cloned().collect();
        trees.reverse();
        crate::tree::TreeList { trees }
    }

    /// For debugging: verifies node-pool reachability, reference counts, and buffer invariants.
    pub fn debug_check(&self) {
        let roots = self
            .active
            .iter()
            .map(|branch| branch.node)
            .chain(self.checkpoints.iter().map(|cp| cp.node));
        let cp_nodes = self.checkpoints.iter().map(|cp| cp.node);
        self.pool.debug_check(roots, cp_nodes);

        // Verify checkpoint ordering and input buffer bounds.
        for window in self.checkpoints.windows(2) {
            assert!(
                window[0].input_index <= window[1].input_index,
                "checkpoints input_index not monotonic: {} > {}",
                window[0].input_index,
                window[1].input_index
            );
        }
        if let Some(first_cp) = self.checkpoints.first() {
            assert!(
                first_cp.input_index <= self.next_input_index,
                "checkpoint input_index {} exceeds next_input_index {}",
                first_cp.input_index,
                self.next_input_index
            );
            assert!(
                self.buffer_start_index <= first_cp.input_index,
                "buffer_start_index {} > oldest checkpoint input_index {}",
                self.buffer_start_index,
                first_cp.input_index
            );
            assert_eq!(
                self.buffer_start_index + self.input_buffer.len(),
                self.next_input_index,
                "input_buffer range mismatch"
            );
        } else {
            assert!(
                self.input_buffer.is_empty(),
                "input_buffer must be empty when no checkpoints exist"
            );
        }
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

    fn clear_all_checkpoints(&mut self) {
        while let Some(cp) = self.checkpoints.pop() {
            self.pool.unpin_and_release(cp.node);
        }
    }

    fn trim_input_buffer(&mut self) {
        if let Some(first_cp) = self.checkpoints.first() {
            let needed_from = first_cp.input_index;
            while self.buffer_start_index < needed_from && !self.input_buffer.is_empty() {
                self.input_buffer.pop_front();
                self.buffer_start_index += 1;
            }
            if self.input_buffer.is_empty() {
                self.buffer_start_index = self.next_input_index;
            }
        } else {
            self.input_buffer.clear();
            self.buffer_start_index = self.next_input_index;
        }
    }

    fn push_accepted_input_if_needed(
        &mut self,
        input: BufferedInput<P::Term, P::TermClass, Data::Location>,
        input_index: usize,
    ) {
        if !self.checkpoints.is_empty() {
            if self.input_buffer.is_empty() {
                self.buffer_start_index = input_index;
            }
            debug_assert_eq!(
                self.buffer_start_index + self.input_buffer.len(),
                input_index
            );
            self.input_buffer.push_back(input);
        }
    }

    fn plan_feed_for_node(&mut self, node: NodeId, class: P::TermClass) -> Option<usize> {
        let container = &mut self.feed_plan_container;
        let mut extra_state_stack = container.take_extra_state_stack();
        let node_range =
            FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, node);
        let sub_offset = if P::HAS_CHAINS {
            self.pool.sub_offset(node)
        } else {
            0
        };
        let plan_id = if P::HAS_CHAINS {
            container.plan_feed_with::<true, _, _>(
                &self.pool,
                self.tables,
                &mut extra_state_stack,
                node_range,
                sub_offset,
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
        container.put_extra_state_stack(extra_state_stack);
        plan_id
    }

    fn execute_reduce(
        pool: &mut NodePool<Data, StateIndex>,
        tables: &'static P::Tables,
        node: NodeId,
        rule_index: usize,
        term: &TerminalSymbol<P::Term>,
        shift: &mut bool,
        can_reuse_node_for_reduce: bool,
        userdata: &mut Data::UserData,
    ) -> Result<NodeId, ReduceFailure<Data::ReduceActionError>>
    where
        Data: Clone,
        P::Term: Clone,
    {
        let rule_info = *tables.rule(rule_index);
        let count = rule_info.len;
        let mut new_location = if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(std::iter::empty(), 0)
        } else {
            Data::Location::new(pool.location_iter(node), count)
        };

        let node_to_shift = pool.prepare_reduce_node(node, count, count, can_reuse_node_for_reduce);

        let last_state = pool.state(node_to_shift);
        let Some(next_nonterm_shift) = tables.shift_goto_nonterm(last_state, rule_info.lhs) else {
            unreachable!(
                "unreachable: nonterminal shift should always succeed after reduce operation, but failed for nonterminal '{}' from state {:?}",
                rule_info.lhs.as_str(),
                last_state
            );
        };

        let node_mut = pool.node_mut(node_to_shift);
        #[cfg(feature = "tree")]
        let trees = node_mut
            .tree_stack
            .split_off(node_mut.tree_stack.len() - count);

        match Data::reduce_action(
            &mut node_mut.data_stack,
            &mut node_mut.location_stack,
            next_nonterm_shift.push,
            rule_index,
            shift,
            term,
            userdata,
            &mut new_location,
        ) {
            Ok(_) => {
                node_mut.state_stack.push(next_nonterm_shift.state);
                node_mut.sub_offset = 0;
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    node_mut.location_stack.push(new_location);
                }
                #[cfg(feature = "tree")]
                {
                    node_mut
                        .tree_stack
                        .push(crate::tree::Tree::new_nonterminal(rule_info.lhs, trees));
                }
                Ok(node_to_shift)
            }
            Err(err) => {
                let state = pool.state(node_to_shift);
                pool.release_node_recursive(node_to_shift);
                Err(ReduceFailure { state, source: err })
            }
        }
    }

    fn update_checkpoint_after_reduce(&mut self, checkpoint_idx: usize, pass: bool) {
        debug_assert_eq!(checkpoint_idx, self.checkpoints.len() - 1);
        let should_pop = match &mut self.checkpoints[checkpoint_idx].kind {
            CheckpointKind::PendingActions {
                remaining_reduces,
                pending_shift,
                shift_allowed,
            }
            | CheckpointKind::PendingErrorActions {
                remaining_reduces,
                pending_shift,
                shift_allowed,
                ..
            } => {
                *shift_allowed |= pass;
                remaining_reduces.is_empty() && (pending_shift.is_none() || !*shift_allowed)
            }
            _ => unreachable!("expected PendingActions or PendingErrorActions checkpoint"),
        };
        if should_pop {
            let cp = self.checkpoints.pop().unwrap();
            self.pool.unpin_and_release(cp.node);
        }
    }

    fn shift_node_for_terminal(
        &mut self,
        node: NodeId,
        shift: ShiftTarget<StateIndex>,
        next_sub_offset: u16,
        term: Option<TerminalSymbol<P::Term>>,
        location: Data::Location,
    ) -> NodeId
    where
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

        if shift.push {
            let term = term.expect("term required when shift.push is true");
            #[cfg(feature = "tree")]
            node_
                .tree_stack
                .push(crate::tree::Tree::new_terminal(term.clone()));
            match term {
                TerminalSymbol::Terminal(t) => {
                    node_.data_stack.push(Data::new_terminal(t));
                }
                TerminalSymbol::Error | TerminalSymbol::Eof | TerminalSymbol::VirtualStart(_) => {
                    node_.data_stack.push(Data::new_empty());
                }
            }
        } else {
            #[cfg(feature = "tree")]
            {
                let tree_term = term.expect("term required when tree feature is enabled");
                node_
                    .tree_stack
                    .push(crate::tree::Tree::new_terminal(tree_term));
            }
            node_.data_stack.push(Data::new_empty());
        }

        shift_node
    }

    /// Extract the next DFS action from `self.feed_plan_container.plans[plan_id]` and push a
    /// `PendingActions` (or `PendingErrorActions` when `error_location` is `Some`) checkpoint
    /// whenever multiple alternatives exist.
    #[inline]
    fn enter_plan_actions(
        &mut self,
        plan_id: usize,
        node: NodeId,
        userdata: Data::UserData,
        input_index: usize,
        error_location: Option<&Data::Location>,
    ) -> (Data::UserData, StepEntry<StateIndex>)
    where
        Data::UserData: Clone,
    {
        let plan = self.feed_plan_container.plans[plan_id];
        let shift = plan.shift;
        let Some(first_rid) = plan.first_reduction else {
            return (
                userdata,
                StepEntry::ResumeShift(shift.unwrap(), plan.next_sub_offset),
            );
        };
        let first_red = self.feed_plan_container.reductions[first_rid];
        if first_red.next_sibling.is_none() && shift.is_none() {
            return (
                userdata,
                StepEntry::SingleReduction {
                    rule_index: first_red.rule_index,
                    next_plan: Some(first_red.next_plan),
                },
            );
        }

        if let Some(shift_target) = shift
            && plan.shift_reduce_order == ShiftReduceOrder::ShiftFirst
        {
            debug_assert_eq!(plan.next_sub_offset, 0);
            let mut reduces = ArrayVec::<usize, MAX_REDUCE_RULES>::new();
            let mut cur_red = Some(first_rid);
            while let Some(rid) = cur_red {
                let r = self.feed_plan_container.reductions[rid];
                reduces.push(r.rule_index);
                cur_red = r.next_sibling;
            }
            let branch_userdata = userdata.clone();
            self.pool.pin_node(node);
            let kind = match error_location {
                Some(loc) => CheckpointKind::PendingErrorActions {
                    remaining_reduces: reduces,
                    pending_shift: None,
                    shift_allowed: false,
                    error_location: loc.clone(),
                },
                None => CheckpointKind::PendingActions {
                    remaining_reduces: reduces,
                    pending_shift: None,
                    shift_allowed: false,
                },
            };
            self.checkpoints.push(Checkpoint {
                node,
                userdata,
                input_index,
                kind,
            });
            (
                branch_userdata,
                StepEntry::ResumeShift(shift_target, plan.next_sub_offset),
            )
        } else {
            debug_assert_eq!(plan.next_sub_offset, 0);
            let mut remaining_reduces = ArrayVec::<usize, MAX_REDUCE_RULES>::new();
            let mut cur_red = first_red.next_sibling;
            while let Some(rid) = cur_red {
                let r = self.feed_plan_container.reductions[rid];
                remaining_reduces.push(r.rule_index);
                cur_red = r.next_sibling;
            }
            let branch_userdata = userdata.clone();
            self.pool.pin_node(node);
            let cp_idx = self.checkpoints.len();
            let kind = match error_location {
                Some(loc) => CheckpointKind::PendingErrorActions {
                    remaining_reduces,
                    pending_shift: shift,
                    shift_allowed: false,
                    error_location: loc.clone(),
                },
                None => CheckpointKind::PendingActions {
                    remaining_reduces,
                    pending_shift: shift,
                    shift_allowed: false,
                },
            };
            self.checkpoints.push(Checkpoint {
                node,
                userdata,
                input_index,
                kind,
            });
            (
                branch_userdata,
                StepEntry::BranchReduction {
                    rule_index: first_red.rule_index,
                    checkpoint_idx: cp_idx,
                    has_shift: shift.is_some(),
                    next_plan: Some(first_red.next_plan),
                },
            )
        }
    }

    /// Run a single-token DFS step starting from `(node, userdata, entry)` using a buffered token
    /// at `input_index`.
    ///
    /// When shifting the terminal and no live checkpoint remains (`checkpoints.is_empty()`) and
    /// `input_index == buffer_start_index`, the buffered token is popped and moved directly into the
    /// stack without cloning.
    fn run_buffered_token_step(
        &mut self,
        mut node: NodeId,
        mut userdata: Data::UserData,
        input_index: usize,
        mut entry: StepEntry<StateIndex>,
    ) -> StepOutcome<Data::UserData, Data::ReduceActionError>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        loop {
            let buf_pos = input_index - self.buffer_start_index;
            let class = self.input_buffer[buf_pos].class;

            match entry {
                StepEntry::Fresh => {
                    let Some(plan_id) = self.plan_feed_for_node(node, class) else {
                        return StepOutcome::NoAction(ActiveBranch { node, userdata });
                    };
                    (userdata, entry) =
                        self.enter_plan_actions(plan_id, node, userdata, input_index, None);
                }
                StepEntry::SingleReduction {
                    rule_index,
                    next_plan,
                } => {
                    let mut pass = false;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        &self.input_buffer[buf_pos].term,
                        &mut pass,
                        true,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    None,
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::BranchReduction {
                    rule_index,
                    checkpoint_idx,
                    has_shift,
                    next_plan,
                } => {
                    let mut pass = has_shift;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        &self.input_buffer[buf_pos].term,
                        &mut pass,
                        false,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    None,
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::ResumeShift(shift_target, next_sub_offset) => {
                    let can_move_from_front =
                        self.checkpoints.is_empty() && input_index == self.buffer_start_index;
                    let (term_opt, location) = if can_move_from_front {
                        let buffered = self.input_buffer.pop_front().unwrap();
                        self.buffer_start_index += 1;
                        (Some(buffered.term), buffered.location)
                    } else {
                        let buffered = &self.input_buffer[buf_pos];
                        let need_term = shift_target.push || cfg!(feature = "tree");
                        let term_opt = if need_term {
                            Some(buffered.term.clone())
                        } else {
                            None
                        };
                        (term_opt, buffered.location.clone())
                    };
                    let shift_node = self.shift_node_for_terminal(
                        node,
                        shift_target,
                        next_sub_offset,
                        term_opt,
                        location,
                    );
                    return StepOutcome::Shifted(ActiveBranch {
                        node: shift_node,
                        userdata,
                    });
                }
            }
        }
    }

    /// Run a single-token DFS step for an owned target terminal at `input_index`.
    ///
    /// If no checkpoint exists when reaching `shift`, `input_slot` is moved directly into the
    /// stack with zero clones. Otherwise `input_slot` is kept intact for the caller to push into
    /// `input_buffer`, and `term` is cloned only if `shift.push` or `feature = "tree"` needs it.
    fn run_owned_terminal_step(
        &mut self,
        mut node: NodeId,
        mut userdata: Data::UserData,
        input_index: usize,
        input_slot: &mut Option<BufferedInput<P::Term, P::TermClass, Data::Location>>,
        mut entry: StepEntry<StateIndex>,
        feedable_flag: &mut bool,
    ) -> StepOutcome<Data::UserData, Data::ReduceActionError>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let class = input_slot.as_ref().unwrap().class;
        loop {
            match entry {
                StepEntry::Fresh => {
                    let Some(plan_id) = self.plan_feed_for_node(node, class) else {
                        return StepOutcome::NoAction(ActiveBranch { node, userdata });
                    };
                    *feedable_flag = true;
                    (userdata, entry) =
                        self.enter_plan_actions(plan_id, node, userdata, input_index, None);
                }
                StepEntry::SingleReduction {
                    rule_index,
                    next_plan,
                } => {
                    let term_ref = &input_slot.as_ref().unwrap().term;
                    let mut pass = false;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        term_ref,
                        &mut pass,
                        true,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    None,
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::BranchReduction {
                    rule_index,
                    checkpoint_idx,
                    has_shift,
                    next_plan,
                } => {
                    let term_ref = &input_slot.as_ref().unwrap().term;
                    let mut pass = has_shift;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        term_ref,
                        &mut pass,
                        false,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    None,
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::ResumeShift(shift_target, next_sub_offset) => {
                    let (term_opt, location) = if self.checkpoints.is_empty() {
                        let owned = input_slot.take().unwrap();
                        (Some(owned.term), owned.location)
                    } else {
                        let borrowed = input_slot.as_ref().unwrap();
                        let need_term = shift_target.push || cfg!(feature = "tree");
                        let term_opt = if need_term {
                            Some(borrowed.term.clone())
                        } else {
                            None
                        };
                        (term_opt, borrowed.location.clone())
                    };
                    let shift_node = self.shift_node_for_terminal(
                        node,
                        shift_target,
                        next_sub_offset,
                        term_opt,
                        location,
                    );
                    return StepOutcome::Shifted(ActiveBranch {
                        node: shift_node,
                        userdata,
                    });
                }
            }
        }
    }

    /// Run a single-token DFS step for `TerminalSymbol::Eof` at `input_index`.
    fn run_eof_step(
        &mut self,
        mut node: NodeId,
        mut userdata: Data::UserData,
        input_index: usize,
        mut entry: StepEntry<StateIndex>,
        feedable_flag: &mut bool,
    ) -> StepOutcome<Data::UserData, Data::ReduceActionError>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let eof_location = if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(std::iter::empty(), 0)
        } else {
            Data::Location::new(self.pool.location_iter(node), 0)
        };
        let term_sym: TerminalSymbol<P::Term> = TerminalSymbol::Eof;
        loop {
            match entry {
                StepEntry::Fresh => {
                    let Some(plan_id) = self.plan_feed_for_node(node, P::TermClass::EOF) else {
                        return StepOutcome::NoAction(ActiveBranch { node, userdata });
                    };
                    *feedable_flag = true;
                    (userdata, entry) =
                        self.enter_plan_actions(plan_id, node, userdata, input_index, None);
                }
                StepEntry::SingleReduction {
                    rule_index,
                    next_plan,
                } => {
                    let mut pass = false;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        &term_sym,
                        &mut pass,
                        true,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    None,
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::BranchReduction {
                    rule_index,
                    checkpoint_idx,
                    has_shift,
                    next_plan,
                } => {
                    let mut pass = has_shift;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        &term_sym,
                        &mut pass,
                        false,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    None,
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::ResumeShift(shift_target, next_sub_offset) => {
                    let shift_node = self.shift_node_for_terminal(
                        node,
                        shift_target,
                        next_sub_offset,
                        Some(TerminalSymbol::Eof),
                        eof_location,
                    );
                    return StepOutcome::Shifted(ActiveBranch {
                        node: shift_node,
                        userdata,
                    });
                }
            }
        }
    }

    /// Run a single-token DFS step for `TerminalSymbol::Error` during panic-mode recovery at
    /// `input_index`. Any branch points encountered while shifting `error` are saved as
    /// `CheckpointKind::PendingErrorActions`.
    fn run_error_shift_step(
        &mut self,
        mut node: NodeId,
        mut userdata: Data::UserData,
        input_index: usize,
        error_location: Data::Location,
        mut entry: StepEntry<StateIndex>,
    ) -> StepOutcome<Data::UserData, Data::ReduceActionError>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let term_sym: TerminalSymbol<P::Term> = TerminalSymbol::Error;
        loop {
            match entry {
                StepEntry::Fresh => {
                    let Some(plan_id) = self.plan_feed_for_node(node, P::TermClass::ERROR) else {
                        return StepOutcome::NoAction(ActiveBranch { node, userdata });
                    };
                    (userdata, entry) = self.enter_plan_actions(
                        plan_id,
                        node,
                        userdata,
                        input_index,
                        Some(&error_location),
                    );
                }
                StepEntry::SingleReduction {
                    rule_index,
                    next_plan,
                } => {
                    let mut pass = false;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        &term_sym,
                        &mut pass,
                        true,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    Some(&error_location),
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::BranchReduction {
                    rule_index,
                    checkpoint_idx,
                    has_shift,
                    next_plan,
                } => {
                    let mut pass = has_shift;
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        rule_index,
                        &term_sym,
                        &mut pass,
                        false,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            node = next_node;
                            if let Some(next_plan_id) = next_plan {
                                (userdata, entry) = self.enter_plan_actions(
                                    next_plan_id,
                                    node,
                                    userdata,
                                    input_index,
                                    Some(&error_location),
                                );
                            } else {
                                entry = StepEntry::Fresh;
                            }
                        }
                        Err(err) => {
                            self.update_checkpoint_after_reduce(checkpoint_idx, pass);
                            return StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            };
                        }
                    }
                }
                StepEntry::ResumeShift(shift_target, next_sub_offset) => {
                    let shift_node = self.shift_node_for_terminal(
                        node,
                        shift_target,
                        next_sub_offset,
                        Some(TerminalSymbol::Error),
                        error_location,
                    );
                    return StepOutcome::Shifted(ActiveBranch {
                        node: shift_node,
                        userdata,
                    });
                }
            }
        }
    }

    /// Scan `start_node` upward (read-only) for the shallowest concrete stack prefix that can
    /// shift `P::TermClass::ERROR`. Returns `(target_node, retained_len, total_popped_count)`.
    fn find_panic_unwind_target(&mut self, start_node: NodeId) -> Option<(NodeId, usize, usize)> {
        let mut container = std::mem::take(&mut self.feed_plan_container);
        let mut extra_state_stack = container.take_extra_state_stack();

        let mut node = start_node;
        let start_sub_offset = self.pool.sub_offset(start_node);
        let mut total_popped = 0usize;
        let mut found = None;

        'outer: loop {
            let node_len = self.pool.node(node).len();
            for retained_len in (1..=node_len).rev() {
                extra_state_stack.clear();
                let eff_offset =
                    start_sub_offset.saturating_sub(total_popped.min(u16::MAX as usize) as u16);
                if container
                    .plan_feed(
                        &self.pool,
                        self.tables,
                        &mut extra_state_stack,
                        Some(NodeSubRange::new(
                            node,
                            NonZeroUsize::new(retained_len).unwrap(),
                        )),
                        eff_offset,
                        P::TermClass::ERROR,
                    )
                    .is_some()
                {
                    found = Some((node, retained_len, total_popped));
                    break 'outer;
                }
                total_popped += 1;
            }

            if let Some(parent) = self.pool.node(node).parent {
                node = parent;
            } else {
                break;
            }
        }

        container.put_extra_state_stack(extra_state_stack);
        self.feed_plan_container = container;
        found
    }

    /// Unwind `start_node` to `(target_node, retained_len)` without mutating any node shared by
    /// a live checkpoint or sibling child, avoiding semantic-value clones completely.
    fn unwind_node_preserving_shared(
        &mut self,
        start_node: NodeId,
        target_node: NodeId,
        retained_len: usize,
    ) -> NodeId {
        // Release exclusively owned nodes strictly below `target_node`.
        let mut cur = start_node;
        while cur != target_node {
            if self.pool.node(cur).is_exclusive() {
                // Free `cur` without cascading into `target_node`.
                cur = self.pool.free_exclusive_node(cur).unwrap();
            } else {
                // `cur` is pinned by another checkpoint/child; stop freeing here.
                break;
            }
        }

        let target_len = self.pool.node(target_node).len();
        if self.pool.node(target_node).is_exclusive() {
            let node_ = self.pool.node_mut(target_node);
            node_.state_stack.truncate(retained_len);
            // Chain states have no `ERROR` transition or reductions, so panic unwinding
            // always pops strictly past any active chain before `ERROR` can shift.
            node_.sub_offset = 0;
            node_.data_stack.truncate(retained_len);
            if !Data::ELIDE_NOOP_LOCATION_STACK {
                node_.location_stack.truncate(retained_len);
            }
            #[cfg(feature = "tree")]
            node_.tree_stack.truncate(retained_len);
            debug_assert!(
                !self.tables.is_chain_state(self.pool.state(target_node)),
                "panic-mode unwind stopped on chain state {}",
                self.pool.state(target_node)
            );
            target_node
        } else if retained_len == target_len {
            // `target_node` itself accepted `ERROR`, so it cannot be a chain state
            // and its `sub_offset` must already be `0`.
            debug_assert!(
                !self.tables.is_chain_state(self.pool.state(target_node)),
                "panic-mode unwind stopped on chain state {}",
                self.pool.state(target_node)
            );
            debug_assert_eq!(self.pool.sub_offset(target_node), 0);
            let new_child = self.pool.new_node_with_capacity(1);
            self.pool.add_child(target_node, new_child);
            new_child
        } else {
            // Split `target_node` into `new_parent[..retained_len] <- target_node[retained_len..]`
            // so existing checkpoints pointing to `target_node` keep seeing the full logical stack
            // while recovery branches off `new_parent` with zero semantic value clones.
            let new_parent = self.pool.new_node();
            let node_ = self.pool.node_mut(target_node);

            let mut parent_data = node_.data_stack.split_off(retained_len);
            let mut parent_state = node_.state_stack.split_off(retained_len);
            let mut parent_loc = if Data::ELIDE_NOOP_LOCATION_STACK {
                Vec::new()
            } else {
                node_.location_stack.split_off(retained_len)
            };
            #[cfg(feature = "tree")]
            let mut parent_tree = node_.tree_stack.split_off(retained_len);

            std::mem::swap(&mut parent_data, &mut node_.data_stack);
            std::mem::swap(&mut parent_state, &mut node_.state_stack);
            if !Data::ELIDE_NOOP_LOCATION_STACK {
                std::mem::swap(&mut parent_loc, &mut node_.location_stack);
            }
            #[cfg(feature = "tree")]
            std::mem::swap(&mut parent_tree, &mut node_.tree_stack);

            let parent_node = self.pool.node_mut(new_parent);
            parent_node.data_stack = parent_data;
            parent_node.state_stack = parent_state;
            if !Data::ELIDE_NOOP_LOCATION_STACK {
                parent_node.location_stack = parent_loc;
            }
            #[cfg(feature = "tree")]
            {
                parent_node.tree_stack = parent_tree;
            }

            if let Some(old_parent) = self.pool.detach_from_parent(target_node) {
                self.pool.add_child(old_parent, new_parent);
            }
            self.pool.add_child(new_parent, target_node);

            let new_child = self.pool.new_node_with_capacity(1);
            self.pool.add_child(new_parent, new_child);
            debug_assert!(
                !self.tables.is_chain_state(self.pool.state(new_child)),
                "panic-mode unwind stopped on chain state {}",
                self.pool.state(new_child)
            );
            new_child
        }
    }

    /// After `TerminalSymbol::Error` has been shifted onto `error_node` at `input_index`, either
    /// feed the original lookahead at `input_index` normally or absorb it into the `error`
    /// location if the lookahead still has `NoAction`.
    fn process_lookahead_after_error(
        &mut self,
        error_branch: ActiveBranch<Data::UserData>,
        input_index: usize,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
    ) -> Result<
        ActiveBranch<Data::UserData>,
        Option<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let is_target_index = input_index == self.next_input_index;
        let outcome = if is_target_index {
            match target {
                ReplayTarget::Terminal { input } => {
                    let mut dummy_feedable = false;
                    self.run_owned_terminal_step(
                        error_branch.node,
                        error_branch.userdata,
                        input_index,
                        input,
                        StepEntry::Fresh,
                        &mut dummy_feedable,
                    )
                }
                ReplayTarget::Eof | ReplayTarget::None => {
                    unreachable!("panic recovery only runs for concrete terminal feeds")
                }
            }
        } else {
            self.run_buffered_token_step(
                error_branch.node,
                error_branch.userdata,
                input_index,
                StepEntry::Fresh,
            )
        };

        match outcome {
            StepOutcome::Shifted(branch) => Ok(branch),
            StepOutcome::NoAction(branch) => {
                // Lookahead is absorbed into the `error` symbol's location.
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    let loc_ref = if is_target_index {
                        match target {
                            ReplayTarget::Terminal { input } => &input.as_ref().unwrap().location,
                            _ => unreachable!(),
                        }
                    } else {
                        let buf_pos = input_index - self.buffer_start_index;
                        &self.input_buffer[buf_pos].location
                    };

                    let new_location = Data::Location::new(
                        std::iter::once(loc_ref).chain(self.pool.location_iter(branch.node)),
                        2,
                    );
                    // If `branch.node` is exclusive (standard case right after shifting `error`),
                    // update its top location in place; otherwise clone only that top slot into a child.
                    debug_assert!(self.pool.node(branch.node).is_exclusive());
                    let node_mut = self.pool.node_mut(branch.node);
                    *node_mut.location_stack.last_mut().unwrap() = new_location;
                }

                // If we were at the front of `input_buffer` with no checkpoints left, drop the absorbed token.
                if !is_target_index
                    && self.checkpoints.is_empty()
                    && input_index == self.buffer_start_index
                {
                    self.input_buffer.pop_front();
                    self.buffer_start_index += 1;
                }
                Ok(branch)
            }
            StepOutcome::ReduceError {
                state,
                source,
                userdata,
            } => {
                if is_target_index {
                    Err(Some(ParseErrorBranch::reduce_action(
                        state, source, userdata,
                    )))
                } else {
                    Err(None)
                }
            }
        }
    }

    /// Execute a full panic-recovery attempt for one `NoAction` branch at `input_index`.
    fn run_panic_recovery_branch(
        &mut self,
        branch: ActiveBranch<Data::UserData>,
        input_index: usize,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
    ) -> Result<
        ActiveBranch<Data::UserData>,
        Option<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let Some((target_node, retained_len, total_popped)) =
            self.find_panic_unwind_target(branch.node)
        else {
            self.pool.release_node_recursive(branch.node);
            return Err(None);
        };

        let error_location =
            Data::Location::new(self.pool.location_iter(branch.node), total_popped);
        let unwound_node =
            self.unwind_node_preserving_shared(branch.node, target_node, retained_len);

        match self.run_error_shift_step(
            unwound_node,
            branch.userdata,
            input_index,
            error_location,
            StepEntry::Fresh,
        ) {
            StepOutcome::Shifted(error_branch) => {
                self.process_lookahead_after_error(error_branch, input_index, target)
            }
            StepOutcome::NoAction(b) => {
                self.pool.release_node_recursive(b.node);
                Err(None)
            }
            StepOutcome::ReduceError {
                state,
                source,
                userdata,
            } => {
                if input_index == self.next_input_index {
                    Err(Some(ParseErrorBranch::reduce_action(
                        state, source, userdata,
                    )))
                } else {
                    Err(None)
                }
            }
        }
    }

    /// Replay tokens from `start_index` through `self.next_input_index` (inclusive if `target` is
    /// `Terminal` or `Eof`, exclusive if `target` is `None`).
    fn replay_from_branch(
        &mut self,
        mut branch: ActiveBranch<Data::UserData>,
        start_index: usize,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
        no_action_at_target: &mut Vec<ActiveBranch<Data::UserData>>,
        reduce_errors_at_target: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
        >,
        feedable_at_target: &mut bool,
    ) -> Option<ActiveBranch<Data::UserData>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        for idx in start_index..self.next_input_index {
            match self.run_buffered_token_step(branch.node, branch.userdata, idx, StepEntry::Fresh)
            {
                StepOutcome::Shifted(next) => {
                    branch = next;
                }
                StepOutcome::NoAction(dead) => {
                    self.pool.release_node_recursive(dead.node);
                    return None;
                }
                StepOutcome::ReduceError { .. } => {
                    return None;
                }
            }
        }

        let target_idx = self.next_input_index;
        match target {
            ReplayTarget::None => Some(branch),
            ReplayTarget::Terminal { input } => {
                match self.run_owned_terminal_step(
                    branch.node,
                    branch.userdata,
                    target_idx,
                    input,
                    StepEntry::Fresh,
                    feedable_at_target,
                ) {
                    StepOutcome::Shifted(next) => Some(next),
                    StepOutcome::NoAction(na) => {
                        no_action_at_target.push(na);
                        None
                    }
                    StepOutcome::ReduceError {
                        state,
                        source,
                        userdata,
                    } => {
                        reduce_errors_at_target
                            .push(ParseErrorBranch::reduce_action(state, source, userdata));
                        None
                    }
                }
            }
            ReplayTarget::Eof => {
                match self.run_eof_step(
                    branch.node,
                    branch.userdata,
                    target_idx,
                    StepEntry::Fresh,
                    feedable_at_target,
                ) {
                    StepOutcome::Shifted(next) => Some(next),
                    StepOutcome::NoAction(na) => {
                        no_action_at_target.push(na);
                        None
                    }
                    StepOutcome::ReduceError {
                        state,
                        source,
                        userdata,
                    } => {
                        reduce_errors_at_target
                            .push(ParseErrorBranch::reduce_action(state, source, userdata));
                        None
                    }
                }
            }
        }
    }

    /// Backtrack through `self.checkpoints` until a branch succeeds at `target` (or all
    /// checkpoints are exhausted).
    fn backtrack_until_success(
        &mut self,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
        no_action_at_target: &mut Vec<ActiveBranch<Data::UserData>>,
        reduce_errors_at_target: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
        >,
        feedable_at_target: &mut bool,
    ) -> Option<ActiveBranch<Data::UserData>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        while !self.checkpoints.is_empty() {
            let cp_idx = self.checkpoints.len() - 1;
            let cp_input_index = self.checkpoints[cp_idx].input_index;

            enum ResumePlan<UserData, StateIndex, Location> {
                Skip,
                Fresh(ActiveBranch<UserData>),
                Action {
                    branch: ActiveBranch<UserData>,
                    entry: StepEntry<StateIndex>,
                },
                PanicRecovery(ActiveBranch<UserData>),
                ErrorAction {
                    branch: ActiveBranch<UserData>,
                    entry: StepEntry<StateIndex>,
                    error_location: Location,
                },
            }

            let plan = match &mut self.checkpoints[cp_idx].kind {
                CheckpointKind::FreshLookahead => {
                    let cp = self.checkpoints.pop().unwrap();
                    self.pool.unpin_node(cp.node);
                    ResumePlan::Fresh(ActiveBranch {
                        node: cp.node,
                        userdata: cp.userdata,
                    })
                }
                CheckpointKind::PanicRecovery => {
                    let cp = self.checkpoints.pop().unwrap();
                    self.pool.unpin_node(cp.node);
                    ResumePlan::PanicRecovery(ActiveBranch {
                        node: cp.node,
                        userdata: cp.userdata,
                    })
                }
                CheckpointKind::PendingActions {
                    remaining_reduces,
                    pending_shift,
                    shift_allowed,
                } => {
                    if !remaining_reduces.is_empty() {
                        let rule_index = remaining_reduces.remove(0);
                        let is_last = remaining_reduces.is_empty() && pending_shift.is_none();
                        if is_last {
                            let cp = self.checkpoints.pop().unwrap();
                            self.pool.unpin_node(cp.node);
                            ResumePlan::Action {
                                branch: ActiveBranch {
                                    node: cp.node,
                                    userdata: cp.userdata,
                                },
                                entry: StepEntry::SingleReduction {
                                    rule_index,
                                    next_plan: None,
                                },
                            }
                        } else {
                            let has_shift = pending_shift.is_some();
                            let node = self.checkpoints[cp_idx].node;
                            let userdata = self.checkpoints[cp_idx].userdata.clone();
                            ResumePlan::Action {
                                branch: ActiveBranch { node, userdata },
                                entry: StepEntry::BranchReduction {
                                    rule_index,
                                    checkpoint_idx: cp_idx,
                                    has_shift,
                                    next_plan: None,
                                },
                            }
                        }
                    } else if let Some(shift) = *pending_shift {
                        let allowed = *shift_allowed;
                        let cp = self.checkpoints.pop().unwrap();
                        if allowed {
                            self.pool.unpin_node(cp.node);
                            ResumePlan::Action {
                                branch: ActiveBranch {
                                    node: cp.node,
                                    userdata: cp.userdata,
                                },
                                entry: StepEntry::ResumeShift(shift, 0),
                            }
                        } else {
                            self.pool.unpin_and_release(cp.node);
                            ResumePlan::Skip
                        }
                    } else {
                        let cp = self.checkpoints.pop().unwrap();
                        self.pool.unpin_and_release(cp.node);
                        ResumePlan::Skip
                    }
                }
                CheckpointKind::PendingErrorActions {
                    remaining_reduces,
                    pending_shift,
                    shift_allowed,
                    error_location,
                } => {
                    if !remaining_reduces.is_empty() {
                        let rule_index = remaining_reduces.remove(0);
                        let is_last = remaining_reduces.is_empty() && pending_shift.is_none();
                        if is_last {
                            let cp = self.checkpoints.pop().unwrap();
                            self.pool.unpin_node(cp.node);
                            let CheckpointKind::PendingErrorActions { error_location, .. } =
                                cp.kind
                            else {
                                unreachable!()
                            };
                            ResumePlan::ErrorAction {
                                branch: ActiveBranch {
                                    node: cp.node,
                                    userdata: cp.userdata,
                                },
                                entry: StepEntry::SingleReduction {
                                    rule_index,
                                    next_plan: None,
                                },
                                error_location,
                            }
                        } else {
                            let has_shift = pending_shift.is_some();
                            let error_location = error_location.clone();
                            let node = self.checkpoints[cp_idx].node;
                            let userdata = self.checkpoints[cp_idx].userdata.clone();
                            ResumePlan::ErrorAction {
                                branch: ActiveBranch { node, userdata },
                                entry: StepEntry::BranchReduction {
                                    rule_index,
                                    checkpoint_idx: cp_idx,
                                    has_shift,
                                    next_plan: None,
                                },
                                error_location,
                            }
                        }
                    } else if let Some(shift) = *pending_shift {
                        let allowed = *shift_allowed;
                        let cp = self.checkpoints.pop().unwrap();
                        if allowed {
                            self.pool.unpin_node(cp.node);
                            let CheckpointKind::PendingErrorActions { error_location, .. } =
                                cp.kind
                            else {
                                unreachable!()
                            };
                            ResumePlan::ErrorAction {
                                branch: ActiveBranch {
                                    node: cp.node,
                                    userdata: cp.userdata,
                                },
                                entry: StepEntry::ResumeShift(shift, 0),
                                error_location,
                            }
                        } else {
                            self.pool.unpin_and_release(cp.node);
                            ResumePlan::Skip
                        }
                    } else {
                        let cp = self.checkpoints.pop().unwrap();
                        self.pool.unpin_and_release(cp.node);
                        ResumePlan::Skip
                    }
                }
            };

            let maybe_shifted_at_cp = match plan {
                ResumePlan::Skip => continue,
                ResumePlan::Fresh(branch) => {
                    if let Some(done) = self.replay_from_branch(
                        branch,
                        cp_input_index,
                        target,
                        no_action_at_target,
                        reduce_errors_at_target,
                        feedable_at_target,
                    ) {
                        return Some(done);
                    }
                    continue;
                }
                ResumePlan::Action { branch, entry } => {
                    if cp_input_index == self.next_input_index {
                        let outcome = match target {
                            ReplayTarget::Terminal { input } => self.run_owned_terminal_step(
                                branch.node,
                                branch.userdata,
                                cp_input_index,
                                input,
                                entry,
                                feedable_at_target,
                            ),
                            ReplayTarget::Eof => self.run_eof_step(
                                branch.node,
                                branch.userdata,
                                cp_input_index,
                                entry,
                                feedable_at_target,
                            ),
                            ReplayTarget::None => {
                                unreachable!(
                                    "PendingActions checkpoint cannot exist at next_input_index during discard_branch"
                                )
                            }
                        };
                        match outcome {
                            StepOutcome::Shifted(done) => return Some(done),
                            StepOutcome::NoAction(na) => {
                                no_action_at_target.push(na);
                                continue;
                            }
                            StepOutcome::ReduceError {
                                state,
                                source,
                                userdata,
                            } => {
                                reduce_errors_at_target
                                    .push(ParseErrorBranch::reduce_action(state, source, userdata));
                                continue;
                            }
                        }
                    } else {
                        match self.run_buffered_token_step(
                            branch.node,
                            branch.userdata,
                            cp_input_index,
                            entry,
                        ) {
                            StepOutcome::Shifted(next) => Some(next),
                            StepOutcome::NoAction(dead) => {
                                self.pool.release_node_recursive(dead.node);
                                None
                            }
                            StepOutcome::ReduceError { .. } => None,
                        }
                    }
                }
                ResumePlan::PanicRecovery(branch) => {
                    match self.run_panic_recovery_branch(branch, cp_input_index, target) {
                        Ok(next) => {
                            if cp_input_index == self.next_input_index {
                                return Some(next);
                            }
                            Some(next)
                        }
                        Err(err_opt) => {
                            if let Some(err) = err_opt {
                                reduce_errors_at_target.push(err);
                            }
                            None
                        }
                    }
                }
                ResumePlan::ErrorAction {
                    branch,
                    entry,
                    error_location,
                } => {
                    match self.run_error_shift_step(
                        branch.node,
                        branch.userdata,
                        cp_input_index,
                        error_location,
                        entry,
                    ) {
                        StepOutcome::Shifted(error_branch) => {
                            match self.process_lookahead_after_error(
                                error_branch,
                                cp_input_index,
                                target,
                            ) {
                                Ok(next) => {
                                    if cp_input_index == self.next_input_index {
                                        return Some(next);
                                    }
                                    Some(next)
                                }
                                Err(err_opt) => {
                                    if let Some(err) = err_opt {
                                        reduce_errors_at_target.push(err);
                                    }
                                    None
                                }
                            }
                        }
                        StepOutcome::NoAction(dead) => {
                            self.pool.release_node_recursive(dead.node);
                            None
                        }
                        StepOutcome::ReduceError {
                            state,
                            source,
                            userdata,
                        } => {
                            if cp_input_index == self.next_input_index {
                                reduce_errors_at_target
                                    .push(ParseErrorBranch::reduce_action(state, source, userdata));
                            }
                            None
                        }
                    }
                }
            };

            if let Some(next_branch) = maybe_shifted_at_cp {
                if let Some(done) = self.replay_from_branch(
                    next_branch,
                    cp_input_index + 1,
                    target,
                    no_action_at_target,
                    reduce_errors_at_target,
                    feedable_at_target,
                ) {
                    return Some(done);
                }
            }
        }

        None
    }

    fn restore_no_action_branches(
        &mut self,
        no_action_branches: Vec<ActiveBranch<Data::UserData>>,
        branch_errors: &mut Vec<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,
    ) where
        Data::UserData: Clone,
    {
        debug_assert!(self.checkpoints.is_empty());
        // Record `NoAction` errors for every restored branch while keeping their stacks reusable.
        for branch in &no_action_branches {
            branch_errors.push(ParseErrorBranch::no_action(
                self.pool.state(branch.node),
                branch.userdata.clone(),
            ));
        }

        // All restored branches are already materialized at `next_input_index`, so older buffered
        // tokens are no longer needed.
        self.input_buffer.clear();
        self.buffer_start_index = self.next_input_index;

        let mut iter = no_action_branches.into_iter();
        if let Some(first) = iter.next() {
            self.active = Some(first);
            // Push remaining restored branches in reverse so the second branch sits on top of the
            // DFS checkpoint stack and is tried immediately next.
            let rest: Vec<_> = iter.collect();
            for branch in rest.into_iter().rev() {
                self.pool.pin_node(branch.node);
                self.checkpoints.push(Checkpoint {
                    node: branch.node,
                    userdata: branch.userdata,
                    input_index: self.next_input_index,
                    kind: CheckpointKind::FreshLookahead,
                });
            }
        } else {
            self.active = None;
            self.pool.clear();
        }
    }

    /// Feed one terminal using `Default::default()` as its location.
    pub fn feed(
        &mut self,
        term: Data::Term,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
        Data::Location: Default,
    {
        self.feed_location(term, Default::default())
    }

    /// Feed one terminal with its location to the parser.
    ///
    /// Advances the single active branch first. If it fails and checkpoints exist, backtracks in
    /// DFS order and replays buffered inputs until a valid branch succeeds.
    ///
    /// Failure and recovery semantics match the breadth-first GLR context:
    /// - Only branches that reach this token contribute to `ParseError::branch_errors`.
    /// - Pure syntax failure across all surviving branches enters panic-mode recovery when
    ///   `error` is used in the grammar.
    /// - When no branch succeeds, surviving `NoAction` branches are restored (keeping the context
    ///   reusable); the context is consumed only if every branch reaching this token failed in a
    ///   reduce action or recovery failed completely.
    pub fn feed_location(
        &mut self,
        term: P::Term,
        location: Data::Location,
    ) -> Result<(), ParseError<Data::Term, Data::Location, Data::ReduceActionError, Data::UserData>>
    where
        P::Term: Clone,
        P::NonTerm: std::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let Some(active) = self.active.as_ref() else {
            return Err(self.context_consumed_error(TerminalSymbol::Terminal(term), location));
        };
        let class = P::TermClass::from_term(&term);
        // With no checkpoint the token can move straight to the stack, even inside a chain.
        if self.checkpoints.is_empty() {
            if let Some((shift, offset)) =
                super::plan::direct_shift::<P, _>(&self.pool, self.tables, active.node, class)
            {
                let node = self.shift_node_for_terminal(
                    active.node,
                    shift,
                    offset,
                    Some(TerminalSymbol::Terminal(term)),
                    location,
                );
                self.active.as_mut().unwrap().node = node;
                self.next_input_index += 1;
                self.buffer_start_index = self.next_input_index;
                return Ok(());
            }
        }
        let active_branch = self.active.take().unwrap();
        let target_idx = self.next_input_index;
        let mut current_input = Some(BufferedInput {
            term: TerminalSymbol::Terminal(term),
            class,
            location,
        });

        let mut no_action_at_target: Vec<ActiveBranch<Data::UserData>> = Vec::new();
        let mut reduce_errors_at_target: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
        > = Vec::new();
        let mut feedable_at_target = false;

        // 1. Try the active branch first.
        match self.run_owned_terminal_step(
            active_branch.node,
            active_branch.userdata,
            target_idx,
            &mut current_input,
            StepEntry::Fresh,
            &mut feedable_at_target,
        ) {
            StepOutcome::Shifted(next_active) => {
                if let Some(input) = current_input {
                    self.push_accepted_input_if_needed(input, target_idx);
                }
                self.next_input_index += 1;
                self.trim_input_buffer();
                self.active = Some(next_active);
                return Ok(());
            }
            StepOutcome::NoAction(na) => {
                no_action_at_target.push(na);
            }
            StepOutcome::ReduceError {
                state,
                source,
                userdata,
            } => {
                reduce_errors_at_target
                    .push(ParseErrorBranch::reduce_action(state, source, userdata));
            }
        }

        // 2. Active branch failed on `T_k`; backtrack through checkpoints.
        let mut replay_target = ReplayTarget::Terminal {
            input: &mut current_input,
        };
        if let Some(recovered_active) = self.backtrack_until_success(
            &mut replay_target,
            &mut no_action_at_target,
            &mut reduce_errors_at_target,
            &mut feedable_at_target,
        ) {
            // A checkpoint succeeded: discard all parked `NoAction` branches from earlier failed attempts.
            for branch in no_action_at_target {
                self.pool.release_node_recursive(branch.node);
            }
            if let Some(input) = current_input {
                self.push_accepted_input_if_needed(input, target_idx);
            }
            self.next_input_index += 1;
            self.trim_input_buffer();
            self.active = Some(recovered_active);
            return Ok(());
        }

        // 3. Every branch reaching `T_k` failed. Check whether panic-mode recovery applies.
        debug_assert!(self.checkpoints.is_empty());
        if !P::ERROR_USED || feedable_at_target || no_action_at_target.is_empty() {
            self.restore_no_action_branches(no_action_at_target, &mut reduce_errors_at_target);
            let owned = current_input.unwrap();
            return Err(ParseError {
                term: owned.term,
                location: owned.location,
                branch_errors: reduce_errors_at_target,
                context_consumed: false,
            });
        }

        // 4. BFS-equivalent lazy panic-mode recovery:
        // All surviving branches at `T_k` saw pure `NoAction` and `error` is used in the grammar.
        let initial_no_action_errors: Vec<_> = no_action_at_target
            .iter()
            .map(|branch| {
                ParseErrorBranch::no_action(self.pool.state(branch.node), branch.userdata.clone())
            })
            .collect();

        // Older buffered inputs `< target_idx` are no longer needed because all recovery candidates
        // are materialized at `target_idx`.
        self.input_buffer.clear();
        self.buffer_start_index = target_idx;

        let mut iter = no_action_at_target.into_iter();
        let first_candidate = iter.next().unwrap();
        let rest_candidates: Vec<_> = iter.collect();
        for branch in rest_candidates.into_iter().rev() {
            self.pool.pin_node(branch.node);
            self.checkpoints.push(Checkpoint {
                node: branch.node,
                userdata: branch.userdata,
                input_index: target_idx,
                kind: CheckpointKind::PanicRecovery,
            });
        }

        let mut recovery_reduce_errors: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
        > = Vec::new();
        let mut recovery_target = ReplayTarget::Terminal {
            input: &mut current_input,
        };

        let recovered =
            match self.run_panic_recovery_branch(first_candidate, target_idx, &mut recovery_target)
            {
                Ok(active) => Some(active),
                Err(err_opt) => {
                    if let Some(err) = err_opt {
                        recovery_reduce_errors.push(err);
                    }
                    let mut dummy_na = Vec::new();
                    let mut dummy_feedable = false;
                    self.backtrack_until_success(
                        &mut recovery_target,
                        &mut dummy_na,
                        &mut recovery_reduce_errors,
                        &mut dummy_feedable,
                    )
                }
            };

        if let Some(recovered_active) = recovered {
            if let Some(input) = current_input {
                self.push_accepted_input_if_needed(input, target_idx);
            }
            self.next_input_index += 1;
            self.trim_input_buffer();
            self.active = Some(recovered_active);
            Ok(())
        } else {
            // Recovery failed on every candidate: context is consumed, matching BFS GLR.
            debug_assert!(self.checkpoints.is_empty());
            self.active = None;
            self.input_buffer.clear();
            self.buffer_start_index = self.next_input_index;
            self.pool.clear();

            // Match BFS error reporting: if any recovery branch failed semantically during
            // `error` or lookahead replay, surface those; also include original `NoAction` errors
            // when no candidate even shifted `error`.
            if recovery_reduce_errors.is_empty() {
                recovery_reduce_errors = initial_no_action_errors;
            }
            let owned = current_input.unwrap();
            Err(ParseError {
                term: owned.term,
                location: owned.location,
                branch_errors: recovery_reduce_errors,
                context_consumed: false,
            })
        }
    }

    /// Explicitly discard the current active parse branch, returning its `UserData` while
    /// advancing the context to the next valid branch at the current input position.
    ///
    /// Behaves like an iterator step:
    /// - Returns `None` if no active branch exists (the context is already consumed).
    /// - Returns `Some(userdata)` if an active branch existed, regardless of whether another
    ///   valid branch was found. Call [`Context::is_empty`] afterwards to check if a next branch
    ///   is active.
    pub fn discard_branch(&mut self) -> Option<Data::UserData>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let ActiveBranch { node, userdata } = self.active.take()?;
        self.pool.release_node_recursive(node);

        let mut target = ReplayTarget::None;
        let mut dummy_na = Vec::new();
        let mut dummy_re = Vec::new();
        let mut dummy_feedable = false;

        if let Some(next_branch) = self.backtrack_until_success(
            &mut target,
            &mut dummy_na,
            &mut dummy_re,
            &mut dummy_feedable,
        ) {
            self.active = Some(next_branch);
            self.trim_input_buffer();
        } else {
            self.active = None;
            self.input_buffer.clear();
            self.buffer_start_index = self.next_input_index;
            self.pool.clear();
        }

        Some(userdata)
    }

    /// End this context by feeding EOF and returning the first successful `(start_value, userdata)`.
    ///
    /// On success, the context is consumed (remaining checkpoints and buffered inputs are freed).
    /// On failure, `NoAction` branches remain reusable and `ReduceAction` branches are consumed,
    /// matching [`super::BfsContext::accept`].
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
        let Some(active_branch) = self.active.take() else {
            return Err(self.context_consumed_error(
                TerminalSymbol::Eof,
                Data::Location::new(std::iter::empty(), 0),
            ));
        };

        let eof_location = Data::Location::new(self.pool.location_iter(active_branch.node), 0);
        let target_idx = self.next_input_index;

        let mut no_action_at_target: Vec<ActiveBranch<Data::UserData>> = Vec::new();
        let mut reduce_errors_at_target: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
        > = Vec::new();
        let mut feedable_at_target = false;

        let accepted_branch = match self.run_eof_step(
            active_branch.node,
            active_branch.userdata,
            target_idx,
            StepEntry::Fresh,
            &mut feedable_at_target,
        ) {
            StepOutcome::Shifted(done) => Some(done),
            StepOutcome::NoAction(na) => {
                no_action_at_target.push(na);
                let mut replay_target = ReplayTarget::Eof;
                self.backtrack_until_success(
                    &mut replay_target,
                    &mut no_action_at_target,
                    &mut reduce_errors_at_target,
                    &mut feedable_at_target,
                )
            }
            StepOutcome::ReduceError {
                state,
                source,
                userdata,
            } => {
                reduce_errors_at_target
                    .push(ParseErrorBranch::reduce_action(state, source, userdata));
                let mut replay_target = ReplayTarget::Eof;
                self.backtrack_until_success(
                    &mut replay_target,
                    &mut no_action_at_target,
                    &mut reduce_errors_at_target,
                    &mut feedable_at_target,
                )
            }
        };

        if let Some(ActiveBranch { node, userdata }) = accepted_branch {
            // Walk backward from `node` skipping the top `EOF` slot to extract `Start`, even if
            // `EOF` was shifted into a child node separate from the node holding `Start`.
            let start_value = self.take_start_value_after_eof(node);

            for branch in no_action_at_target {
                self.pool.release_node_recursive(branch.node);
            }
            self.clear_all_checkpoints();
            self.pool.clear();
            self.input_buffer.clear();
            self.buffer_start_index = self.next_input_index;
            self.active = None;

            Ok((start_value, userdata))
        } else {
            self.restore_no_action_branches(no_action_at_target, &mut reduce_errors_at_target);
            Err(ParseError {
                term: TerminalSymbol::Eof,
                location: eof_location,
                branch_errors: reduce_errors_at_target,
                context_consumed: false,
            })
        }
    }

    /// Extract the start symbol semantic value immediately below the shifted `EOF` slot.
    fn take_start_value_after_eof(&mut self, mut node: NodeId) -> Start::StartType {
        // First skip the 1 shifted `EOF` element.
        let mut to_skip = 1usize;
        let start_data = loop {
            let data_stack = &mut self.pool.node_mut(node).data_stack;
            if data_stack.len() > to_skip {
                for _ in 0..to_skip {
                    data_stack.pop();
                }
                break data_stack.pop().unwrap();
            } else {
                to_skip -= data_stack.len();
                if let Some(parent) = self.pool.node(node).parent {
                    node = parent;
                } else {
                    panic!(
                        "Accepted DFS GLR path for virtual start branch {} has no start value",
                        Start::BRANCH_INDEX
                    );
                }
            }
        };

        Start::extract(start_data).unwrap_or_else(|| {
            panic!(
                "Accepted DFS GLR path produced a value that does not match virtual start branch {}",
                Start::BRANCH_INDEX
            )
        })
    }

    // -------------------------------------------------------------------------
    // Pure-CFG query methods (`can_feed`, `can_accept`, `can_panic`, `expected_token`)
    // -------------------------------------------------------------------------

    fn collect_shifted_sim_stacks(
        &self,
        container: &FeedPlanContainer<P::NonTerm, StateIndex>,
        plan_id: usize,
        node_range: Option<NodeSubRange>,
        extra: &mut Vec<StateIndex>,
        out: &mut FxHashSet<SimStack<StateIndex>>,
    ) {
        let plan = container.plans[plan_id];
        if let Some(shift) = plan.shift {
            let mut shifted_extra = extra.clone();
            shifted_extra.push(shift.state);
            out.insert(SimStack {
                node_range,
                extra: shifted_extra,
                sub_offset: plan.next_sub_offset,
            });
        }
        let mut cur_red = plan.first_reduction;
        while let Some(rid) = cur_red {
            let red = container.reductions[rid];
            let mut branch_extra = extra.clone();
            let (next_range, _, _, _) =
                FeedPlanContainer::<P::NonTerm, StateIndex>::simulate_planned_reduction(
                    &self.pool,
                    self.tables,
                    &mut branch_extra,
                    node_range,
                    red.rule_index,
                );
            self.collect_shifted_sim_stacks(
                container,
                red.next_plan,
                next_range,
                &mut branch_extra,
                out,
            );
            cur_red = red.next_sibling;
        }
    }

    fn advance_sim_frontier(
        &self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex>,
        frontier: FxHashSet<SimStack<StateIndex>>,
        class: P::TermClass,
    ) -> FxHashSet<SimStack<StateIndex>> {
        let mut next_frontier = FxHashSet::default();
        for mut stack in frontier {
            let mut plan_extra = stack.extra.clone();
            if let Some(plan_id) = container.plan_feed(
                &self.pool,
                self.tables,
                &mut plan_extra,
                stack.node_range,
                stack.sub_offset,
                class,
            ) {
                self.collect_shifted_sim_stacks(
                    container,
                    plan_id,
                    stack.node_range,
                    &mut stack.extra,
                    &mut next_frontier,
                );
            }
        }
        next_frontier
    }

    fn simulate_checkpoint_to_current(
        &self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex>,
        cp: &Checkpoint<Data::UserData, StateIndex, Data::Location, MAX_REDUCE_RULES>,
    ) -> FxHashSet<SimStack<StateIndex>> {
        let base_range =
            FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, cp.node);
        let mut frontier = FxHashSet::default();
        let start_replay_idx;

        match &cp.kind {
            CheckpointKind::FreshLookahead => {
                frontier.insert(SimStack {
                    node_range: base_range,
                    extra: Vec::new(),
                    sub_offset: self.pool.sub_offset(cp.node),
                });
                start_replay_idx = cp.input_index;
            }
            CheckpointKind::PendingActions {
                remaining_reduces,
                pending_shift,
                shift_allowed,
            } => {
                let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
                for &rule_index in remaining_reduces {
                    let mut extra = Vec::new();
                    let (next_range, _, _, _) =
                        FeedPlanContainer::<P::NonTerm, StateIndex>::simulate_planned_reduction(
                            &self.pool,
                            self.tables,
                            &mut extra,
                            base_range,
                            rule_index,
                        );
                    let mut plan_extra = extra.clone();
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        next_range,
                        0,
                        class,
                    ) {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            next_range,
                            &mut extra,
                            &mut frontier,
                        );
                    }
                }
                if let Some(shift) = *pending_shift {
                    if *shift_allowed || !remaining_reduces.is_empty() {
                        frontier.insert(SimStack {
                            node_range: base_range,
                            extra: vec![shift.state],
                            sub_offset: 0,
                        });
                    }
                }
                start_replay_idx = cp.input_index + 1;
            }
            CheckpointKind::PanicRecovery => {
                let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
                let mut error_frontier = FxHashSet::default();
                // Read-only unwind scan for `ERROR`.
                let mut node = cp.node;
                let start_sub_offset = self.pool.sub_offset(cp.node);
                let mut total_popped = 0usize;
                let mut extra_scratch = container.take_extra_state_stack();
                'unwind: loop {
                    let len = self.pool.node(node).len();
                    for retained_len in (1..=len).rev() {
                        extra_scratch.clear();
                        let range = Some(NodeSubRange::new(
                            node,
                            NonZeroUsize::new(retained_len).unwrap(),
                        ));
                        let eff_offset = start_sub_offset
                            .saturating_sub(total_popped.min(u16::MAX as usize) as u16);
                        if let Some(plan_id) = container.plan_feed(
                            &self.pool,
                            self.tables,
                            &mut extra_scratch,
                            range,
                            eff_offset,
                            P::TermClass::ERROR,
                        ) {
                            let mut empty = Vec::new();
                            self.collect_shifted_sim_stacks(
                                container,
                                plan_id,
                                range,
                                &mut empty,
                                &mut error_frontier,
                            );
                            break 'unwind;
                        }
                        total_popped += 1;
                    }
                    if let Some(parent) = self.pool.node(node).parent {
                        node = parent;
                    } else {
                        break;
                    }
                }
                container.put_extra_state_stack(extra_scratch);

                for mut stack in error_frontier {
                    let mut plan_extra = stack.extra.clone();
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    ) {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            stack.node_range,
                            &mut stack.extra,
                            &mut frontier,
                        );
                    } else {
                        // Lookahead absorbed into `error`.
                        frontier.insert(stack);
                    }
                }
                start_replay_idx = cp.input_index + 1;
            }
            CheckpointKind::PendingErrorActions {
                remaining_reduces,
                pending_shift,
                shift_allowed,
                ..
            } => {
                let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
                let mut error_frontier = FxHashSet::default();
                for &rule_index in remaining_reduces {
                    let mut extra = Vec::new();
                    let (next_range, _, _, _) =
                        FeedPlanContainer::<P::NonTerm, StateIndex>::simulate_planned_reduction(
                            &self.pool,
                            self.tables,
                            &mut extra,
                            base_range,
                            rule_index,
                        );
                    let mut plan_extra = extra.clone();
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        next_range,
                        0,
                        P::TermClass::ERROR,
                    ) {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            next_range,
                            &mut extra,
                            &mut error_frontier,
                        );
                    }
                }
                if let Some(shift) = *pending_shift {
                    if *shift_allowed || !remaining_reduces.is_empty() {
                        error_frontier.insert(SimStack {
                            node_range: base_range,
                            extra: vec![shift.state],
                            sub_offset: 0,
                        });
                    }
                }
                for mut stack in error_frontier {
                    let mut plan_extra = stack.extra.clone();
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    ) {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            stack.node_range,
                            &mut stack.extra,
                            &mut frontier,
                        );
                    } else {
                        frontier.insert(stack);
                    }
                }
                start_replay_idx = cp.input_index + 1;
            }
        }

        for idx in start_replay_idx..self.next_input_index {
            if frontier.is_empty() {
                break;
            }
            let class = self.input_buffer[idx - self.buffer_start_index].class;
            frontier = self.advance_sim_frontier(container, frontier, class);
        }

        frontier
    }

    fn sim_stack_can_panic(
        &self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex>,
        stack: &SimStack<StateIndex>,
        extra_scratch: &mut Vec<StateIndex>,
    ) -> bool {
        let mut total_popped = 0usize;
        // First try prefixes inside `stack.extra` (descending length down to 1).
        for extra_len in (1..=stack.extra.len()).rev() {
            extra_scratch.clear();
            extra_scratch.extend_from_slice(&stack.extra[..extra_len]);
            let eff_offset = stack
                .sub_offset
                .saturating_sub(total_popped.min(u16::MAX as usize) as u16);
            if container
                .plan_feed(
                    &self.pool,
                    self.tables,
                    extra_scratch,
                    stack.node_range,
                    eff_offset,
                    P::TermClass::ERROR,
                )
                .is_some()
            {
                return true;
            }
            total_popped += 1;
        }
        // Then try concrete node prefixes down through parents.
        let Some(range) = stack.node_range else {
            return false;
        };
        let mut node = range.node();
        let mut len = range.len();
        loop {
            extra_scratch.clear();
            let eff_offset = stack
                .sub_offset
                .saturating_sub(total_popped.min(u16::MAX as usize) as u16);
            if container
                .plan_feed(
                    &self.pool,
                    self.tables,
                    extra_scratch,
                    Some(NodeSubRange::new(node, NonZeroUsize::new(len).unwrap())),
                    eff_offset,
                    P::TermClass::ERROR,
                )
                .is_some()
            {
                return true;
            }
            len -= 1;
            total_popped += 1;
            if len == 0 {
                if let Some(parent) = self.pool.node(node).parent {
                    node = parent;
                    len = self.pool.node(parent).len();
                    if len == 0 {
                        // Skip empty intermediate node segments.
                        while len == 0 {
                            if let Some(next_parent) = self.pool.node(node).parent {
                                node = next_parent;
                                len = self.pool.node(node).len();
                            } else {
                                return false;
                            }
                        }
                    }
                } else {
                    return false;
                }
            }
        }
    }

    /// Check if `term` can be fed to the current context according to CFG simulation.
    ///
    /// Note: Like deterministic and BFS GLR `can_feed`, this method performs pure CFG simulation
    /// without executing reduce actions or panic-mode recovery. Because unvisited DFS checkpoints
    /// have not replayed earlier buffered tokens yet, they are simulated across buffered tokens
    /// using pure CFG transitions only; a checkpoint that would fail semantically (`Err` or
    /// `*shift = false`) on an earlier token may temporarily still make `can_feed` return `true`
    /// until replay occurs during `feed()`/`accept()`.
    pub fn can_feed(&self, term: &P::Term) -> bool {
        !self.is_consumed() && self.can_feed_class(P::TermClass::from_term(term))
    }

    fn can_feed_class(&self, class: P::TermClass) -> bool {
        let Some(active) = self.active.as_ref() else {
            return false;
        };
        let mut container = self.can_feed_plan_container.borrow_mut();
        let mut extra_state_stack = container.take_extra_state_stack();

        // Fast path: check active branch first.
        let active_range =
            FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(&self.pool, active.node);
        if container
            .plan_feed(
                &self.pool,
                self.tables,
                &mut extra_state_stack,
                active_range,
                self.pool.sub_offset(active.node),
                class,
            )
            .is_some()
        {
            container.put_extra_state_stack(extra_state_stack);
            return true;
        }

        // Fallback: simulate unvisited checkpoints (most recent first) using pure CFG transitions.
        for cp in self.checkpoints.iter().rev() {
            let frontier = self.simulate_checkpoint_to_current(&mut container, cp);
            for stack in frontier {
                extra_state_stack.clear();
                extra_state_stack.extend_from_slice(&stack.extra);
                if container
                    .plan_feed(
                        &self.pool,
                        self.tables,
                        &mut extra_state_stack,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    )
                    .is_some()
                {
                    container.put_extra_state_stack(extra_state_stack);
                    return true;
                }
            }
        }

        container.put_extra_state_stack(extra_state_stack);
        false
    }

    /// Check if the current context can accept `EOF` according to CFG simulation.
    ///
    /// Uses the same pure-CFG checkpoint simulation caveat as [`Context::can_feed`].
    pub fn can_accept(&self) -> bool {
        !self.is_consumed() && self.can_feed_class(P::TermClass::EOF)
    }

    /// Check if the current context can enter panic mode according to CFG simulation.
    ///
    /// Uses the same pure-CFG checkpoint simulation caveat as [`Context::can_feed`].
    pub fn can_panic(&self) -> bool {
        if self.is_consumed() || !P::ERROR_USED {
            return false;
        }
        let active = self.active.as_ref().unwrap();
        let mut container = self.can_feed_plan_container.borrow_mut();
        let mut extra_scratch = container.take_extra_state_stack();

        let active_stack = SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(
                &self.pool,
                active.node,
            ),
            extra: Vec::new(),
            sub_offset: self.pool.sub_offset(active.node),
        };
        if self.sim_stack_can_panic(&mut container, &active_stack, &mut extra_scratch) {
            container.put_extra_state_stack(extra_scratch);
            return true;
        }

        for cp in self.checkpoints.iter().rev() {
            let frontier = self.simulate_checkpoint_to_current(&mut container, cp);
            for stack in frontier {
                if self.sim_stack_can_panic(&mut container, &stack, &mut extra_scratch) {
                    container.put_extra_state_stack(extra_scratch);
                    return true;
                }
            }
        }

        container.put_extra_state_stack(extra_scratch);
        false
    }

    /// Get next expected `(terminals, non-terminals)` reachable from the active branch and any
    /// CFG-viable unvisited checkpoints.
    ///
    /// Because unvisited checkpoints have not replayed earlier buffered tokens yet, they are
    /// simulated using pure CFG transitions only (see [`Context::can_feed`]). Checkpoints that
    /// would be pruned by a semantic error (`Err` or `*shift = false`) on an earlier token may
    /// temporarily still contribute expected symbols here until replay occurs.
    pub fn expected_token(&self) -> (BTreeSet<P::TermClass>, BTreeSet<P::NonTerm>)
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let mut terms = BTreeSet::new();
        let mut nonterms = BTreeSet::new();
        let Some(active) = self.active.as_ref() else {
            return (terms, nonterms);
        };

        let mut all_stacks = FxHashSet::default();
        all_stacks.insert(SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, StateIndex>::node_subrange(
                &self.pool,
                active.node,
            ),
            extra: Vec::new(),
            sub_offset: self.pool.sub_offset(active.node),
        });

        if !self.checkpoints.is_empty() {
            let mut container = self.can_feed_plan_container.borrow_mut();
            for cp in &self.checkpoints {
                let frontier = self.simulate_checkpoint_to_current(&mut container, cp);
                all_stacks.extend(frontier);
            }
        }

        for mut stack in all_stacks {
            expected_token_from_simulated_stack(
                &self.pool,
                self.tables,
                &mut stack.extra,
                stack.node_range,
                stack.sub_offset,
                &mut terms,
                &mut nonterms,
            );
        }

        (terms, nonterms)
    }

    /// Same as [`Context::expected_token`], returning printable `&'static str` iterators.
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
    P::Term: Clone,
    Data::Location: Clone,
{
    fn clone(&self) -> Self {
        Context {
            pool: self.pool.clone(),
            active: self.active.clone(),
            checkpoints: self.checkpoints.clone(),
            input_buffer: self.input_buffer.clone(),
            buffer_start_index: self.buffer_start_index,
            next_input_index: self.next_input_index,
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
        let mut s = f.debug_struct("DfsContext");
        s.field("checkpoint_count", &self.checkpoints.len())
            .field("buffered_inputs", &self.input_buffer.len());
        if let Some(active) = self.active.as_ref() {
            let mut state_stack: Vec<_> = self.pool.state_iter(active.node).collect();
            state_stack.reverse();
            let mut data_stack: Vec<_> = self.pool.data_iter(active.node).collect();
            data_stack.reverse();
            s.field("state", &self.pool.state(active.node))
                .field("state_stack", &state_stack)
                .field("data_stack", &data_stack)
                .field("userdata", &active.userdata);
        } else {
            s.field("consumed", &true);
        }
        s.finish()
    }
}

#[cfg(test)]
mod tests {
    use std::sync::OnceLock;

    use super::*;
    use crate::DefaultLocation;
    use crate::builder::{DiagnosticCollector, Grammar as BuilderGrammar};
    use crate::parser::state::IntermediateState;
    use crate::parser::table::{
        ArrayVec, DenseFlatTables, IntermediateTables, RuleInfo, SparseFlatTables,
    };
    use crate::production::Precedence;
    use crate::symbol::Symbol;

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
    enum TestTerm {
        A,
        B,
        Error,
        Eof,
        Start,
    }

    impl TerminalClass for TestTerm {
        type Term = char;
        const ERROR: Self = TestTerm::Error;
        const EOF: Self = TestTerm::Eof;

        fn from_term(term: &Self::Term) -> Self {
            match term {
                'a' => TestTerm::A,
                'b' => TestTerm::B,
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
        Rep,
        Tail,
    }

    impl NonTerminal for TestNonTerm {
        fn to_usize(&self) -> usize {
            *self as usize
        }

        fn as_str(&self) -> &'static str {
            match self {
                TestNonTerm::Aug => "Aug",
                TestNonTerm::S => "S",
                TestNonTerm::Rep => "Rep",
                TestNonTerm::Tail => "Tail",
            }
        }

        fn nonterm_type(&self) -> Option<crate::parser::nonterminal::NonTerminalType> {
            None
        }
    }

    #[derive(Debug, Clone, PartialEq, Eq)]
    enum TestData {
        Pair(usize, usize),
        Count(usize),
        Empty,
    }

    struct StartS;
    impl StartExtractor<TestData> for StartS {
        type StartType = (usize, usize);
        const BRANCH_INDEX: u32 = 0;

        fn extract(value: TestData) -> Option<Self::StartType> {
            match value {
                TestData::Pair(a, b) => Some((a, b)),
                _ => None,
            }
        }
    }

    /// Grammar:
    ///   0: Aug -> Start S Eof
    ///   1: S -> Rep Tail          { (Rep, Tail) }
    ///   2: Rep -> 'a'             { 1 }          <-- ShiftFirst or ReduceFirst
    ///   3: Rep -> 'a' Rep         { Rep + 1 }
    ///   4: Tail -> 'a'            { 1 }
    ///   5: Tail -> 'a' Tail       { Tail + 1 }
    ///   6: Tail -> 'b'            { 0 }          (forces Rep to take all 'a's before 'b')
    ///   7: Rep -> 'a'             { Err("bad") } (extra reduce rule for multi-reduce test)
    impl SemanticValue for TestData {
        type Term = char;
        type NonTerm = TestNonTerm;
        type ReduceActionError = &'static str;
        type UserData = Vec<&'static str>;
        type Location = DefaultLocation;

        fn new_empty() -> Self {
            TestData::Empty
        }

        fn new_terminal(_term: Self::Term) -> Self {
            TestData::Empty
        }

        fn reduce_action(
            data_stack: &mut Vec<Self>,
            location_stack: &mut Vec<Self::Location>,
            _push_data: bool,
            rule_index: usize,
            _shift: &mut bool,
            _lookahead: &TerminalSymbol<Self::Term>,
            user_data: &mut Self::UserData,
            _location0: &mut Self::Location,
        ) -> Result<(), Self::ReduceActionError> {
            match rule_index {
                0 => {
                    data_stack.truncate(data_stack.len() - 3);
                    location_stack.truncate(location_stack.len() - 3);
                    data_stack.push(TestData::Empty);
                }
                1 => {
                    let TestData::Count(tail) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    let TestData::Count(rep) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    location_stack.truncate(location_stack.len() - 2);
                    data_stack.push(TestData::Pair(rep, tail));
                }
                2 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    user_data.push("rep_base");
                    data_stack.push(TestData::Count(1));
                }
                3 => {
                    let TestData::Count(rep) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    data_stack.pop().unwrap();
                    location_stack.truncate(location_stack.len() - 2);
                    user_data.push("rep_cons");
                    data_stack.push(TestData::Count(rep + 1));
                }
                4 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    data_stack.push(TestData::Count(1));
                }
                5 => {
                    let TestData::Count(tail) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    data_stack.pop().unwrap();
                    location_stack.truncate(location_stack.len() - 2);
                    data_stack.push(TestData::Count(tail + 1));
                }
                6 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    data_stack.push(TestData::Count(0));
                }
                7 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    user_data.push("rep_fail");
                    return Err("rep_fail");
                }
                _ => unreachable!(),
            }
            Ok(())
        }
    }

    fn build_test_intermediate(
        rep_base_order: Option<ShiftReduceOrder>,
        include_failing_reduce: bool,
    ) -> IntermediateTables<TestTerm, TestNonTerm> {
        let mut g = BuilderGrammar::<TerminalSymbol<char>, TestNonTerm>::new();
        let a = Symbol::Terminal(TerminalSymbol::Terminal('a'));
        let b = Symbol::Terminal(TerminalSymbol::Terminal('b'));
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
            vec![
                Symbol::NonTerminal(TestNonTerm::Rep),
                Symbol::NonTerminal(TestNonTerm::Tail),
            ],
            Precedence::None,
            0,
        );
        g.add_rule_with_shift_reduce_order(
            TestNonTerm::Rep,
            vec![a],
            Precedence::None,
            0,
            rep_base_order,
        );
        g.add_rule(
            TestNonTerm::Rep,
            vec![a, Symbol::NonTerminal(TestNonTerm::Rep)],
            Precedence::None,
            0,
        );
        g.add_rule(TestNonTerm::Tail, vec![a], Precedence::None, 0);
        g.add_rule(
            TestNonTerm::Tail,
            vec![a, Symbol::NonTerminal(TestNonTerm::Tail)],
            Precedence::None,
            0,
        );
        g.add_rule(TestNonTerm::Tail, vec![b], Precedence::None, 0);
        if include_failing_reduce {
            g.add_rule_with_shift_reduce_order(
                TestNonTerm::Rep,
                vec![a],
                Precedence::None,
                0,
                rep_base_order,
            );
        }

        let mut diags = DiagnosticCollector::new(true);
        let states = g.build(TestNonTerm::Aug, &mut diags).unwrap().states;

        let map_term = |t: TerminalSymbol<char>| match t {
            TerminalSymbol::Terminal('a') => TestTerm::A,
            TerminalSymbol::Terminal('b') => TestTerm::B,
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
                    chain: None,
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

        IntermediateTables { state_rows, rules }
    }

    struct ReduceFirstSparseParser;
    impl Parser for ReduceFirstSparseParser {
        type Term = char;
        type TermClass = TestTerm;
        type NonTerm = TestNonTerm;
        type StateIndex = u8;
        type ReduceRules = ArrayVec<u8, 4>;
        type Tables = SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8>;
        const ERROR_USED: bool = false;

        fn get_tables() -> &'static Self::Tables {
            static TABLES: OnceLock<SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8>> =
                OnceLock::new();
            TABLES.get_or_init(|| {
                build_test_intermediate(Some(ShiftReduceOrder::ReduceFirst), false).into()
            })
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

    struct ShiftFirstSparseParser;
    impl Parser for ShiftFirstSparseParser {
        type Term = char;
        type TermClass = TestTerm;
        type NonTerm = TestNonTerm;
        type StateIndex = u8;
        type ReduceRules = ArrayVec<u8, 4>;
        type Tables = SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8>;
        const ERROR_USED: bool = false;

        fn get_tables() -> &'static Self::Tables {
            static TABLES: OnceLock<SparseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8>> =
                OnceLock::new();
            TABLES.get_or_init(|| {
                build_test_intermediate(Some(ShiftReduceOrder::ShiftFirst), false).into()
            })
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

    struct ShiftFirstDenseMultiReduceParser;
    impl Parser for ShiftFirstDenseMultiReduceParser {
        type Term = char;
        type TermClass = TestTerm;
        type NonTerm = TestNonTerm;
        type StateIndex = u8;
        type ReduceRules = ArrayVec<u8, 4>;
        type Tables = DenseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8>;
        const ERROR_USED: bool = false;

        fn get_tables() -> &'static Self::Tables {
            static TABLES: OnceLock<DenseFlatTables<TestTerm, TestNonTerm, ArrayVec<u8, 4>, u8>> =
                OnceLock::new();
            TABLES.get_or_init(|| {
                build_test_intermediate(Some(ShiftReduceOrder::ShiftFirst), true).into()
            })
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
    fn shift_first_vs_reduce_first_order_and_discard_branch() {
        // Input "aaaa": S -> Rep Tail has 4 mid-parse branches:
        // - 3 branches that can accept EOF immediately: (1,3), (2,2), (3,1)
        // - 1 branch that shifted all 4 'a's into Rep (accepts after 'b' as (4,0), NoAction on EOF).
        //
        // With ReduceFirst, DFS explores (1,3), then (2,2), then (3,1), then the 4-'a' Rep branch.
        let mut rf = Context::<ReduceFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for ch in ['a', 'a', 'a', 'a'] {
            rf.feed(ch).unwrap();
        }
        let mut rf_results = Vec::new();
        while !rf.is_empty() {
            let mut probe = rf.clone();
            if let Ok((val, _)) = probe.accept() {
                rf_results.push(val);
            } else {
                // Only the final shifted-4-'a' Rep branch rejects EOF; it accepts 'b' as (4, 0).
                let mut probe_b = rf.clone();
                probe_b.feed('b').unwrap();
                assert_eq!(probe_b.accept().unwrap().0, (4, 0));
            }
            rf.discard_branch();
        }
        assert_eq!(rf_results, vec![(1, 3), (2, 2), (3, 1)]);

        // With ShiftFirst, DFS shifts greedily into Rep first:
        // After feeding "aaaa", the active branch is the 4-'a' Rep branch (so feeding 'b' yields (4, 0)),
        // while calling accept() backtracks one step to (3, 1), and discard_branch() visits (3, 1), (2, 2), (1, 3).
        let mut sf = Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for ch in ['a', 'a', 'a', 'a'] {
            sf.feed(ch).unwrap();
        }
        // Pure-CFG queries must still see EOF as acceptable via the saved reduce checkpoints even
        // though the active branch shifted all 4 'a's into Rep.
        assert!(sf.can_accept());
        assert!(sf.can_feed(&'a'));
        assert!(sf.can_feed(&'b'));
        let (exp_terms, _) = sf.expected_token();
        assert!(exp_terms.contains(&TestTerm::A));
        assert!(exp_terms.contains(&TestTerm::B));
        assert!(exp_terms.contains(&TestTerm::Eof));

        // Active branch itself is the greedy 4-'a' Rep branch:
        let mut sf_b = sf.clone();
        sf_b.feed('b').unwrap();
        assert_eq!(sf_b.accept().unwrap().0, (4, 0));

        // Direct accept() on "aaaa" backtracks from 4-'a' Rep to the greediest valid split (3, 1):
        let (first_val, _) = sf.clone().accept().unwrap();
        assert_eq!(first_val, (3, 1));

        // Discard the 4-'a' active branch, then verify the remaining branches in exact order:
        sf.discard_branch().unwrap();
        let mut sf_results = Vec::new();
        while !sf.is_empty() {
            let mut probe = sf.clone();
            sf_results.push(probe.accept().unwrap().0);
            sf.discard_branch();
        }
        assert_eq!(sf_results, vec![(3, 1), (2, 2), (1, 3)]);
    }

    #[test]
    fn shift_first_greedy_match_without_backtrack_before_b() {
        // Input "aaab": only (3, 0) is valid.
        // ShiftFirst greedily shifts all 3 'a's and directly reduces on 'b' without trying earlier reductions.
        let mut sf = Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for ch in ['a', 'a', 'a', 'b'] {
            sf.feed(ch).unwrap();
        }
        let (val, log) = sf.accept().unwrap();
        assert_eq!(val, (3, 0));
        assert_eq!(log, vec!["rep_base", "rep_cons", "rep_cons"]);
    }

    #[test]
    fn shift_first_backtracks_across_multiple_reduces_and_reports_errors() {
        // DenseFlatTables + ShiftFirst + 2 reduce rules (rule 2 succeeds, rule 7 returns Err("rep_fail")).
        // Input "aa": active branch shifts both 'a's; on EOF it fails with NoAction, backtracks to
        // checkpoint at index 1 with remaining_reduces = [2, 7], tries rule 2 first and succeeds with (1, 1).
        let mut sf =
            Context::<ShiftFirstDenseMultiReduceParser, TestData, StartS, u8, 4>::new(Vec::new());
        sf.feed('a').unwrap();
        sf.feed('a').unwrap();
        assert!(sf.can_accept());
        let (val, log) = sf.accept().unwrap();
        assert_eq!(val, (1, 1));
        assert_eq!(log, vec!["rep_base"]);

        // Now test failure on invalid token: feed 'a', 'a', then invalid 'c' (maps to Error -> NoAction).
        // All branches reaching 'c' fail with NoAction (or ReduceError from rule 7) and reusable
        // NoAction branches are restored so feeding 'b' afterwards still succeeds!
        let mut sf_recover =
            Context::<ShiftFirstDenseMultiReduceParser, TestData, StartS, u8, 4>::new(Vec::new());
        sf_recover.feed('a').unwrap();
        sf_recover.feed('a').unwrap();
        let err = sf_recover.feed('c').unwrap_err();
        assert!(!err.context_consumed);
        assert!(!err.branch_errors.is_empty());

        // Restored NoAction branches can still consume 'b' and accept (2, 0).
        sf_recover.feed('b').unwrap();
        let (val, _) = sf_recover.accept().unwrap();
        assert_eq!(val, (2, 0));
    }

    #[test]
    fn deep_reduction_chain_plan_continuation_and_backtrack() {
        const DEPTH: usize = 500;

        // 1. Deep single-step reduction chain on 'b' via `next_plan: Some(...)` continuation.
        let mut sf = Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for _ in 0..DEPTH {
            sf.feed('a').unwrap();
        }
        sf.feed('b').unwrap();
        sf.debug_check();
        let (val, log) = sf.accept().unwrap();
        assert_eq!(val, (DEPTH, 0));
        assert_eq!(log.len(), DEPTH);
        assert_eq!(log[0], "rep_base");

        // 2. Backtrack from greedy branch on EOF: resumes checkpoint with `next_plan: None`,
        // then completes the remaining (DEPTH - 2) reductions via plan continuation.
        let mut sf_bt = Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for _ in 0..DEPTH {
            sf_bt.feed('a').unwrap();
        }
        sf_bt.debug_check();
        let (val, log) = sf_bt.accept().unwrap();
        assert_eq!(val, (DEPTH - 1, 1));
        assert_eq!(log.len(), DEPTH - 1);
        assert_eq!(log[0], "rep_base");
    }

    #[test]
    fn plan_continuation_reduce_first_errors_and_discard_branch() {
        // 1. ReduceFirst deep continuation chain on 'b' and branch ordering on discard_branch().
        const DEPTH: usize = 200;
        let mut rf = Context::<ReduceFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for _ in 0..DEPTH {
            rf.feed('a').unwrap();
        }
        rf.feed('b').unwrap();
        rf.debug_check();
        let (val, log) = rf.accept().unwrap();
        // ReduceFirst reduces `Rep -> 'a'` on the first 'a', then shifts the remaining
        // DEPTH - 1 'a's into right-recursive `Tail -> 'a' Tail` and unwinds all DEPTH - 1
        // reductions through plan continuation on 'b'.
        assert_eq!(val, (1, DEPTH - 1));
        assert_eq!(log, vec!["rep_base"]);

        // Discard branches created across continuation checkpoints in ReduceFirst order.
        let mut rf_discard =
            Context::<ReduceFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new());
        for _ in 0..5 {
            rf_discard.feed('a').unwrap();
        }
        rf_discard.debug_check();
        let mut results = Vec::new();
        while !rf_discard.is_empty() {
            let mut probe = rf_discard.clone();
            if let Ok((pair, _)) = probe.accept() {
                results.push(pair);
            }
            let _ = rf_discard.discard_branch();
            rf_discard.debug_check();
        }
        assert_eq!(results, vec![(1, 4), (2, 3), (3, 2), (4, 1)]);

        // 2. Multi-reduce continuation with failing reduce action (rule 7 -> Err("bad")):
        // discarding branches walks through the continuation-created rule-7 checkpoint
        // (which fails with ReduceAction error and is pruned) and yields all remaining valid
        // ShiftFirst parses in exact order while keeping pool/checkpoint invariants intact.
        let mut mr =
            Context::<ShiftFirstDenseMultiReduceParser, TestData, StartS, u8, 4>::new(Vec::new());
        for _ in 0..5 {
            mr.feed('a').unwrap();
        }
        mr.feed('b').unwrap();
        mr.debug_check();
        let mut mr_results = Vec::new();
        while !mr.is_empty() {
            let mut probe = mr.clone();
            mr_results.push(probe.accept().unwrap().0);
            let _ = mr.discard_branch();
            mr.debug_check();
        }
        assert_eq!(mr_results, vec![(5, 0), (4, 1), (3, 2), (2, 3), (1, 4)]);
    }
}
