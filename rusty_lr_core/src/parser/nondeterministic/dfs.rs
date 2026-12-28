use super::storage::{ReplayBuffer, singleton};
use crate::parser::allocation::Failure;
use crate::parser::allocation::Separate;
use crate::parser::allocation::{AllocResult, CheckedVec};
#[cfg(not(feature = "tree"))]
mod direct;
mod merge;

use super::storage::copy_vec;

use alloc::vec::Vec;
use core::cell::RefCell;
use core::hash::Hash;
use core::hash::Hasher;
use core::num::NonZeroUsize;

use super::storage::{Frontier, frontier as empty_frontier};
use arrayvec::ArrayVec;

use super::Node;
use super::NodeId;
use super::ParseError;
use super::ParseErrorBranch;
use super::node::NodePool;
use super::plan::DirectAction;
use super::plan::FeedPlanContainer;
use super::plan::NodeSubRange;
use super::plan::PlannedGlrReduction;
use super::plan::expected_token_from_simulated_stack;
use crate::parser::table::FoldAction;

use crate::Location;
use crate::TerminalSymbol;
use crate::parser::Parser;
use crate::parser::input::FeedInput;
use crate::parser::nonterminal::NonTerminal;
use crate::parser::semantic_value::StartExtractor;
use crate::parser::semantic_value::{PayloadStack, SemanticValue, StreamStorage};
use crate::parser::table::Index;
use crate::parser::table::ParserTables;
use crate::parser::table::ReduceRules;
use crate::parser::table::ShiftTarget;
use crate::parser::table::TermActionRef;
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
    /// the pending shift. Rejecting a reduction leaves its siblings intact.
    /// For `ShiftFirst` conflicts, the shift is executed immediately and `pending_shift` is `None`
    /// while all reductions are saved in `remaining_reduces`.
    PendingActions {
        remaining_reduces: ArrayVec<usize, MAX_REDUCE_RULES>,
        pending_shift: Option<ShiftTarget<StateIndex>>,
    },
    /// `NoAction` branch saved for lazy panic-mode recovery at `input_index`.
    PanicRecovery,
    /// Mid-panic-mode choice point while shifting `TerminalSymbol::Error` at `input_index`.
    ///
    /// After shifting `error`, the branch still needs to feed or absorb `input_buffer[input_index]`.
    PendingErrorActions {
        remaining_reduces: ArrayVec<usize, MAX_REDUCE_RULES>,
        pending_shift: Option<ShiftTarget<StateIndex>>,
        error_location: Location,
    },
}

#[derive(Clone)]
struct Checkpoint<UserData, StateIndex, Location, const MAX_REDUCE_RULES: usize> {
    node: NodeId,
    userdata: UserData,
    /// Logical token index in the input stream where this checkpoint resumes.
    ///
    /// Merge probes can advance a middle checkpoint past its neighbors.
    input_index: usize,
    kind: CheckpointKind<StateIndex, Location, MAX_REDUCE_RULES>,
}

struct LinearReduction<StateIndex, const LIST_FOLD_SLOTS: usize> {
    rule: usize,
    goto: ShiftTarget<StateIndex>,
    // Generated contexts use zero slots when no rule can fold. This also
    // eliminates the store of FoldAction::None on every forced reduction.
    fold: [FoldAction; LIST_FOLD_SLOTS],
}

impl<StateIndex, const N: usize> LinearReduction<StateIndex, N> {
    #[inline(always)]
    fn list_fold(&self) -> FoldAction {
        self.fold.first().copied().unwrap_or(FoldAction::None)
    }
}

enum Reduction<'a, NonTerm, StateIndex> {
    Rule(usize),
    Linear(usize, ShiftTarget<StateIndex>),
    Planned(&'a PlannedGlrReduction<NonTerm, StateIndex>),
}

enum Lookahead<'a, Term> {
    Borrowed(&'a TerminalSymbol<Term>),
    Buffered(usize),
}

impl<Term> Lookahead<'_, Term> {
    #[inline]
    fn term<'a, Class, Location>(
        &'a self,
        buffer: &'a ReplayBuffer<
            BufferedInput<Term, Class, Location>,
            impl alloc::alloc::Allocator,
        >,
    ) -> &'a TerminalSymbol<Term> {
        match self {
            Self::Borrowed(t) => t,
            Self::Buffered(pos) => &buffer[*pos].term,
        }
    }
}

// The next token is already classified. Read farther only while a
// conflict can still be distinguished by forced terminal transitions.
struct Preview<'a, Class> {
    first: Class,
    more: &'a mut dyn FnMut(usize) -> Option<Class>,
}

enum FeedPath<StateIndex> {
    Pair(
        usize,
        usize,
        ShiftTarget<StateIndex>,
        ShiftTarget<StateIndex>,
    ),
    Fork(usize, ShiftTarget<StateIndex>, ShiftTarget<StateIndex>),
    Shift(ShiftTarget<StateIndex>, u16, FoldAction),
    Plan(usize),
}

enum PlanEnd<StateIndex> {
    Shift(ShiftTarget<StateIndex>, u16, FoldAction),
    Conflict(usize),
}

enum StepEntry<StateIndex> {
    Fresh,
    /// Continuation within the same token. Plans never survive a checkpoint restore.
    Planned(usize),
    Reduce {
        rule_index: usize,
        can_reuse_node: bool,
        /// Continuation plan index in `self.feed_plan_container` within the same token step, or
        /// `None` when resuming from a checkpoint.
        next_plan: Option<usize>,
    },
    ResumeShift(ShiftTarget<StateIndex>, u16, FoldAction),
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

enum ResumePlan<UserData, StateIndex, Location> {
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

enum ReplayTarget<'a, Term, TermClass, Location> {
    /// Target is an owned newly fed terminal at `next_input_index`.
    Terminal {
        input: &'a mut Option<BufferedInput<Term, TermClass, Location>>,
    },
    /// Target is EOF at `next_input_index`.
    Eof(Option<&'a Location>),
    /// Target is just reaching `next_input_index` without feeding a new token (used by `discard_branch`).
    None,
}

/// Deduplication key for pure-CFG checkpoint simulation in `can_feed` / `expected_token`.
#[derive(Clone)]
struct SimStack<StateIndex, A: alloc::alloc::Allocator> {
    node_range: Option<NodeSubRange>,
    extra: Vec<StateIndex, A>,
    sub_offset: u16,
}

impl<I: Index, A: alloc::alloc::Allocator + Copy> SimStack<I, A> {
    fn try_copy(&self) -> AllocResult<Self> {
        Ok(Self {
            node_range: self.node_range,
            extra: copy_vec(&self.extra)?,
            sub_offset: self.sub_offset,
        })
    }
}
impl<StateIndex: Index, A: alloc::alloc::Allocator> PartialEq for SimStack<StateIndex, A> {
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

impl<StateIndex: Index, A: alloc::alloc::Allocator> Eq for SimStack<StateIndex, A> {}

impl<StateIndex: Index, A: alloc::alloc::Allocator> Hash for SimStack<StateIndex, A> {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.node_range.hash(state);
        self.sub_offset.hash(state);
        self.extra.len().hash(state);
        for s in &self.extra {
            s.into_usize().hash(state);
        }
    }
}

/// Parsing context with lazy depth-first backtracking.
///
/// Pass the input to [Self::parse] for the first successful result or
/// [Self::parse_all] to iterate over all results. If tokens carry source spans,
/// use [Self::parse_with_locations] or [Self::parse_all_with_locations].
/// For incremental input, use [Self::feed] or [Self::feed_many] and finish with
/// [Self::accept] or [Self::accept_all].
///
/// This context advances only one active parse branch at a time and records choice points as checkpoints
/// whenever a lookahead encounters multiple valid CFG actions. If the active branch fails on a
/// later token (or is explicitly discarded via [`Context::discard_branch`]), the context backtracks
/// to the most recent checkpoint and replays buffered inputs from that point.
///
/// # Checkpoints and replay
///
/// With no live checkpoints, the parser moves tokens, stack segments and user data
/// in place without cloning them or buffering input for replay. A late failure
/// can require replaying every token since a checkpoint.
///
/// # Generated context types
///
/// Prefer the generated start context alias, such as `ExprContext`. If a helper
/// names this type directly, make it generic over `LIST_FOLD_SLOTS`. The generator
/// uses one slot per forced reduction when it can combine item and list reductions
/// and zero otherwise. The default of one keeps older five-argument aliases working.
///
/// # Allocators and failures
///
/// Use [`Self::new`] for `Global` or [`Self::new_in`] to supply an allocator.
/// Both report the same [`AllocationError`](crate::parser::AllocationError).
///
/// | Operation | On allocation failure |
/// | --- | --- |
/// | Construction | No context is returned. |
/// | [`Self::parse`], [`Self::feed`], [`Self::accept`] and their variants | [`Failure::Allocation`] stops every branch. Start a new parse with [`Self::reset`]. |
/// | [`Self::discard_branch`] or [`Self::reset`] | The context needs a successful reset before more input. |
/// | Queries or [`Self::try_clone`] | The original search remains usable. |
/// | Advancing a result iterator | One `Err`, then `None`. Earlier results remain valid. |
///
/// The allocator also backs generated lists and automatic boxes. A borrowed
/// allocator must outlive any output values, diagnostics, snapshots and
/// detached iterators that retain its handle. User code controls allocations
/// in actions, input iterators and ordinary [`Clone`] implementations.
///
/// # Query semantics
///
/// `&self` query methods ([`Context::can_feed`], [`Context::can_accept`], [`Context::can_panic`],
/// and [`Context::expected_token`]) simulate unvisited checkpoints across buffered tokens using
/// **pure CFG transitions only** without replaying `reduce_action`s. Consequently, an unvisited
/// checkpoint that would be pruned by a semantic error (`Err`) on an earlier
/// buffered token may temporarily still contribute to those query results until replay occurs
/// during `feed()`/`accept()`.
pub struct Context<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize = 1,
    Store: StreamStorage<Data> = (),
> {
    allocator: Data::Allocator,
    columns: Store,
    pool: NodePool<Data, StateIndex>,

    /// The single currently active parse branch, or `None` once the context is consumed.
    active: Option<ActiveBranch<Data::UserData>>,

    /// Stack of DFS backtracking checkpoints in reverse exploration order.
    checkpoints: Vec<
        Checkpoint<Data::UserData, StateIndex, Data::Location, MAX_REDUCE_RULES>,
        Data::Allocator,
    >,

    /// Ring buffer of accepted tokens from `buffer_start_index` up to `next_input_index`.
    ///
    /// Kept empty whenever no live checkpoint exists so deterministic spans pay zero buffering
    /// and zero token cloning overhead.
    input_buffer:
        ReplayBuffer<BufferedInput<P::Term, P::TermClass, Data::Location>, Data::Allocator>,

    /// Logical token index of `input_buffer[0]` (equals `next_input_index` when buffer is empty).
    buffer_start_index: usize,

    /// Logical token index of the next token to be fed.
    next_input_index: usize,

    /// Forced reductions, including eligible folds within this lookahead.
    linear: Vec<LinearReduction<StateIndex, LIST_FOLD_SLOTS>, Data::Allocator>,
    simulated: Vec<StateIndex, Data::Allocator>,

    /// Reusable CFG-only feed plan container.
    feed_plan_container: FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>,

    /// Reusable plan container for `&self` query methods (`can_feed`, `can_accept`, `can_panic`).
    can_feed_plan_container: RefCell<FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>>,

    // Only Global constructors install this hook. A context created with
    // new_in may borrow a local allocator and must never escape into TLS.
    return_root: Option<fn(&mut NodePool<Data, StateIndex>)>,

    /// Decoded parser tables shared across all branches.
    tables: &'static P::Tables,
    _phantom: core::marker::PhantomData<(P, Start)>,
}

// A caller may reset a consumed context. Its reservation remains its
// own until drop. Only a cleared, unused stack is eligible for reuse.
impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize,
    Store: StreamStorage<Data>,
> Drop for Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>
{
    #[inline]
    fn drop(&mut self) {
        if super::node::reuse_root::<Data>()
            && self.active.is_none()
            && let Some(recycle) = self.return_root
        {
            recycle(&mut self.pool);
        }
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>
{
    /// Start a parse with `userdata` and the default `Global` allocator.
    ///
    /// # Errors
    ///
    /// Returns [`AllocationError`](crate::parser::AllocationError) if the
    /// initial parser storage cannot be allocated. Use [`Self::new_in`] to
    /// choose a different allocator.
    #[inline]
    pub fn new(userdata: Data::UserData) -> AllocResult<Self>
    where
        Data: SemanticValue<Allocator = alloc::alloc::Global> + 'static,
        StateIndex: 'static,
    {
        Self::with_stack_capacity(userdata, 0)
    }
    /// Start a parse with `userdata` and the supplied allocator.
    ///
    /// The generated context infers its allocator type from this argument.
    /// Pass `&arena` to borrow an allocator that does not implement `Copy`.
    /// Explicit handles bypass the thread-local cache, even for `Global`.
    /// [`Self::reset`] retains the same handle.
    ///
    /// # Errors
    ///
    /// Returns [`AllocationError`](crate::parser::AllocationError) if the
    /// initial parser storage cannot be allocated.
    #[inline]
    pub fn new_in(userdata: Data::UserData, allocator: Data::Allocator) -> AllocResult<Self> {
        Self::with_stack_capacity_in(userdata, 0, allocator)
    }
    /// Return the handle used by this context.
    pub fn allocator(&self) -> Data::Allocator {
        self.allocator
    }

    /// Start with space for at least `capacity` LR states and values in
    /// the root stack, including the virtual start. The stack can still
    /// grow. The hint does not reserve storage for ASTs or typed payloads.
    /// Use a measured stack depth for similar inputs. For untrusted data,
    /// cap the hint independently of the input length.
    ///
    /// # Errors
    ///
    /// Returns [`AllocationError`](crate::parser::AllocationError) if the
    /// capacity is too large or the initial allocation fails.
    #[inline]
    pub fn with_stack_capacity(userdata: Data::UserData, capacity: usize) -> AllocResult<Self>
    where
        Data: SemanticValue<Allocator = alloc::alloc::Global> + 'static,
        StateIndex: 'static,
    {
        if super::node::reuse_root::<Data>() {
            let mut context = Self::allocate(
                userdata,
                capacity,
                alloc::alloc::Global,
                Some(Data::exchange_spare),
            )?;
            context.return_root = Some(super::node::store_spare::<P, Data>);
            Ok(context)
        } else {
            Self::with_stack_capacity_in(userdata, capacity, alloc::alloc::Global)
        }
    }
    /// Like [`Self::with_stack_capacity`], using the handle from [`Self::new_in`].
    /// The capacity hint includes the virtual start symbol.
    #[inline]
    pub fn with_stack_capacity_in(
        userdata: Data::UserData,
        capacity: usize,
        allocator: Data::Allocator,
    ) -> AllocResult<Self> {
        Self::allocate(userdata, capacity, allocator, None)
    }

    #[inline(always)]
    fn allocate(
        userdata: Data::UserData,
        capacity: usize,
        allocator: Data::Allocator,
        exchange: Option<fn(&mut super::node::SpareStack<Data, StateIndex>)>,
    ) -> AllocResult<Self> {
        const {
            assert!(LIST_FOLD_SLOTS <= 1);
            assert!(!Data::HAS_LIST_FOLDS || LIST_FOLD_SLOTS == 1);
        }
        P::__assert_rusty_lr_parser_version_compatible();
        let mut context = Self::empty(P::get_tables(), allocator);
        // Even a short input starts with the virtual symbol. Give the
        // initial prefix room for a pair of operands before a first split,
        // without making the same reservation for each branch segment.
        let capacity = if capacity != 0 {
            capacity
        } else if core::mem::size_of::<Data>() > 64 || core::mem::size_of::<Data::Location>() > 32 {
            1
        } else if P::HAS_CONFLICTS {
            8
        } else {
            32
        };
        let root_node = super::node::new_root::<P, Data>(&mut context.pool, capacity, exchange)?;
        context.active = Some(ActiveBranch {
            node: root_node,
            userdata,
        });
        context.init_start_branch(Start::BRANCH_INDEX)?;
        Ok(context)
    }

    /// Begin a new parse at token zero, discarding any pending branches.
    /// Reuses available stack storage. Iterators from [Self::parse_all] and
    /// [Self::accept_all] own their search buffers and remain usable independently.
    ///
    /// # Errors
    ///
    /// Reset may need fresh storage, for example after a result iterator
    /// took ownership of the previous stacks. On failure [`Self::is_invalid`]
    /// remains true. Retry `reset` with new user data or drop the context.
    pub fn reset(&mut self, userdata: Data::UserData) -> AllocResult<()> {
        let result = self.reset_inner(userdata);
        if result.is_err() {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn reset_inner(&mut self, userdata: Data::UserData) -> AllocResult<()> {
        self.columns = Store::default();
        self.active = None;
        self.checkpoints.clear();
        self.input_buffer.clear();
        self.pool.clear();
        self.buffer_start_index = 0;
        self.next_input_index = 0;
        self.linear.clear();
        self.simulated.clear();
        self.feed_plan_container.clear_plans();
        self.can_feed_plan_container.get_mut().clear_plans();
        let node = self.pool.new_node()?;
        self.active = Some(ActiveBranch { node, userdata });
        self.init_start_branch(Start::BRANCH_INDEX)?;
        Ok(())
    }

    // An unsuccessful growth can leave partially moved stacks. Never try
    // to replay another branch or inspect the mismatched columns.
    #[cold]
    #[inline(never)]
    fn abandon(&mut self) {
        self.active = None;
        self.columns = Store::default();
        self.checkpoints.clear();
        self.input_buffer.clear();
        self.pool.clear();
        self.buffer_start_index = self.next_input_index;
        self.linear.clear();
        self.simulated.clear();
        self.feed_plan_container.clear_plans();
        self.can_feed_plan_container.get_mut().clear_plans();
    }

    fn empty(tables: &'static P::Tables, allocator: Data::Allocator) -> Self {
        Self {
            allocator,
            columns: Store::default(),
            return_root: None,
            pool: NodePool::new_in(allocator),
            active: None,
            checkpoints: Vec::new_in(allocator),
            input_buffer: ReplayBuffer::new_in(allocator),
            buffer_start_index: 0,
            next_input_index: 0,
            linear: Vec::new_in(allocator),
            simulated: Vec::new_in(allocator),
            feed_plan_container: FeedPlanContainer::new_in(allocator),
            can_feed_plan_container: RefCell::new(FeedPlanContainer::new_in(allocator)),
            tables,
            _phantom: core::marker::PhantomData,
        }
    }

    /// Like [`Self::new`], using `Default::default()` as user data and `Global` as the allocator.
    #[inline]
    pub fn with_default_userdata() -> AllocResult<Self>
    where
        Data::UserData: Default,
        Data: SemanticValue<Allocator = alloc::alloc::Global> + 'static,
        StateIndex: 'static,
    {
        Self::new(Default::default())
    }

    fn init_start_branch(&mut self, branch_idx: u32) -> AllocResult<()> {
        let class = P::TermClass::from_virtual_start(branch_idx);
        // Generated virtual starts have a single plain shift.
        let shift_to = P::DIRECT
            .and_then(|tables| tables.actions.get(class.to_usize()).copied())
            .filter(|entry| entry >> 16 == 1)
            .map(|entry| StateIndex::from_usize_unchecked((entry & 0x7fff) as usize))
            .or_else(|| self.tables.shift_goto_class(0, class).map(|s| s.state))
            .unwrap_or_else(|| {
                panic!(
                    "Failed to resolve shift for virtual start branch {}",
                    branch_idx
                )
            });
        let root_node_idx = self.active.as_ref().unwrap().node;
        let root_node = self.pool.node_mut(root_node_idx);
        root_node.state_stack.push_checked(shift_to)?;
        root_node.data_stack.push_checked(Data::new_empty())?;
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            root_node
                .location_stack
                .push_checked(Data::Location::new(core::iter::empty(), 0))?;
        }
        #[cfg(feature = "tree")]
        {
            root_node
                .tree_stack
                .push_checked(crate::tree::Tree::new_terminal(
                    TerminalSymbol::VirtualStart(branch_idx),
                ))?;
        }
        Ok(())
    }

    /// Returns `true` when no active parse branch remains (the context has been consumed).
    pub fn is_invalid(&self) -> bool {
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
            .expect("userdata() requires an active parse branch")
    }

    /// Borrow the user data for the current active branch as an iterator.
    pub fn userdata_all(&self) -> impl Iterator<Item = &Data::UserData> {
        self.active.iter().map(|branch| &branch.userdata)
    }

    /// Mutably borrow the user data for the current active parse branch.
    ///
    /// Edits apply only to this branch. Backtracking restores the user data saved at the
    /// checkpoint. Put updates that must run during replay in reduce actions.
    pub fn userdata_mut(&mut self) -> &mut Data::UserData {
        self.active
            .as_mut()
            .map(|branch| &mut branch.userdata)
            .expect("userdata_mut() requires an active parse branch")
    }

    /// Mutably borrow the user data for the current active branch as an iterator.
    /// This excludes saved checkpoints, just like [Self::userdata_mut].
    pub fn userdata_all_mut(&mut self) -> impl Iterator<Item = &mut Data::UserData> {
        self.active.iter_mut().map(|branch| &mut branch.userdata)
    }

    /// Get the current parser state of the active branch.
    pub fn state(&self) -> usize {
        self.active
            .as_ref()
            .map(|branch| self.pool.state(branch.node))
            .expect("state() requires an active parse branch")
    }

    /// Get the current parser state of the active branch as an iterator.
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

    /// Copy the current branch, checkpoints and buffered tokens using the same allocator.
    ///
    /// Prefer this method to [`Clone::clone`] when allocation failures must
    /// be reported. The generated parser can use
    /// [`TryBranchClone`](crate::parser::allocation::TryBranchClone) for
    /// semantic values. User data and input tokens still use ordinary `Clone`.
    ///
    /// # Errors
    ///
    /// A failed reservation returns [`AllocationError`](crate::parser::AllocationError)
    /// and leaves the original search usable.
    pub fn try_clone(&self) -> AllocResult<Self>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let mut copy = Self::empty(self.tables, self.allocator);
        copy.return_root = self.return_root;
        copy.pool = self.pool.try_copy()?;
        if let (Some(columns), Some(active)) = (self.columns.columns(), &self.active) {
            let top = copy.pool.node_mut(active.node);
            debug_assert!(top.data_stack.is_empty());
            columns.snapshot(&top.state_stack, &mut top.data_stack)?;
        }
        copy.active = self.active.clone();
        copy.checkpoints =
            crate::parser::allocation::copy_list(&self.checkpoints, |cp| Ok(cp.clone()))?;
        copy.input_buffer = self.input_buffer.try_copy()?;
        copy.buffer_start_index = self.buffer_start_index;
        copy.next_input_index = self.next_input_index;
        Ok(copy)
    }

    /// For debugging: get the syntax tree list of the active branch from root to top.
    #[cfg(feature = "tree")]
    pub fn to_tree_list(
        &self,
    ) -> AllocResult<crate::tree::TreeList<Data::Term, Data::NonTerm, Data::Allocator>>
    where
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        let branch = self
            .active
            .as_ref()
            .expect("to_tree_list() requires an active parse branch");
        let mut trees = Vec::new_in(self.allocator);
        for tree in self.pool.tree_iter(branch.node) {
            trees.push_checked(tree.try_copy()?)?;
        }
        trees.reverse();
        Ok(crate::tree::TreeList { trees })
    }

    /// For debugging: verifies node-pool reachability, reference counts, and buffer invariants.
    pub fn debug_check(&self) -> AllocResult<()> {
        let roots = self
            .active
            .iter()
            .map(|branch| branch.node)
            .chain(self.checkpoints.iter().map(|cp| cp.node));
        let cp_nodes = self.checkpoints.iter().map(|cp| cp.node);
        self.pool.debug_check(roots, cp_nodes)?;

        // Verify checkpoint ordering and input buffer bounds.
        if !Data::HAS_MERGES {
            for window in self.checkpoints.windows(2) {
                assert!(window[0].input_index <= window[1].input_index);
            }
        }
        if !self.checkpoints.is_empty() {
            for cp in &self.checkpoints {
                assert!(
                    (self.buffer_start_index..=self.next_input_index).contains(&cp.input_index)
                );
            }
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
        Ok(())
    }

    #[cold]
    fn invalid_context_error(
        &self,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
    ) -> ParseError<
        Data::Term,
        Data::Location,
        Data::ReduceActionError,
        Data::UserData,
        Data::Allocator,
    > {
        debug_assert!(
            !self.is_invalid(),
            "cannot feed or accept an invalid parser context"
        );
        ParseError {
            term,
            location,
            branch_errors: Vec::new_in(self.allocator),
            input_index: self.next_input_index,
            invalid_context: true,
        }
    }

    fn oldest_checkpoint(
        &self,
    ) -> Option<&Checkpoint<Data::UserData, StateIndex, Data::Location, MAX_REDUCE_RULES>> {
        if Data::HAS_MERGES {
            self.checkpoints.iter().min_by_key(|cp| cp.input_index)
        } else {
            self.checkpoints.first()
        }
    }

    fn trim_input_buffer(&mut self) {
        if let Some(first_cp) = self.oldest_checkpoint() {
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
    ) -> AllocResult<()> {
        Ok(if !self.checkpoints.is_empty() {
            if self.input_buffer.is_empty() {
                self.buffer_start_index = input_index;
            }
            debug_assert_eq!(
                self.buffer_start_index + self.input_buffer.len(),
                input_index
            );
            self.input_buffer.push_back(input)?;
        })
    }

    /// Validate the whole lookahead before executing any semantic action. Only a
    /// genuine choice needs the sibling links of the general GLR plan.
    #[inline(always)]
    fn plan_feed_for_node(
        &mut self,
        node: NodeId,
        class: P::TermClass,
        first_rule: Option<usize>,
    ) -> AllocResult<Option<FeedPath<StateIndex>>> {
        let mut range = FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::node_subrange(
            &self.pool, node,
        );
        let extra = &mut self.simulated;
        extra.clear();
        self.linear.clear();
        let mut state =
            FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::simulated_state(
                &self.pool, extra, range,
            );
        // A direct lookup can supply the first rule. Replay and EOF start
        // with a fresh lookup. In either case, the stack stays speculative.
        let mut pending = first_rule;
        loop {
            if let Some(rule) = pending {
                // The next non-empty reduction consumes this goto immediately.
                // Keep it in the plan and materialize it only for epsilon or a conflict.
                let info = self.tables.rule(rule);
                let pop = match (self.linear.last(), info.len) {
                    (Some(last), 0) => {
                        extra.push_checked(last.goto.state)?;
                        0
                    }
                    (Some(_), len) => len - 1,
                    (None, len) => len,
                };
                range = FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::pop_simulated(
                    &self.pool, extra, range, pop,
                );
                let base =
                    FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::simulated_state(
                        &self.pool, extra, range,
                    );
                let goto = self
                    .tables
                    .shift_goto_nonterm(base, info.lhs)
                    .expect("missing goto after reduction");
                let fold = [Data::planned_list_fold(rule); LIST_FOLD_SLOTS];
                self.linear
                    .push_checked(LinearReduction { rule, goto, fold })?;
                state = goto.state.into_usize();
            }
            // Replay often crosses shared stack segments. Use the same
            // decoded cells as the exclusive path, but record each goto
            // until the complete lookahead has been validated.
            if P::HAS_CONFLICTS && !Data::HAS_MERGES {
                if let Some(direct) = P::DIRECT {
                    let cell = direct.actions[state * direct.width + class.to_usize()];
                    if cell >> 16 == 1 {
                        return Ok(Some(FeedPath::Shift(
                            ShiftTarget::new(
                                StateIndex::from_usize_unchecked((cell & 0x7fff) as usize),
                                cell & 0x8000 != 0,
                            ),
                            0,
                            FoldAction::None,
                        )));
                    }
                    if cell >> 31 != 0 {
                        let len = ((cell >> 22) & 511) as usize;
                        if len > 0 {
                            let pop = len - usize::from(!self.linear.is_empty());
                            range = FeedPlanContainer::<P::NonTerm, StateIndex,Data::Allocator>::pop_simulated(
                                &self.pool, extra, range, pop,
                            );
                            let base = FeedPlanContainer::<P::NonTerm, StateIndex,Data::Allocator>::simulated_state(
                                &self.pool, extra, range,
                            );
                            let rule = (cell & 0xfff) as usize;
                            let raw = direct.gotos
                                [base * direct.goto_width + ((cell >> 12) & 1023) as usize];
                            state = (raw & 0x7fff) as usize;
                            let goto = ShiftTarget::new(
                                StateIndex::from_usize_unchecked(state),
                                raw & 0x8000 != 0,
                            );
                            self.linear.push_checked(LinearReduction {
                                rule,
                                goto,
                                fold: [Data::planned_list_fold(rule); LIST_FOLD_SLOTS],
                            })?;
                            pending = None;
                            continue;
                        }
                    }
                }
            }
            let Some(action) = self.tables.term_action(state, class) else {
                if P::HAS_CHAINS {
                    let offset = if self.linear.is_empty() {
                        self.pool.sub_offset(node)
                    } else {
                        0
                    };
                    let step = match self.tables.chain_step(state, offset as usize) {
                        Some(v) => v,
                        None => return Ok(None),
                    };
                    return Ok((class.to_usize() == step.expected.to_usize()).then_some(
                        FeedPath::Shift(step.target, step.next_offset, FoldAction::None),
                    ));
                }
                return Ok(None);
            };
            let Some(rules) = action.reduce() else {
                return Ok(action
                    .shift_with_fold()
                    .map(|(target, fold)| FeedPath::Shift(target, 0, fold)));
            };
            let mut rules = rules.to_iter();
            // With live alternatives the first merge target ends the linear
            // prefix. Validate its entire suffix before executing the prefix.
            let forced = (!P::HAS_CONFLICTS || (action.shift().is_none() && rules.len() == 1))
                .then(|| rules.next().unwrap().into_usize())
                .filter(|&rule| {
                    !P::HAS_CONFLICTS
                        || !Data::HAS_MERGES
                        || self.checkpoints.is_empty()
                        || !Data::is_merge_target(self.tables.rule(rule).lhs)
                });
            let Some(rule) = forced else {
                if !P::ERROR_USED
                    && !Data::HAS_MERGES
                    && extra.is_empty()
                    && let TermActionRef::ReduceThenShift(left, ids) = action
                    && ids.to_iter().len() == 1
                {
                    let rule = ids.to_iter().next().unwrap().into_usize();
                    let info = self.tables.rule(rule);
                    if info.len > 0 {
                        let pop = info.len - usize::from(!self.linear.is_empty());
                        let r=FeedPlanContainer::<P::NonTerm,StateIndex,Data::Allocator>::pop_simulated(&self.pool,extra,range,pop);
                        let base=FeedPlanContainer::<P::NonTerm,StateIndex,Data::Allocator>::simulated_state(&self.pool,extra,r);
                        if let Some(dest) = self.tables.shift_goto_nonterm(base, info.lhs)
                            && let Some(TermActionRef::Shift(right)) =
                                self.tables.term_action(dest.state.into_usize(), class)
                        {
                            return Ok(Some(FeedPath::Fork(rule, left, right)));
                        }
                    }
                }
                // The general planner reads its top from the simulated stack.
                // Two reductions of the same positive width may both end
                // immediately in a shift. The base stack is identical. No
                // reusable plan needs to survive this fork.
                if !P::ERROR_USED
                    && !Data::HAS_MERGES
                    && extra.is_empty()
                    && let TermActionRef::Reduce(ids) = action
                    && ids.to_iter().len() == 2
                {
                    let mut rules = ids.to_iter();
                    let first = rules.next().unwrap().into_usize();
                    let second = rules.next().unwrap().into_usize();
                    let a = self.tables.rule(first);
                    let b = self.tables.rule(second);
                    if a.len != 0 && a.len == b.len {
                        let pop = a.len - usize::from(!self.linear.is_empty());
                        let r=FeedPlanContainer::<P::NonTerm,StateIndex,Data::Allocator>::pop_simulated(&self.pool,extra,range,pop);
                        let base=FeedPlanContainer::<P::NonTerm,StateIndex,Data::Allocator>::simulated_state(&self.pool,extra,r);
                        let target = |nt| {
                            let dest = self.tables.shift_goto_nonterm(base, nt)?;
                            match self.tables.term_action(dest.state.into_usize(), class)? {
                                TermActionRef::Shift(target) => Some(target),
                                _ => None,
                            }
                        };
                        if let (Some(left), Some(right)) = (target(a.lhs), target(b.lhs)) {
                            return Ok(Some(FeedPath::Pair(first, second, left, right)));
                        }
                    }
                }
                if let Some(last) = self.linear.last() {
                    extra.push_checked(last.goto.state)?;
                }
                // Continue from the simulated stack. A failed suffix rejects the entire prefix.
                return Ok(self
                    .feed_plan_container
                    .plan_feed(&self.pool, self.tables, extra, range, 0, class)?
                    .map(FeedPath::Plan));
            };
            pending = Some(rule);
        }
    }

    // The planner stops before a merge target whenever a checkpoint is
    // live. A target left in a linear prefix is a singleton, but its value
    // may still need to be dropped before the next user action.
    #[inline(always)]
    fn finish_linear_merge(tables: &P::Tables, rule: usize, node: &mut Node<Data, StateIndex>) {
        let lhs = tables.rule(rule).lhs;
        if Data::is_merge_target(lhs) {
            Data::finish_merge(lhs, node.data_stack.last_mut().unwrap());
        }
    }

    /// On an exclusive node every nonempty reduction consumes the preceding
    /// goto. Keep only the logical depth until we reach a fold, an empty rule
    /// or the edge of the node. Actions still see the complete value stack.
    #[cfg(not(feature = "tree"))]
    #[inline(always)]
    fn execute_local_prefix(
        pool: &mut NodePool<Data, StateIndex>,
        tables: &P::Tables,
        linear: &[LinearReduction<StateIndex, LIST_FOLD_SLOTS>],
        node: NodeId,
        term: &TerminalSymbol<P::Term>,
        userdata: &mut Data::UserData,
    ) -> Result<usize, Failure<ReduceFailure<Data::ReduceActionError>>> {
        let top = pool.node_mut(node);
        if !top.is_exclusive() {
            return Ok(0);
        }
        let mut depth = top.state_stack.len();
        let mut done = 0;
        for step in linear {
            if step.list_fold() != FoldAction::None {
                break;
            }
            let count = tables.rule(step.rule).len;
            if count == 0 || count > depth {
                break;
            }
            depth -= count;
            let mut location = Data::Location::new(core::iter::empty(), 0);
            if let Err(source) = Data::reduce_action(
                &mut top.data_stack,
                &mut top.location_stack,
                step.goto.push,
                step.rule,
                term,
                userdata,
                &mut location,
            )
            .separate()?
            {
                // A rejected reduction reports the state after popping its RHS.
                top.state_stack.truncate(depth);
                let state = pool.state(node);
                pool.release_node_recursive(node);
                return Err(Failure::Syntax(ReduceFailure { state, source }));
            }
            if Data::HAS_MERGES {
                Self::finish_linear_merge(tables, step.rule, top);
            }
            depth += 1;
            done += 1;
        }
        if done != 0 {
            top.state_stack.truncate(depth);
            top.state_stack[depth - 1] = linear[done - 1].goto.state;
            top.sub_offset = 0;
        }
        Ok(done)
    }

    /// Plan first: NoAction must leave both the stack and user data unchanged.
    #[inline(always)]
    fn prepare_step(
        &mut self,
        mut branch: ActiveBranch<Data::UserData>,
        class: P::TermClass,
        lookahead: &Lookahead<P::Term>,
        feedable: &mut bool,
        first_rule: Option<usize>,
    ) -> Result<
        (ActiveBranch<Data::UserData>, FeedPath<StateIndex>),
        Failure<StepOutcome<Data::UserData, Data::ReduceActionError>>,
    >
    where
        Data: Clone,
        P::Term: Clone,
    {
        #[cfg(not(feature = "tree"))]
        if !P::HAS_CONFLICTS
            && !Data::HAS_MERGES
            && Data::ELIDE_NOOP_LOCATION_STACK
            && matches!(lookahead, Lookahead::Borrowed(TerminalSymbol::Eof))
            && P::DIRECT.is_some()
            && self.pool.node(branch.node).state_stack.len() >= 32
        {
            let top = self.pool.node_mut(branch.node);
            if let Some(result) = Self::deep_eof(top, &mut branch.userdata)? {
                *feedable = true;
                return match result {
                    Ok(target) => Ok((branch, FeedPath::Shift(target, 0, FoldAction::None))),
                    Err(err) => {
                        self.pool.release_node_recursive(branch.node);
                        Err(Failure::Syntax(StepOutcome::ReduceError {
                            state: err.state,
                            source: err.source,
                            userdata: branch.userdata,
                        }))
                    }
                };
            }
        }
        let Some(path) = self.plan_feed_for_node(branch.node, class, first_rule)? else {
            return Err(Failure::Syntax(StepOutcome::NoAction(branch)));
        };
        *feedable = true;
        let term = lookahead.term(&self.input_buffer);
        #[cfg(feature = "tree")]
        let start = 0;
        #[cfg(not(feature = "tree"))]
        let start =
            if P::HAS_CONFLICTS && Data::ELIDE_NOOP_LOCATION_STACK && !self.linear.is_empty() {
                match Self::execute_local_prefix(
                    &mut self.pool,
                    self.tables,
                    &self.linear,
                    branch.node,
                    term,
                    &mut branch.userdata,
                ) {
                    Ok(done) => done,
                    Err(Failure::Allocation(e)) => return Err(e.into()),
                    Err(Failure::Syntax(err)) => {
                        return Err(Failure::Syntax(StepOutcome::ReduceError {
                            state: err.state,
                            source: err.source,
                            userdata: branch.userdata,
                        }));
                    }
                }
            } else {
                0
            };
        // Index relative to the complete plan so the first remaining fold can
        // still see the goto committed by execute_local_prefix.
        for (offset, step) in self.linear[start..].iter().enumerate() {
            let index = start + offset;
            let fold = step.list_fold();
            // The item action has succeeded. Check ownership only now, since it can change.
            if Data::HAS_LIST_FOLDS
                && fold != FoldAction::None
                && index != 0
                && self.pool.node_mut(branch.node).try_fold_list::<P>(
                    self.tables,
                    self.linear[index - 1].goto,
                    step.goto,
                    fold,
                )?
            {
                continue;
            }
            match Self::execute_reduce(
                &mut self.pool,
                self.tables,
                branch.node,
                Reduction::Linear(step.rule, step.goto),
                term,
                true,
                &mut branch.userdata,
            ) {
                Ok(next) => {
                    branch.node = next;
                    if Data::HAS_MERGES {
                        Self::finish_linear_merge(self.tables, step.rule, self.pool.node_mut(next));
                    }
                }
                Err(Failure::Allocation(e)) => return Err(e.into()),
                Err(Failure::Syntax(err)) => {
                    return Err(Failure::Syntax(StepOutcome::ReduceError {
                        state: err.state,
                        source: err.source,
                        userdata: branch.userdata,
                    }));
                }
            }
        }
        Ok((branch, path))
    }

    #[inline(always)]
    fn execute_reduce(
        pool: &mut NodePool<Data, StateIndex>,
        tables: &'static P::Tables,
        node: NodeId,
        reduction: Reduction<P::NonTerm, StateIndex>,
        term: &TerminalSymbol<P::Term>,
        can_reuse_node_for_reduce: bool,
        userdata: &mut Data::UserData,
    ) -> Result<NodeId, Failure<ReduceFailure<Data::ReduceActionError>>>
    where
        Data: Clone,
        P::Term: Clone,
    {
        let (rule_index, count, lhs, planned_goto) = match reduction {
            Reduction::Planned(red) => (
                red.rule_index,
                red.tokens_len,
                red.lhs,
                Some(red.next_nonterm_shift),
            ),
            Reduction::Linear(rule_index, goto) => {
                let rule = tables.rule(rule_index);
                (rule_index, rule.len, rule.lhs, Some(goto))
            }
            Reduction::Rule(rule_index) => {
                let rule = tables.rule(rule_index);
                (rule_index, rule.len, rule.lhs, None)
            }
        };
        let new_location = if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(core::iter::empty(), 0)
        } else {
            Data::Location::new(pool.location_iter(node), count)
        };

        let node_to_shift =
            pool.prepare_reduce_node(node, count, count, can_reuse_node_for_reduce)?;

        // A resumed checkpoint has only a rule index. Fresh plans already computed the goto.
        let next_nonterm_shift = match planned_goto {
            Some(target) => target,
            None => tables
                .shift_goto_nonterm(pool.state(node_to_shift), lhs)
                .expect("missing goto after reduction"),
        };

        match Self::apply_reduction(
            pool.node_mut(node_to_shift),
            rule_index,
            next_nonterm_shift,
            term,
            userdata,
            new_location,
            #[cfg(feature = "tree")]
            (lhs, count),
        ) {
            Ok(()) => Ok(node_to_shift),
            Err(Failure::Allocation(e)) => Err(e.into()),
            Err(Failure::Syntax(source)) => {
                let state = pool.state(node_to_shift);
                pool.release_node_recursive(node_to_shift);
                Err(Failure::Syntax(ReduceFailure { state, source }))
            }
        }
    }

    // Both planners pop the RHS states first. Values and locations must
    // remain available until the generated action has consumed them.
    #[inline(always)]
    fn apply_reduction(
        node: &mut Node<Data, StateIndex>,
        rule: usize,
        goto: ShiftTarget<StateIndex>,
        term: &TerminalSymbol<P::Term>,
        userdata: &mut Data::UserData,
        mut location: Data::Location,
        #[cfg(feature = "tree")] (lhs, count): (P::NonTerm, usize),
    ) -> Result<(), Failure<Data::ReduceActionError>> {
        #[cfg(feature = "tree")]
        let trees = {
            let mut rest = Vec::new_in(*node.tree_stack.allocator());
            let at = node.tree_stack.len() - count;
            super::storage::move_suffix(&mut node.tree_stack, &mut rest, at)?;
            rest
        };
        Data::reduce_action(
            &mut node.data_stack,
            &mut node.location_stack,
            goto.push,
            rule,
            term,
            userdata,
            &mut location,
        )?;
        node.state_stack.push_checked(goto.state)?;
        node.sub_offset = 0;
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            node.location_stack.push_checked(location)?;
        }
        #[cfg(feature = "tree")]
        node.tree_stack
            .push_checked(crate::tree::Tree::new_nonterminal(lhs, trees))?;
        Ok(())
    }

    /// Apply only the forced prefix of a viable CFG plan. Stop before a conflict
    /// so checkpoint creation still sees the correct stack and user data.
    #[inline(always)]
    fn reduce_linear_prefix(
        pool: &mut NodePool<Data, StateIndex>,
        tables: &'static P::Tables,
        plans: &FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>,
        mut id: usize,
        node: &mut NodeId,
        term: &TerminalSymbol<P::Term>,
        userdata: &mut Data::UserData,
    ) -> Result<PlanEnd<StateIndex>, Failure<ReduceFailure<Data::ReduceActionError>>>
    where
        Data: Clone,
        P::Term: Clone,
    {
        loop {
            let plan = &plans.plans[id];
            let Some(first) = plan.first_reduction() else {
                return Ok(PlanEnd::Shift(
                    plan.shift.unwrap(),
                    plan.next_sub_offset,
                    plan.fold(),
                ));
            };
            let red = &plans.reductions[first];
            if plan.shift.is_some() || red.next_sibling.is_some() {
                break;
            }
            *node = Self::execute_reduce(
                pool,
                tables,
                *node,
                Reduction::Planned(red),
                term,
                true,
                userdata,
            )?;
            id = red.next_plan;
        }
        Ok(PlanEnd::Conflict(id))
    }

    #[inline(always)]
    fn shift_node_for_terminal(
        &mut self,
        node: NodeId,
        fold: FoldAction,
        shift: ShiftTarget<StateIndex>,
        next_sub_offset: u16,
        term: Option<TerminalSymbol<P::Term>>,
        location: Data::Location,
    ) -> AllocResult<NodeId>
    where
        P::Term: Clone,
    {
        Ok(self.pool.shift_terminal::<P>(
            node,
            self.tables,
            fold,
            shift,
            next_sub_offset,
            term,
            location,
        )?)
    }

    /// Pin the branch before exploring competing actions.
    #[inline]
    fn pair_entry(
        &mut self,
        node: NodeId,
        user: Data::UserData,
        index: usize,
        first: usize,
        second: usize,
        left: ShiftTarget<StateIndex>,
        right: ShiftTarget<StateIndex>,
        mut ahead: Option<Preview<'_, P::TermClass>>,
    ) -> AllocResult<(Data::UserData, StepEntry<StateIndex>)>
    where
        Data::UserData: Clone,
    {
        let reduce = |rule_index, can_reuse_node| StepEntry::Reduce {
            rule_index,
            can_reuse_node,
            next_plan: None,
        };
        if let Some(ahead) = &mut ahead {
            let a = Self::viable(self.tables, ahead, left, 0);
            let b = Self::viable(self.tables, ahead, right, 0);
            if a != b {
                return Ok((user, reduce(if a { first } else { second }, true)));
            }
        }
        let other = user.clone();
        let mut remaining_reduces = ArrayVec::new();
        remaining_reduces.push(second);
        self.checkpoints.push_checked(Checkpoint {
            node,
            userdata: user,
            input_index: index,
            kind: CheckpointKind::PendingActions {
                remaining_reduces,
                pending_shift: None,
            },
        })?;
        self.pool.pin_node(node);
        Ok((other, reduce(first, false)))
    }

    #[inline]
    fn compact_fork(
        &mut self,
        node: NodeId,
        user: Data::UserData,
        index: usize,
        rule: usize,
        shift: ShiftTarget<StateIndex>,
        next: ShiftTarget<StateIndex>,
        mut ahead: Option<Preview<'_, P::TermClass>>,
    ) -> AllocResult<(Data::UserData, StepEntry<StateIndex>)>
    where
        Data::UserData: Clone,
    {
        if let Some(ahead) = &mut ahead {
            let keep_a = Self::viable(self.tables, ahead, shift, 0);
            let keep_b = Self::viable(self.tables, ahead, next, 0);
            if keep_a && !keep_b {
                return Ok((user, StepEntry::ResumeShift(shift, 0, FoldAction::None)));
            }
            if !keep_a && keep_b {
                return Ok((
                    user,
                    StepEntry::Reduce {
                        rule_index: rule,
                        can_reuse_node: true,
                        next_plan: None,
                    },
                ));
            }
        }
        let other = user.clone();
        self.checkpoints.push_checked(Checkpoint {
            node,
            userdata: user,
            input_index: index,
            kind: CheckpointKind::PendingActions {
                remaining_reduces: ArrayVec::new(),
                pending_shift: Some(shift),
            },
        })?;
        self.pool.pin_node(node);
        Ok((
            other,
            StepEntry::Reduce {
                rule_index: rule,
                can_reuse_node: false,
                next_plan: None,
            },
        ))
    }
    #[inline]
    fn enter_conflict(
        &mut self,
        plan_id: usize,
        node: NodeId,
        userdata: Data::UserData,
        input_index: usize,
        error_location: Option<&Data::Location>,
    ) -> AllocResult<(Data::UserData, StepEntry<StateIndex>)>
    where
        Data::UserData: Clone,
    {
        let plan = self.feed_plan_container.plans[plan_id];
        let shift = plan.shift;
        let first_rid = plan.first_reduction().expect("conflict needs a reduction");
        let first_red = self.feed_plan_container.reductions[first_rid];
        debug_assert!(first_red.next_sibling.is_some() || shift.is_some());

        debug_assert_eq!(plan.next_sub_offset, 0);
        let (entry, mut next, pending_shift) = match (shift, plan.shift_reduce_order) {
            (Some(target), ShiftReduceOrder::ShiftFirst) => (
                StepEntry::ResumeShift(target, plan.next_sub_offset, plan.fold()),
                Some(first_rid),
                None,
            ),
            _ => (
                StepEntry::Reduce {
                    rule_index: first_red.rule_index,
                    can_reuse_node: false,
                    next_plan: Some(first_red.next_plan),
                },
                first_red.next_sibling,
                shift,
            ),
        };
        let mut remaining_reduces = ArrayVec::<usize, MAX_REDUCE_RULES>::new();
        while let Some(rid) = next {
            let reduction = self.feed_plan_container.reductions[rid];
            remaining_reduces.push(reduction.rule_index);
            next = reduction.next_sibling;
        }
        // Resume in plan order with O(1) pops, including multi-reduce conflicts.
        remaining_reduces.reverse();
        let kind = match error_location {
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
        let branch_userdata = userdata.clone();
        self.pool.pin_node(node);
        self.checkpoints.push_checked(Checkpoint {
            node,
            userdata,
            input_index,
            kind,
        })?;
        Ok((branch_userdata, entry))
    }

    /// The input buffer stays fixed until shift. Resolve replay tokens by index so
    /// planning can borrow the context mutably without cloning the lookahead.
    #[inline(always)]
    fn run_reductions(
        &mut self,
        mut node: NodeId,
        mut userdata: Data::UserData,
        input_index: usize,
        mut entry: StepEntry<StateIndex>,
        class: P::TermClass,
        lookahead: Lookahead<P::Term>,
        error_location: Option<&Data::Location>,
        feedable_flag: &mut bool,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> Result<
        (
            NodeId,
            Data::UserData,
            ShiftTarget<StateIndex>,
            u16,
            FoldAction,
        ),
        Failure<StepOutcome<Data::UserData, Data::ReduceActionError>>,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        loop {
            match entry {
                StepEntry::Fresh | StepEntry::Planned(_) => {
                    let plan_id = if let StepEntry::Planned(id) = entry {
                        id
                    } else {
                        let (branch, path) = self.prepare_step(
                            ActiveBranch { node, userdata },
                            class,
                            &lookahead,
                            feedable_flag,
                            None,
                        )?;
                        node = branch.node;
                        userdata = branch.userdata;
                        match path {
                            FeedPath::Shift(target, offset, fold) => {
                                return Ok((node, userdata, target, offset, fold));
                            }
                            FeedPath::Pair(first, second, left, right) => {
                                (userdata, entry) = self.pair_entry(
                                    node,
                                    userdata,
                                    input_index,
                                    first,
                                    second,
                                    left,
                                    right,
                                    None,
                                )?;
                                continue;
                            }
                            FeedPath::Fork(rule, shift, next) => {
                                (userdata, entry) = self.compact_fork(
                                    node,
                                    userdata,
                                    input_index,
                                    rule,
                                    shift,
                                    next,
                                    None,
                                )?;
                                continue;
                            }
                            FeedPath::Plan(id) => id,
                        }
                    };
                    if Data::HAS_MERGES {
                        let plan = self.feed_plan_container.plans[plan_id];
                        let Some(first) = plan.first_reduction() else {
                            return Ok((
                                node,
                                userdata,
                                plan.shift.unwrap(),
                                plan.next_sub_offset,
                                plan.fold(),
                            ));
                        };
                        let red = self.feed_plan_container.reductions[first];
                        if red.next_sibling.is_none() && plan.shift.is_none() {
                            entry = StepEntry::Reduce {
                                rule_index: red.rule_index,
                                can_reuse_node: true,
                                next_plan: Some(red.next_plan),
                            };
                        } else {
                            (userdata, entry) = self.enter_conflict(
                                plan_id,
                                node,
                                userdata,
                                input_index,
                                error_location,
                            )?;
                        }
                        continue;
                    }
                    let plan_id = match Self::reduce_linear_prefix(
                        &mut self.pool,
                        self.tables,
                        &self.feed_plan_container,
                        plan_id,
                        &mut node,
                        lookahead.term(&self.input_buffer),
                        &mut userdata,
                    ) {
                        Ok(PlanEnd::Shift(target, offset, fold)) => {
                            return Ok((node, userdata, target, offset, fold));
                        }
                        Ok(PlanEnd::Conflict(id)) => id,
                        Err(Failure::Allocation(e)) => return Err(e.into()),
                        Err(Failure::Syntax(err)) => {
                            return Err(Failure::Syntax(StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            }));
                        }
                    };
                    (userdata, entry) =
                        self.enter_conflict(plan_id, node, userdata, input_index, error_location)?;
                }
                StepEntry::Reduce {
                    rule_index,
                    can_reuse_node,
                    next_plan,
                } => {
                    let term_ref = lookahead.term(&self.input_buffer);
                    match Self::execute_reduce(
                        &mut self.pool,
                        self.tables,
                        node,
                        Reduction::Rule(rule_index),
                        term_ref,
                        can_reuse_node,
                        &mut userdata,
                    ) {
                        Ok(next_node) => {
                            node = next_node;
                            if Data::HAS_MERGES {
                                let lhs = self.tables.rule(rule_index).lhs;
                                if Data::is_merge_target(lhs) {
                                    userdata = self.collect_merges(
                                        node,
                                        userdata,
                                        lhs,
                                        input_index,
                                        class,
                                        &lookahead,
                                        error_location,
                                        errors,
                                    )?;
                                }
                            }
                            if next_plan.is_none() && !Data::HAS_MERGES && !P::ERROR_USED {
                                if let Some(DirectAction::Shift(shift, offset, fold)) =
                                    super::plan::direct_action::<P, _>(
                                        &self.pool,
                                        self.tables,
                                        node,
                                        class,
                                    )
                                {
                                    return Ok((node, userdata, shift, offset, fold));
                                }
                            }
                            entry = next_plan.map_or(StepEntry::Fresh, StepEntry::Planned);
                        }
                        Err(Failure::Allocation(e)) => return Err(e.into()),
                        Err(Failure::Syntax(err)) => {
                            return Err(Failure::Syntax(StepOutcome::ReduceError {
                                state: err.state,
                                source: err.source,
                                userdata,
                            }));
                        }
                    }
                }
                StepEntry::ResumeShift(target, offset, fold) => {
                    return Ok((node, userdata, target, offset, fold));
                }
            }
        }
    }

    /// Run a single-token DFS step starting from `(node, userdata, entry)` using a buffered token
    /// at `input_index`.
    ///
    /// When shifting the terminal and no live checkpoint remains (`checkpoints.is_empty()`) and
    /// `input_index == buffer_start_index`, the buffered token is popped and moved directly into the
    /// stack without cloning.
    #[inline(always)]
    fn run_buffered_token_step(
        &mut self,
        node: NodeId,
        userdata: Data::UserData,
        input_index: usize,
        entry: StepEntry<StateIndex>,
    ) -> AllocResult<StepOutcome<Data::UserData, Data::ReduceActionError>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        #[cfg(not(feature = "tree"))]
        let mut userdata = userdata;
        let buf_pos = input_index - self.buffer_start_index;
        let class = self.input_buffer[buf_pos].class;
        #[cfg(not(feature = "tree"))]
        if matches!(entry, StepEntry::Fresh)
            && !P::ERROR_USED
            && !Data::HAS_MERGES
            && Data::ELIDE_NOOP_LOCATION_STACK
            && let Some(direct) = P::DIRECT
        {
            let top = self.pool.node_mut(node);
            if top.is_exclusive()
                && let Some(result) = Self::local_path(
                    &direct,
                    top,
                    &mut userdata,
                    class,
                    &self.input_buffer[buf_pos].term,
                    self.tables,
                    None,
                    None,
                )?
            {
                let target = match result {
                    Ok(target) => target,
                    Err(err) => {
                        self.pool.release_node_recursive(node);
                        return Ok(StepOutcome::ReduceError {
                            state: err.state,
                            source: err.source,
                            userdata,
                        });
                    }
                };
                let term = if self.checkpoints.is_empty() && input_index == self.buffer_start_index
                {
                    self.buffer_start_index += 1;
                    Some(self.input_buffer.pop_front().unwrap().term)
                } else if target.push {
                    Some(self.input_buffer[buf_pos].term.clone())
                } else {
                    None
                };
                top.shift_terminal::<P>(
                    self.tables,
                    FoldAction::None,
                    target,
                    0,
                    term,
                    Data::Location::new(core::iter::empty(), 0),
                )?;
                return Ok(StepOutcome::Shifted(ActiveBranch { node, userdata }));
            }
        }
        let forced = match entry {
            StepEntry::ResumeShift(shift, offset, fold) => {
                Some(DirectAction::Shift(shift, offset, fold))
            }
            StepEntry::Fresh if P::HAS_CONFLICTS => {
                super::plan::direct_action::<P, _>(&self.pool, self.tables, node, class)
            }
            _ => None,
        };
        let (node, userdata, shift_target, next_sub_offset, fold) = match forced {
            Some(DirectAction::Shift(shift, offset, fold)) => (node, userdata, shift, offset, fold),
            _ => match self
                .run_reductions(
                    node,
                    userdata,
                    input_index,
                    entry,
                    class,
                    Lookahead::Buffered(buf_pos),
                    None,
                    &mut false,
                    &mut Vec::new_in(self.allocator),
                )
                .separate()?
            {
                Ok(shift) => shift,
                Err(failure) => return Ok(failure),
            },
        };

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
            fold,
            shift_target,
            next_sub_offset,
            term_opt,
            location,
        )?;
        Ok(StepOutcome::Shifted(ActiveBranch {
            node: shift_node,
            userdata,
        }))
    }

    /// Run a single-token DFS step for an owned target terminal at `input_index`.
    ///
    /// If no checkpoint exists when reaching `shift`, `input_slot` is moved directly into the
    /// stack with zero clones. Otherwise `input_slot` is kept intact for the caller to push into
    /// `input_buffer`, and `term` is cloned only if `shift.push` or `feature = "tree"` needs it.
    fn run_owned_terminal_step(
        &mut self,
        node: NodeId,
        userdata: Data::UserData,
        input_index: usize,
        input_slot: &mut Option<BufferedInput<P::Term, P::TermClass, Data::Location>>,
        entry: StepEntry<StateIndex>,
        feedable_flag: &mut bool,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<StepOutcome<Data::UserData, Data::ReduceActionError>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let class = input_slot.as_ref().unwrap().class;
        let (node, userdata, shift_target, next_sub_offset, fold) = match self
            .run_reductions(
                node,
                userdata,
                input_index,
                entry,
                class,
                Lookahead::Borrowed(&input_slot.as_ref().unwrap().term),
                None,
                feedable_flag,
                errors,
            )
            .separate()?
        {
            Ok(shift) => shift,
            Err(failure) => return Ok(failure),
        };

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
            fold,
            shift_target,
            next_sub_offset,
            term_opt,
            location,
        )?;
        Ok(StepOutcome::Shifted(ActiveBranch {
            node: shift_node,
            userdata,
        }))
    }

    // A long right-recursive suffix often ends with the same reduction at
    // every depth. Validate all the way to the EOF shift before executing
    // any action, recording runs instead of allocating a plan per frame.
    #[cfg(not(feature = "tree"))]
    #[inline(never)]
    fn deep_eof(
        top: &mut Node<Data, StateIndex>,
        userdata: &mut Data::UserData,
    ) -> AllocResult<Option<Result<ShiftTarget<StateIndex>, ReduceFailure<Data::ReduceActionError>>>>
    {
        let direct = match P::DIRECT {
            Some(v) => v,
            None => return Ok(None),
        };
        if !top.is_exclusive() || top.parent.is_some() {
            return Ok(None);
        }
        struct Run {
            rule: usize,
            len: usize,
            push: bool,
            count: usize,
        }
        let mut runs = ArrayVec::<Run, 8>::new();
        let states = &mut top.state_stack;
        let mut depth = states.len();
        let mut state = (match states.last() {
            Some(v) => v,
            None => return Ok(None),
        })
        .into_usize();
        let shift = loop {
            let action = direct.actions[state * direct.width + P::TermClass::EOF.to_usize()];
            if action & (1 << 31) == 0 {
                if action >> 16 != 1 {
                    return Ok(None);
                }
                break ShiftTarget::new(
                    StateIndex::from_usize_unchecked((action & 0x7fff) as usize),
                    action & 0x8000 != 0,
                );
            }
            // A nonempty RHS consumes the pending goto. Epsilon needs
            // additional stack slots, so defer it to the general planner.
            let len = (action >> 22 & 0x1ff) as usize;
            let stride = match len.checked_sub(1) {
                Some(v) => v,
                None => return Ok(None),
            };
            depth -= stride;
            let base = states[depth - 2].into_usize();
            let lhs = (action >> 12 & 0x3ff) as usize;
            let goto = direct.gotos[base * direct.goto_width + lhs];
            let next = (goto & 0x7fff) as usize;
            let mut count = 1;
            if next == state && stride != 0 {
                // Same state and lookahead imply the same rule. Equal
                // predecessor states imply the same goto and push flag.
                // Binary right recursion has adjacent predecessors. Verify
                // a whole block before skipping it. Leave a mismatching
                // block to the scalar walk to find the precise boundary.
                if stride == 1 {
                    while depth >= 10
                        && states[depth - 10..depth - 2]
                            .iter()
                            .fold(true, |same, &s| same & (s.into_usize() == base))
                    {
                        depth -= 8;
                        count += 8;
                    }
                }
                while depth >= stride + 2 && states[depth - stride - 2].into_usize() == base {
                    count += 1;
                    depth -= stride;
                }
            }
            (match runs
                .try_push(Run {
                    rule: (action & 0xfff) as usize,
                    len,
                    push: goto & 0x8000 != 0,
                    count,
                })
                .ok()
            {
                Some(v) => v,
                None => return Ok(None),
            });
            state = next;
        };
        let mut remaining = states.len();
        for run in runs {
            for _ in 0..run.count {
                remaining -= run.len - 1;
                let mut location = Data::Location::new(core::iter::empty(), 0);
                if let Err(source) = Data::reduce_action(
                    &mut top.data_stack,
                    &mut top.location_stack,
                    run.push,
                    run.rule,
                    &TerminalSymbol::Eof,
                    userdata,
                    &mut location,
                )
                .separate()?
                {
                    return Ok(Some(Err(ReduceFailure {
                        state: states[remaining - 2].into_usize(),
                        source,
                    })));
                }
            }
        }
        debug_assert_eq!(remaining, depth);
        states.truncate(depth);
        states[depth - 1] = StateIndex::from_usize_unchecked(state);
        top.sub_offset = 0;
        Ok(Some(Ok(shift)))
    }

    /// Run a single-token DFS step for `TerminalSymbol::Eof` at `input_index`.
    fn run_eof_step(
        &mut self,
        location: Option<&Data::Location>,
        node: NodeId,
        userdata: Data::UserData,
        input_index: usize,
        entry: StepEntry<StateIndex>,
        feedable_flag: &mut bool,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<StepOutcome<Data::UserData, Data::ReduceActionError>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let eof_location = if let Some(location) = location {
            location.clone()
        } else if Data::ELIDE_NOOP_LOCATION_STACK {
            Data::Location::new(core::iter::empty(), 0)
        } else {
            Data::Location::new(self.pool.location_iter(node), 0)
        };
        let term_sym: TerminalSymbol<P::Term> = TerminalSymbol::Eof;
        let (node, userdata, shift_target, next_sub_offset, fold) = match self
            .run_reductions(
                node,
                userdata,
                input_index,
                entry,
                P::TermClass::EOF,
                Lookahead::Borrowed(&term_sym),
                None,
                feedable_flag,
                errors,
            )
            .separate()?
        {
            Ok(shift) => shift,
            Err(failure) => return Ok(failure),
        };

        if Data::ELIDE_NOOP_LOCATION_STACK && !Data::HAS_MERGES && !cfg!(feature = "tree") {
            debug_assert_eq!(fold, FoldAction::None);
            return Ok(StepOutcome::Shifted(ActiveBranch { node, userdata }));
        }
        let shift_node = self.shift_node_for_terminal(
            node,
            fold,
            shift_target,
            next_sub_offset,
            Some(TerminalSymbol::Eof),
            eof_location,
        )?;
        Ok(StepOutcome::Shifted(ActiveBranch {
            node: shift_node,
            userdata,
        }))
    }

    /// Run a single-token DFS step for `TerminalSymbol::Error` during panic-mode recovery at
    /// `input_index`. Any branch points encountered while shifting `error` are saved as
    /// `CheckpointKind::PendingErrorActions`.
    fn run_error_shift_step(
        &mut self,
        node: NodeId,
        userdata: Data::UserData,
        input_index: usize,
        error_location: Data::Location,
        entry: StepEntry<StateIndex>,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<StepOutcome<Data::UserData, Data::ReduceActionError>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let term_sym: TerminalSymbol<P::Term> = TerminalSymbol::Error;
        let (node, userdata, shift_target, next_sub_offset, fold) = match self
            .run_reductions(
                node,
                userdata,
                input_index,
                entry,
                P::TermClass::ERROR,
                Lookahead::Borrowed(&term_sym),
                Some(&error_location),
                &mut false,
                errors,
            )
            .separate()?
        {
            Ok(shift) => shift,
            Err(failure) => return Ok(failure),
        };

        let shift_node = self.shift_node_for_terminal(
            node,
            fold,
            shift_target,
            next_sub_offset,
            Some(TerminalSymbol::Error),
            error_location,
        )?;
        Ok(StepOutcome::Shifted(ActiveBranch {
            node: shift_node,
            userdata,
        }))
    }

    /// Scan `start_node` upward (read-only) for the shallowest concrete stack prefix that can
    /// shift `P::TermClass::ERROR`. Returns `(target_node, retained_len, total_popped_count, plan_id)`.
    fn find_panic_unwind_target(
        &mut self,
        start_node: NodeId,
    ) -> AllocResult<Option<(NodeId, usize, usize, usize)>> {
        let container = &mut self.feed_plan_container;
        let extra_state_stack = &mut self.simulated;

        let mut node = start_node;
        let start_sub_offset = self.pool.sub_offset(start_node);
        let mut total_popped = 0usize;
        let mut found = None;

        'outer: loop {
            let node_len = self.pool.node(node).len();
            for retained_len in (1..=node_len).rev() {
                // A chain can only consume concrete terminals. Skip states that
                // cannot start a shift or reduction on the synthetic error token.
                let state = self.pool.node(node).state_stack[retained_len - 1].into_usize();
                if self
                    .tables
                    .term_action(state, P::TermClass::ERROR)
                    .is_none()
                {
                    total_popped += 1;
                    continue;
                }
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
                )? {
                    found = Some((node, retained_len, total_popped, plan_id));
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

        Ok(found)
    }

    /// Unwind `start_node` to `(target_node, retained_len)` without mutating any node shared by
    /// a live checkpoint or sibling child, avoiding semantic-value clones completely.
    fn unwind_node_preserving_shared(
        &mut self,
        start_node: NodeId,
        target_node: NodeId,
        retained_len: usize,
    ) -> AllocResult<NodeId> {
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
        Ok(if self.pool.node(target_node).is_exclusive() {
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
            let new_child = self.pool.new_node_with_capacity(1)?;
            self.pool.add_child(target_node, new_child);
            new_child
        } else {
            // Split `target_node` into `new_parent[..retained_len] <- target_node[retained_len..]`
            // so existing checkpoints pointing to `target_node` keep seeing the full logical stack
            // while recovery branches off `new_parent` with zero semantic value clones.
            let new_parent = self.pool.new_node()?;
            let node_ = self.pool.node_mut(target_node);

            let mut parent_data = {
                let mut rest = Vec::new_in(*node_.data_stack.allocator());
                let at = retained_len;
                super::storage::move_suffix(&mut node_.data_stack, &mut rest, at)?;
                rest
            };
            let mut parent_state = {
                let mut rest = Vec::new_in(*node_.state_stack.allocator());
                let at = retained_len;
                super::storage::move_suffix(&mut node_.state_stack, &mut rest, at)?;
                rest
            };
            let mut parent_loc = if Data::ELIDE_NOOP_LOCATION_STACK {
                Vec::new_in(self.allocator)
            } else {
                {
                    let mut rest = Vec::new_in(*node_.location_stack.allocator());
                    let at = retained_len;
                    super::storage::move_suffix(&mut node_.location_stack, &mut rest, at)?;
                    rest
                }
            };
            #[cfg(feature = "tree")]
            let mut parent_tree = {
                let mut rest = Vec::new_in(*node_.tree_stack.allocator());
                let at = retained_len;
                super::storage::move_suffix(&mut node_.tree_stack, &mut rest, at)?;
                rest
            };

            core::mem::swap(&mut parent_data, &mut node_.data_stack);
            core::mem::swap(&mut parent_state, &mut node_.state_stack);
            if !Data::ELIDE_NOOP_LOCATION_STACK {
                core::mem::swap(&mut parent_loc, &mut node_.location_stack);
            }
            #[cfg(feature = "tree")]
            core::mem::swap(&mut parent_tree, &mut node_.tree_stack);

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

            let new_child = self.pool.new_node_with_capacity(1)?;
            self.pool.add_child(new_parent, new_child);
            debug_assert!(
                !self.tables.is_chain_state(self.pool.state(new_child)),
                "panic-mode unwind stopped on chain state {}",
                self.pool.state(new_child)
            );
            new_child
        })
    }

    /// After `TerminalSymbol::Error` has been shifted onto `error_node` at `input_index`, either
    /// feed the original lookahead at `input_index` normally or absorb it into the `error`
    /// location if the lookahead still has `NoAction`.
    fn process_lookahead_after_error(
        &mut self,
        error_branch: ActiveBranch<Data::UserData>,
        input_index: usize,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<
        Result<
            ActiveBranch<Data::UserData>,
            Option<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,
        >,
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
                        errors,
                    )?
                }
                ReplayTarget::Eof(_) | ReplayTarget::None => {
                    unreachable!("panic recovery only runs for concrete terminal feeds")
                }
            }
        } else {
            self.run_buffered_token_step(
                error_branch.node,
                error_branch.userdata,
                input_index,
                StepEntry::Fresh,
            )?
        };

        Ok(match outcome {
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
                        core::iter::once(loc_ref).chain(self.pool.location_iter(branch.node)),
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
        })
    }

    /// Execute a full panic-recovery attempt for one `NoAction` branch at `input_index`.
    fn run_panic_recovery_branch(
        &mut self,
        branch: ActiveBranch<Data::UserData>,
        input_index: usize,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<
        Result<
            ActiveBranch<Data::UserData>,
            Option<ParseErrorBranch<Data::ReduceActionError, Data::UserData>>,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let Some((target_node, retained_len, total_popped, plan_id)) =
            self.find_panic_unwind_target(branch.node)?
        else {
            self.pool.release_node_recursive(branch.node);
            return Ok(Err(None));
        };

        let error_location =
            Data::Location::new(self.pool.location_iter(branch.node), total_popped);
        let unwound_node =
            self.unwind_node_preserving_shared(branch.node, target_node, retained_len)?;

        // Unwinding retained exactly the prefix used to validate this plan.
        Ok(
            match self.run_error_shift_step(
                unwound_node,
                branch.userdata,
                input_index,
                error_location,
                StepEntry::Planned(plan_id),
                errors,
            )? {
                StepOutcome::Shifted(error_branch) => {
                    self.process_lookahead_after_error(error_branch, input_index, target, errors)?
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
            },
        )
    }

    /// Replay tokens from `start_index` through `self.next_input_index` (inclusive if `target` is
    /// `Terminal` or `Eof`, exclusive if `target` is `None`).
    fn replay_from_branch(
        &mut self,
        mut branch: ActiveBranch<Data::UserData>,
        start_index: usize,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
        no_action_at_target: &mut Vec<ActiveBranch<Data::UserData>, Data::Allocator>,
        reduce_errors_at_target: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
        feedable_at_target: &mut bool,
    ) -> AllocResult<Option<ActiveBranch<Data::UserData>>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        for idx in start_index..self.next_input_index {
            match self.run_buffered_token_step(
                branch.node,
                branch.userdata,
                idx,
                StepEntry::Fresh,
            )? {
                StepOutcome::Shifted(next) => {
                    branch = next;
                }
                StepOutcome::NoAction(dead) => {
                    self.pool.release_node_recursive(dead.node);
                    return Ok(None);
                }
                StepOutcome::ReduceError { .. } => {
                    return Ok(None);
                }
            }
        }

        let target_idx = self.next_input_index;
        Ok(match target {
            ReplayTarget::None => Some(branch),
            ReplayTarget::Terminal { input } => {
                match self.run_owned_terminal_step(
                    branch.node,
                    branch.userdata,
                    target_idx,
                    input,
                    StepEntry::Fresh,
                    feedable_at_target,
                    reduce_errors_at_target,
                )? {
                    StepOutcome::Shifted(next) => Some(next),
                    StepOutcome::NoAction(na) => {
                        no_action_at_target.push_checked(na)?;
                        None
                    }
                    StepOutcome::ReduceError {
                        state,
                        source,
                        userdata,
                    } => {
                        reduce_errors_at_target.push_checked(ParseErrorBranch::reduce_action(
                            state, source, userdata,
                        ))?;
                        None
                    }
                }
            }
            ReplayTarget::Eof(location) => {
                match self.run_eof_step(
                    *location,
                    branch.node,
                    branch.userdata,
                    target_idx,
                    StepEntry::Fresh,
                    feedable_at_target,
                    reduce_errors_at_target,
                )? {
                    StepOutcome::Shifted(next) => Some(next),
                    StepOutcome::NoAction(na) => {
                        no_action_at_target.push_checked(na)?;
                        None
                    }
                    StepOutcome::ReduceError {
                        state,
                        source,
                        userdata,
                    } => {
                        reduce_errors_at_target.push_checked(ParseErrorBranch::reduce_action(
                            state, source, userdata,
                        ))?;
                        None
                    }
                }
            }
        })
    }

    #[inline(always)]
    fn resume_checkpoint(
        &mut self,
        cp_idx: usize,
    ) -> AllocResult<ResumePlan<Data::UserData, StateIndex, Data::Location>>
    where
        Data::UserData: Clone,
    {
        debug_assert_eq!(cp_idx + 1, self.checkpoints.len());
        Ok(match &mut self.checkpoints[cp_idx].kind {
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
            }
            | CheckpointKind::PendingErrorActions {
                remaining_reduces,
                pending_shift,
                ..
            } => {
                let (entry, last) = if let Some(rule_index) = remaining_reduces.pop() {
                    let last = remaining_reduces.is_empty() && pending_shift.is_none();
                    (
                        StepEntry::Reduce {
                            rule_index,
                            can_reuse_node: last,
                            next_plan: None,
                        },
                        last,
                    )
                } else {
                    let shift = pending_shift.expect("a checkpoint must have a remaining action");
                    (StepEntry::ResumeShift(shift, 0, FoldAction::None), true)
                };
                // The last alternative owns the saved branch and can reuse its node.
                let (branch, location) = if last {
                    let cp = self.checkpoints.pop().unwrap();
                    self.pool.unpin_node(cp.node);
                    let location = match cp.kind {
                        CheckpointKind::PendingErrorActions { error_location, .. } => {
                            Some(error_location)
                        }
                        _ => None,
                    };
                    (
                        ActiveBranch {
                            node: cp.node,
                            userdata: cp.userdata,
                        },
                        location,
                    )
                } else {
                    let cp = &self.checkpoints[cp_idx];
                    let location = match &cp.kind {
                        CheckpointKind::PendingErrorActions { error_location, .. } => {
                            Some(error_location.clone())
                        }
                        _ => None,
                    };
                    (
                        ActiveBranch {
                            node: cp.node,
                            userdata: cp.userdata.clone(),
                        },
                        location,
                    )
                };
                match location {
                    Some(error_location) => ResumePlan::ErrorAction {
                        branch,
                        entry,
                        error_location,
                    },
                    None => ResumePlan::Action { branch, entry },
                }
            }
        })
    }

    // After the first success no remaining branch can contribute to the
    // EOF diagnostic. Replay one saved alternative at a time and stop as
    // soon as its result is available to the iterator.
    fn next_accepted(
        &mut self,
        eof: Option<&Data::Location>,
    ) -> AllocResult<Option<(Start::StartType, Data::UserData)>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        'resume: while let Some(cp) = self.checkpoints.last() {
            let mut pos = cp.input_index;
            let ResumePlan::Action {
                mut branch,
                mut entry,
            } = self.resume_checkpoint(self.checkpoints.len() - 1)?
            else {
                unreachable!("recovery is disabled")
            };
            while pos < self.next_input_index {
                match self.run_buffered_token_step(branch.node, branch.userdata, pos, entry)? {
                    StepOutcome::Shifted(next) => branch = next,
                    StepOutcome::NoAction(dead) => {
                        self.pool.release_node_recursive(dead.node);
                        continue 'resume;
                    }
                    StepOutcome::ReduceError { .. } => continue 'resume,
                }
                pos += 1;
                entry = StepEntry::Fresh;
            }
            #[cfg(not(feature = "tree"))]
            if Data::ELIDE_NOOP_LOCATION_STACK
                && matches!(entry, StepEntry::Fresh)
                && let Some(direct) = P::DIRECT
            {
                let top = self.pool.node_mut(branch.node);
                if top.is_exclusive()
                    && let Some(result) = Self::short_eof(&direct, top, &mut branch.userdata)?
                {
                    if result.is_ok() {
                        let value = Start::extract(top.data_stack.pop().unwrap()).unwrap();
                        self.pool.release_node_recursive(branch.node);
                        return Ok(Some((value, branch.userdata)));
                    }
                    if matches!(result, Err((_, Some(_)))) {
                        self.pool.release_node_recursive(branch.node);
                        continue 'resume;
                    }
                }
            }
            match self.run_eof_step(
                eof,
                branch.node,
                branch.userdata,
                pos,
                entry,
                &mut false,
                &mut Vec::new_in(self.allocator),
            )? {
                StepOutcome::Shifted(done) => return Ok(Some(self.finish_branch(done)?)),
                StepOutcome::NoAction(dead) => self.pool.release_node_recursive(dead.node),
                StepOutcome::ReduceError { .. } => (),
            }
        }
        Ok(None)
    }

    /// Backtrack through `self.checkpoints` until a branch succeeds at `target` (or all
    /// checkpoints are exhausted).
    fn backtrack_until_success(
        &mut self,
        target: &mut ReplayTarget<'_, P::Term, P::TermClass, Data::Location>,
        no_action_at_target: &mut Vec<ActiveBranch<Data::UserData>, Data::Allocator>,
        reduce_errors_at_target: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
        feedable_at_target: &mut bool,
    ) -> AllocResult<Option<ActiveBranch<Data::UserData>>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        // Recovery can only park additional branches after a real fork.
        if !P::HAS_CONFLICTS {
            debug_assert!(self.checkpoints.is_empty());
            return Ok(None);
        }
        while !self.checkpoints.is_empty() {
            let cp_idx = self.checkpoints.len() - 1;
            let cp_input_index = self.checkpoints[cp_idx].input_index;

            let plan = self.resume_checkpoint(cp_idx)?;

            let maybe_shifted_at_cp = match plan {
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
                                reduce_errors_at_target,
                            )?,
                            ReplayTarget::Eof(location) => self.run_eof_step(
                                *location,
                                branch.node,
                                branch.userdata,
                                cp_input_index,
                                entry,
                                feedable_at_target,
                                reduce_errors_at_target,
                            )?,
                            ReplayTarget::None => {
                                unreachable!(
                                    "PendingActions checkpoint cannot exist at next_input_index during discard_branch"
                                )
                            }
                        };
                        match outcome {
                            StepOutcome::Shifted(done) => return Ok(Some(done)),
                            StepOutcome::NoAction(na) => {
                                no_action_at_target.push_checked(na)?;
                                continue;
                            }
                            StepOutcome::ReduceError {
                                state,
                                source,
                                userdata,
                            } => {
                                reduce_errors_at_target.push_checked(
                                    ParseErrorBranch::reduce_action(state, source, userdata),
                                )?;
                                continue;
                            }
                        }
                    } else {
                        match self.run_buffered_token_step(
                            branch.node,
                            branch.userdata,
                            cp_input_index,
                            entry,
                        )? {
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
                    match self.run_panic_recovery_branch(
                        branch,
                        cp_input_index,
                        target,
                        reduce_errors_at_target,
                    )? {
                        Ok(next) => {
                            if cp_input_index == self.next_input_index {
                                return Ok(Some(next));
                            }
                            Some(next)
                        }
                        Err(err_opt) => {
                            if let Some(err) = err_opt {
                                reduce_errors_at_target.push_checked(err)?;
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
                        reduce_errors_at_target,
                    )? {
                        StepOutcome::Shifted(error_branch) => {
                            match self.process_lookahead_after_error(
                                error_branch,
                                cp_input_index,
                                target,
                                reduce_errors_at_target,
                            )? {
                                Ok(next) => {
                                    if cp_input_index == self.next_input_index {
                                        return Ok(Some(next));
                                    }
                                    Some(next)
                                }
                                Err(err_opt) => {
                                    if let Some(err) = err_opt {
                                        reduce_errors_at_target.push_checked(err)?;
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
                                reduce_errors_at_target.push_checked(
                                    ParseErrorBranch::reduce_action(state, source, userdata),
                                )?;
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
                )? {
                    return Ok(Some(done));
                }
            }
        }

        Ok(None)
    }

    // Recovery has already had its chance. Move branch data into the
    // diagnostic without cloning it or creating replay checkpoints.
    #[cold]
    fn finish_failed_branches(
        &mut self,
        branches: Vec<ActiveBranch<Data::UserData>, Data::Allocator>,
        errors: &mut Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> AllocResult<()> {
        debug_assert!(self.checkpoints.is_empty());
        for branch in branches {
            errors.push_checked(ParseErrorBranch::no_action(
                self.pool.state(branch.node),
                branch.userdata,
            ))?;
        }
        self.active = None;
        self.input_buffer.clear();
        self.buffer_start_index = self.next_input_index;
        self.pool.clear();
        Ok(())
    }

    /// Parse the input through EOF and return the first successful `(start_value, userdata)`.
    ///
    /// Pass a token iterator, a `&[u8]` for `u8` tokens, or a `&str` for either
    /// `char` or `u8`. A string supplies Unicode scalar values to a `char` parser
    /// and UTF-8 bytes to a `u8` parser. Error indices count tokens in those units.
    /// Deterministic parsers can scan contiguous runs of repeated terminals,
    /// including collected values and simple separator lists. They can also match
    /// literal chains, batch repeated reductions and skip ignored right-recursive
    /// runs when the following token proves the reductions. For `char`, scanning
    /// across UTF-8 is possible when the run accepts every non-ASCII scalar.
    /// Other character classes resume normal parsing at the first non-ASCII byte.
    ///
    /// Each token gets its default location. If you already supplied a prefix with
    /// [Self::feed] or [Self::feed_many], pass only the remaining tokens.
    /// Both success and failure end the parse. Call [Self::reset] before reusing
    /// this context. Use [Self::parse_all] to explore alternatives or
    /// [Self::parse_with_locations] to supply source locations.
    /// See [Self::feed_location] for action semantics.
    ///
    /// # Errors
    ///
    /// [`Failure::Syntax`] carries the available diagnostics if no branch
    /// succeeds. The iterator may advance past a failing token, so use
    /// [`ParseError::input_index`] to locate it.
    ///
    /// [`Failure::Allocation`] ends the search immediately, even during error
    /// recovery or while constructing diagnostics. This can happen with `Global`
    /// and custom allocators. See [`AllocationError`](crate::parser::AllocationError).
    pub fn parse<K, I: FeedInput<P::Term, K>>(
        &mut self,
        input: I,
    ) -> Result<
        (Start::StartType, Data::UserData),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data::Location: Default,
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.feed_many(input)?;
        self.accept()
    }

    /// Parse through EOF and iterate over successful results in depth-first order.
    ///
    /// Reads the input and finds the same first result or error as [Self::parse]
    /// before returning. The iterator owns the remaining search, so you can reset
    /// the context immediately. Dropping the iterator skips unvisited alternatives.
    /// See [Self::accept_all] for details on duplicate results and `%merge`.
    ///
    /// # Errors
    ///
    /// Check the outer `Result` for [`Failure::Syntax`] or [`Failure::Allocation`]
    /// while finding the first result. Each item is also a `Result`. If
    /// backtracking runs out of storage, the iterator yields one
    /// `Err(AllocationError)` and then `None`. Results already yielded and
    /// a context reused via [`Self::reset`] are unaffected.
    pub fn parse_all<K, I: FeedInput<P::Term, K>>(
        &mut self,
        input: I,
    ) -> Result<
        impl Iterator<Item = AllocResult<(Start::StartType, Data::UserData)>>
        + use<P, Data, Start, StateIndex, K, I, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data::Location: Default,
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.feed_many(input)?;
        self.accept_all()
    }

    /// Like [Self::parse], with a `(token, location)` pair for each token.
    /// To set the EOF location explicitly, use [Self::feed_many_with_locations]
    /// followed by [Self::accept_location].
    pub fn parse_with_locations(
        &mut self,
        input: impl IntoIterator<Item = (P::Term, Data::Location)>,
    ) -> Result<
        (Start::StartType, Data::UserData),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.feed_many_with_locations(input)?;
        self.accept()
    }

    /// Like [Self::parse_all], with a `(token, location)` pair for each token.
    /// To set the EOF location explicitly, use [Self::feed_many_with_locations]
    /// followed by [Self::accept_all_location].
    pub fn parse_all_with_locations<I>(
        &mut self,
        input: I,
    ) -> Result<
        impl Iterator<Item = AllocResult<(Start::StartType, Data::UserData)>>
        + use<P, Data, Start, StateIndex, I, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        I: IntoIterator<Item = (P::Term, Data::Location)>,
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.feed_many_with_locations(input)?;
        self.accept_all()
    }

    // Batch entry and EOF consume ordinary values. Reconstruct only the
    // surviving prefix, once per transition out of incremental mode.
    #[inline(always)]
    fn restore_columns(&mut self) -> AllocResult<()> {
        Ok(if let Some(mut columns) = self.columns.take_columns() {
            let top = self.pool.node_mut(self.active.as_ref().unwrap().node);
            columns.restore(&top.state_stack, &mut top.data_stack)?;
        })
    }

    /// Feed a terminal with its default location. A returned error ends the parse.
    /// See [Self::feed_location] for the action and error semantics.
    #[inline(always)]
    pub fn feed(
        &mut self,
        term: Data::Term,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
        Data::Location: Default,
    {
        self.feed_location(term, Default::default())
    }

    /// Feed one terminal and consume the context on any returned error.
    ///
    /// For conflict-free grammars without error recovery or merges, a forced
    /// reduction can run before the parser knows that this token can shift.
    /// A syntax error may therefore include updated user data, and an action
    /// error can precede a syntax error. External side effects are not undone.
    /// Recovery validates the lookahead before running actions. Only a
    /// returned error terminates the parse. Use [Self::can_feed] for
    /// speculative syntax checks without running semantic actions.
    ///
    /// Parsing may skip impossible branches, including their actions and
    /// external effects. Surviving branches must not depend on those effects.
    /// With batch input, extra lookahead can change which failures are reported.
    /// The relative drop order of semantic values is unspecified.
    #[inline(always)]
    pub fn feed_location(
        &mut self,
        term: P::Term,
        location: Data::Location,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let result = self.feed_location_inner(term, location);
        if matches!(result, Err(Failure::Allocation(_))) {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn feed_location_inner(
        &mut self,
        term: P::Term,
        location: Data::Location,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        #[cfg(not(feature = "tree"))]
        if Store::ENABLED
            && Data::TYPED_STACK
            && core::mem::size_of::<Data>() > 64
            && !P::HAS_CONFLICTS
            && !Data::HAS_MERGES
            && !P::ERROR_USED
            && Data::ELIDE_NOOP_LOCATION_STACK
        {
            if let Some(ref direct) = P::DIRECT {
                let Some(branch) = self.active.as_ref() else {
                    return Err(Failure::Syntax(
                        self.invalid_context_error(TerminalSymbol::Terminal(term), location),
                    ));
                };
                // Move just the box handle. Errors discard it together
                // with the rejected branch. The first call may follow
                // an ordinary batch, so import its entire live prefix.
                let class = P::TermClass::from_term(&term).to_usize();
                if let Some(columns) = self.columns.columns_mut() {
                    let top = self.pool.node_mut(branch.node);
                    let state = top.state_stack.last().unwrap().into_usize();
                    let action = direct.actions[state * direct.width + class];
                    if action >> 16 == 1 {
                        top.state_stack
                            .push_checked(StateIndex::from_usize_unchecked(
                                (action & 0x7fff) as usize,
                            ))?;
                        columns.shift(term, action & 0x8000 != 0, self.allocator)?;
                        top.sub_offset = 0;
                        self.next_input_index += 1;
                        self.buffer_start_index = self.next_input_index;
                        return Ok(());
                    }
                }
                let mut columns = if let Some(saved) = self.columns.take_columns() {
                    saved
                } else {
                    let top = self.pool.node_mut(branch.node);
                    // Reserve states without growing the much wider enum
                    // stack. The live payloads will stay in their columns.
                    top.state_stack
                        .try_reserve(32usize.saturating_sub(top.state_stack.len()))?;
                    let mut storage = crate::parser::allocation::try_box_in(
                        Store::empty_columns(self.allocator),
                        self.allocator,
                    )?;
                    storage.reserve_tags()?;
                    top.data_stack.reverse();
                    while let Some(value) = top.data_stack.pop() {
                        storage.store(value)?;
                    }
                    storage
                };
                self.drive_direct::<true, true, Store::Columns>(
                    core::iter::once((term, location, class)),
                    direct,
                    &mut *columns,
                )?;
                self.columns.keep_columns(columns);
                return Ok(());
            }
        }
        // A one-token compiled feed cannot scan past a mismatch or
        // switch payload representations. Commit its progress in place
        // and let the planner resume only the unconsumed token.
        #[cfg(not(feature = "tree"))]
        if !P::HAS_CONFLICTS
            && !P::ERROR_USED
            && !Data::HAS_MERGES
            && Data::COMPILED_BATCH
            && Data::ELIDE_NOOP_LOCATION_STACK
        {
            if let Some(ref direct) = P::DIRECT {
                return match self.compiled_prefix(
                    term,
                    location,
                    &mut core::iter::empty(),
                    direct,
                )? {
                    Some((term, location)) => self.feed_planned(term, location),
                    None => Ok(()),
                };
            }
        }
        self.feed_batch::<true>(core::iter::once((term, location)))
    }

    /// Feed a chunk without EOF. More chunks may follow.
    ///
    /// Accepts the same input as [Self::parse], including token iterators,
    /// byte slices and strings. Each token gets its default location.
    /// The same repetition optimizations apply within each chunk.
    /// Iterator inputs retain their normal consumption order.
    ///
    /// The iterator may advance past a reported error. Use the error index
    /// to identify the failing token. An error ends this parse.
    #[inline(always)]
    pub fn feed_many<K, I: FeedInput<P::Term, K>>(
        &mut self,
        input: I,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data::Location: Default,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let result = self.feed_many_inner(input);
        if matches!(result, Err(Failure::Allocation(_))) {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn feed_many_inner<K, I: FeedInput<P::Term, K>>(
        &mut self,
        input: I,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data::Location: Default,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        self.restore_columns()?;
        let tokens = input.into_tokens();
        // Only the exclusive direct driver can skip shifts. Replay, recovery
        // and tree construction need the individual tokens.
        #[cfg(not(feature = "tree"))]
        if I::CONTIGUOUS
            && Data::HAS_BYTE_RUNS
            && Data::ELIDE_NOOP_LOCATION_STACK
            && !P::HAS_CONFLICTS
            && !P::ERROR_USED
            && !Data::HAS_MERGES
            && self.active.is_some()
        {
            if let Some(direct) = P::DIRECT {
                return self.feed_direct::<false>(
                    crate::parser::input::Classified {
                        iter: tokens,
                        classify: |term| {
                            let class = P::TermClass::from_term(&term).to_usize();
                            (term, Default::default(), class)
                        },
                        skip: I::take_run,
                        probe: I::skip_prefix,
                    },
                    &direct,
                );
            }
        }
        self.feed_batch::<false>(tokens.map(|term| (term, Default::default())))
    }

    /// Feed a chunk without EOF. More chunks may follow.
    /// Items are (token, location) pairs.
    /// The iterator may advance past a reported error. Use the error index
    /// to identify the failing token. An error ends this parse.
    #[inline(always)]
    pub fn feed_many_with_locations(
        &mut self,
        input: impl IntoIterator<Item = (P::Term, Data::Location)>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let result = self.feed_many_with_locations_inner(input);
        if matches!(result, Err(Failure::Allocation(_))) {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn feed_many_with_locations_inner(
        &mut self,
        input: impl IntoIterator<Item = (P::Term, Data::Location)>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        self.restore_columns()?;
        self.feed_batch::<false>(input)
    }

    #[inline(always)]
    fn feed_batch<const SINGLE: bool>(
        &mut self,
        input: impl IntoIterator<Item = (P::Term, Data::Location)>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        if !SINGLE && P::HAS_CONFLICTS && !P::ERROR_USED {
            // A chunk boundary supplies no evidence about the next token.
            // Classify each input once and retain the original location for replay.
            let mut tokens = input
                .into_iter()
                .map(|(term, location)| {
                    let class = P::TermClass::from_term(&term);
                    (term, location, class)
                })
                .fuse();
            // viable() examines at most eight tokens including the current lookahead.
            let mut ahead = ArrayVec::<_, 7>::new();
            let mut current = tokens.next();
            while let Some((term, location, class)) = current {
                current = if ahead.is_empty() {
                    tokens.next()
                } else {
                    Some(ahead.remove(0))
                };
                let mut more = |index: usize| {
                    while ahead.len() <= index {
                        if ahead.is_full() {
                            return None;
                        }
                        ahead.push(tokens.next()?);
                    }
                    Some(ahead[index].2)
                };
                let following = current.as_ref().map(|item| Preview {
                    first: item.2,
                    more: &mut more,
                });
                self.feed_classified(term, location, class, following)?;
            }
            return Ok(());
        }
        if P::HAS_CONFLICTS || P::ERROR_USED || Data::HAS_MERGES {
            let mut input = input.into_iter();
            while let Some((term, location)) = input.next() {
                #[cfg(not(feature = "tree"))]
                let result = match P::DIRECT {
                    Some(ref direct) if !P::HAS_CONFLICTS && !Data::HAS_MERGES => {
                        let (term, location) =
                            if Data::COMPILED_BATCH && Data::ELIDE_NOOP_LOCATION_STACK {
                                let Some(item) =
                                    self.compiled_prefix(term, location, &mut input, direct)?
                                else {
                                    break;
                                };
                                item
                            } else {
                                (term, location)
                            };
                        self.feed_recoverable(term, location, direct)
                    }
                    _ => self.feed_planned(term, location),
                };
                #[cfg(feature = "tree")]
                let result = self.feed_planned(term, location);
                if let Err(error) = result {
                    self.active = None;
                    self.checkpoints.clear();
                    self.input_buffer.clear();
                    self.pool.clear();
                    return Err(error);
                }
            }
            return Ok(());
        }

        let Some(branch) = self.active.as_mut() else {
            return match input.into_iter().next() {
                Some((term, location)) => Err(Failure::Syntax(
                    self.invalid_context_error(TerminalSymbol::Terminal(term), location),
                )),
                None => Ok(()),
            };
        };
        #[cfg(not(feature = "tree"))]
        if let Some(direct) = P::DIRECT {
            let classified = input.into_iter().map(|(term, location)| {
                let class = P::TermClass::from_term(&term).to_usize();
                (term, location, class)
            });
            return self.feed_direct::<SINGLE>(classified, &direct);
        }
        // No checkpoint can refer to this stack. Keep the current LR state
        // in the loop, including after folds that elide a physical push.
        let top = self.pool.node_mut(branch.node);
        debug_assert!(top.is_exclusive() && top.parent.is_none());
        let mut state = top.state_stack.last().unwrap().into_usize();
        let mut index = self.next_input_index;
        for (term, location) in input {
            let class = P::TermClass::from_term(&term);
            let term = TerminalSymbol::Terminal(term);
            let mut previous = None;
            loop {
                debug_assert_eq!(state, top.state_stack.last().unwrap().into_usize());
                let rule = match Self::eager_action(self.tables, state, top.sub_offset, class) {
                    Some(DirectAction::Reduce(rule)) => rule,
                    Some(DirectAction::Shift(shift, offset, fold)) => {
                        top.shift_terminal::<P>(
                            self.tables,
                            fold,
                            shift,
                            offset,
                            Some(term),
                            location,
                        )?;
                        // A discarded repetition stays in the same state. Avoid
                        // making the next lookup depend on the loaded target.
                        if !P::HAS_TERMINAL_FOLDS
                            || !matches!(fold, FoldAction::AppendEmptyLoop { pop_extra: 0, .. })
                        {
                            state = shift.state.into_usize();
                        }
                        index += 1;
                        break;
                    }
                    None => {
                        self.next_input_index = index;
                        return Err(Failure::Syntax(
                            self.eager_error(term, location, state, None)?,
                        ));
                    }
                };
                let info = self.tables.rule(rule);
                let depth = top.state_stack.len() - info.len;
                // The virtual start remains below every terminal reduction.
                let base = top.state_stack[depth - 1].into_usize();
                let goto = self
                    .tables
                    .shift_goto_nonterm(base, info.lhs)
                    .expect("missing goto after reduction");
                state = goto.state.into_usize();
                if Data::HAS_LIST_FOLDS {
                    if let Some(item) = previous.replace(goto) {
                        let fold = Data::planned_list_fold(rule);
                        if fold != FoldAction::None
                            && top.try_fold_list::<P>(self.tables, item, goto, fold)?
                        {
                            continue;
                        }
                    }
                }
                let reduced_location = if Data::ELIDE_NOOP_LOCATION_STACK {
                    Data::Location::new(core::iter::empty(), 0)
                } else {
                    Data::Location::new(top.location_stack.iter().rev(), info.len)
                };
                top.state_stack.truncate(depth);
                if let Err(source) = Self::apply_reduction(
                    top,
                    rule,
                    goto,
                    &term,
                    &mut branch.userdata,
                    reduced_location,
                    #[cfg(feature = "tree")]
                    (info.lhs, info.len),
                )
                .separate()?
                {
                    self.next_input_index = index;
                    return Err(Failure::Syntax(self.eager_error(
                        term,
                        location,
                        base,
                        Some(source),
                    )?));
                }
            }
        }
        self.next_input_index = index;
        self.buffer_start_index = index;
        Ok(())
    }

    // Recovery must start from the stack as it was before this lookahead.
    // Nonempty reductions consume the preceding goto immediately, so validation
    // needs just a cursor into the real stack and one pending state. Leave
    // epsilon, complicated error shifts and failed validation to the planner.
    #[cfg(not(feature = "tree"))]
    #[inline(always)]
    fn feed_recoverable(
        &mut self,
        term: P::Term,
        location: Data::Location,
        direct: &crate::parser::table::DirectTables,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let Some(branch) = self.active.as_mut() else {
            return Err(Failure::Syntax(
                self.invalid_context_error(TerminalSymbol::Terminal(term), location),
            ));
        };
        let top = self.pool.node_mut(branch.node);
        debug_assert!(top.parent.is_none() && top.is_exclusive());
        let terminal = P::TermClass::from_term(&term);
        let class = terminal.to_usize();
        let mut state = top.state_stack.last().unwrap().into_usize();
        let mut depth = top.state_stack.len();
        let first = direct.actions[state * direct.width + class];
        let mut action = first;
        while action & (1 << 31) != 0 {
            let len = (action >> 22 & 0x1ff) as usize;
            if len == 0 {
                return self.feed_with_plan(term, terminal, location, None, None);
            }
            depth -= len - 1;
            let base = top.state_stack[depth - 2].into_usize();
            let lhs = (action >> 12 & 0x3ff) as usize;
            state = (direct.gotos[base * direct.goto_width + lhs] & 0x7fff) as usize;
            action = direct.actions[state * direct.width + class];
        }
        let offset = if first == 0 { top.sub_offset } else { 0 };
        if action != 0
            || (P::HAS_CHAINS
                && self
                    .tables
                    .chain_step(state, offset as usize)
                    .is_some_and(|step| step.expected.to_usize() == class))
        {
            return self.feed_direct::<true>(core::iter::once((term, location, class)), direct);
        }

        if Data::ELIDE_NOOP_LOCATION_STACK {
            let error = direct.actions[top.state_stack.last().unwrap().into_usize() * direct.width
                + P::TermClass::ERROR.to_usize()];
            if error >> 31 != 0 {
                if let Some(result) = Self::local_path(
                    direct,
                    top,
                    &mut branch.userdata,
                    P::TermClass::ERROR,
                    &TerminalSymbol::Error,
                    self.tables,
                    None,
                    Some(class),
                )? {
                    match result {
                        Ok(shift) => {
                            top.data_stack.push_checked(Data::new_empty())?;
                            top.state_stack.push_checked(shift.state)?;
                            top.sub_offset = 0;
                            self.next_input_index += 1;
                            self.buffer_start_index = self.next_input_index;
                            return Ok(());
                        }
                        Err(err) => {
                            return Err(Failure::Syntax(self.eager_error(
                                TerminalSymbol::Terminal(term),
                                location,
                                err.state,
                                Some(err.source),
                            )?));
                        }
                    }
                }
            }
        }
        // Common panic-mode case: the nearest viable prefix shifts error
        // without reductions, then discards the lookahead. Do not bypass a
        // possible reduction on either error or the replayed token.
        if Data::ELIDE_NOOP_LOCATION_STACK {
            for i in (0..top.state_stack.len()).rev() {
                let base = top.state_stack[i].into_usize();
                let error = direct.actions[base * direct.width + P::TermClass::ERROR.to_usize()];
                if error == 0 {
                    continue;
                }
                let target = (error & 0x7fff) as usize;
                if error >> 16 != 1
                    || direct.actions[target * direct.width + class] != 0
                    || (P::HAS_CHAINS && self.tables.is_chain_state(target))
                {
                    break;
                }
                // Match the ordinary recovery snapshot even when Clone
                // or Drop on the user data has observable side effects.
                let _snapshot = branch.userdata.clone();
                top.state_stack.truncate(i + 1);
                top.data_stack.truncate(i + 1);
                top.sub_offset = 0;
                top.data_stack.push_checked(Data::new_empty())?;
                top.state_stack
                    .push_checked(StateIndex::from_usize_unchecked(target))?;
                drop((term, location));
                self.next_input_index += 1;
                self.buffer_start_index = self.next_input_index;
                return Ok(());
            }
        }
        self.feed_with_plan(term, terminal, location, None, None)
    }

    // With recovery the caller already proved that this token can shift.
    // Commit each transition directly to the active stacks.
    #[cfg(not(feature = "tree"))]
    #[inline(always)]
    fn feed_direct<const SINGLE: bool>(
        &mut self,
        input: impl crate::parser::input::BatchInput<Item = (P::Term, Data::Location, usize)>,
        direct: &crate::parser::table::DirectTables,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        // A single feed reaches this fallback only when it cannot keep
        // typed columns between calls. Avoid initializing them here.
        if SINGLE {
            self.drive_direct::<true, false, Vec<Data, Data::Allocator>>(
                input,
                direct,
                Vec::new_in(self.allocator),
            )
        } else {
            self.drive_direct::<false, false, _>(input, direct, Data::payloads(self.allocator))
        }
    }

    #[cfg(not(feature = "tree"))]
    #[inline(always)]
    fn drive_direct<const SINGLE: bool, const STREAM: bool, S: PayloadStack<Data>>(
        &mut self,
        input: impl crate::parser::input::BatchInput<Item = (P::Term, Data::Location, usize)>,
        direct: &crate::parser::table::DirectTables,
        mut storage: impl core::borrow::BorrowMut<S>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        // Own scratch columns in a batch, borrow the existing ones for
        // an incremental feed. The latter can contain large inline arrays.
        let slots = storage.borrow_mut();
        let branch = self.active.as_mut().unwrap();
        let top = self.pool.node_mut(branch.node);
        debug_assert!(top.is_exclusive() && top.parent.is_none());
        let states = &mut top.state_stack;
        let values = &mut top.data_stack;
        let locations = &mut top.location_stack;
        // Single-token feeds can already own live columns. Only a
        // standalone long batch needs to convert the ordinary stack.
        let split = STREAM
            || !SINGLE
                && Data::TYPED_STACK
                && core::mem::size_of::<Data>() > 64
                && input.size_hint().0 >= 32;
        if split && !STREAM {
            states.try_reserve(32usize.saturating_sub(states.len()))?;
            slots.reserve_tags()?;
            values.reverse();
            while let Some(value) = values.pop() {
                slots.store(value)?;
            }
        }
        // A long batch commonly grows both stacks several times during
        // the first expression. Bound the initial allocation even for
        // arbitrarily long input or unusually large user-defined values.
        const INITIAL_DEPTH: usize = 32;
        if !split
            && core::mem::size_of::<Data>() >= 32
            && core::mem::size_of::<Data>() <= 128
            && values.capacity() < INITIAL_DEPTH
            && input.size_hint().0 >= INITIAL_DEPTH
        {
            states.try_reserve(INITIAL_DEPTH.saturating_sub(states.len()))?;
            values.try_reserve(INITIAL_DEPTH - values.len())?;
        }
        let mut state = states.last().unwrap().into_usize();
        let mut index = self.next_input_index;
        let mut offset = top.sub_offset;
        let mut input = input;
        while let Some((token, location, class)) = input.next() {
            let term = TerminalSymbol::Terminal(token);
            // The generated enum driver can resume a partial terminal chain.
            // The typed expression driver enters only at a full LR state.
            let compiled = Data::COMPILED_BATCH && !split;
            let runs = !STREAM && slots.has_runs() && split && offset == 0;
            let (term, location, class) = if (compiled || runs) && Data::ELIDE_NOOP_LOCATION_STACK {
                let mut look = Some((term, location, class));
                let cursor = crate::parser::semantic_value::BinaryRun::<Data, _, _> {
                    states,
                    tables: direct,
                    user: &mut branch.userdata,
                    input: &mut input,
                    consumed: &mut index,
                    look: &mut look,
                };
                let result = if compiled {
                    let result =
                        Data::compiled_batch(cursor, values, locations, &mut offset).separate()?;
                    top.sub_offset = offset;
                    result
                } else {
                    let result = slots.run(cursor).separate()?;
                    // The typed driver only admits two-step chains. As in
                    // payload restoration, a repeated chain state means
                    // the first step has shifted, even at a chunk boundary.
                    if P::HAS_CHAINS
                        && states.len() >= 2
                        && states[states.len() - 2].into_usize()
                            == states.last().unwrap().into_usize()
                        && self
                            .tables
                            .is_chain_state(states.last().unwrap().into_usize())
                    {
                        offset = 1;
                        top.sub_offset = offset;
                    }
                    result
                };
                if let Err((base, source)) = result {
                    let (term, location, _) = look.unwrap();
                    self.next_input_index = index;
                    return Err(Failure::Syntax(self.eager_error(
                        term,
                        location,
                        base,
                        Some(source),
                    )?));
                }
                state = states.last().unwrap().into_usize();
                let Some(current) = look else { break };
                current
            } else {
                (term, location, class)
            };
            // Only specialized parsers carry a prefetched next action.
            // Keep the ordinary loop independent of the optional tables.
            let fused = !P::BATCH_ACTIONS.is_empty();
            let mut next = if fused {
                P::BATCH_ACTIONS[state * direct.width + class]
            } else {
                0
            };
            // Keep the logical height separate until a goto survives. A
            // nonempty following reduction pops the pending state without
            // reading it. Epsilon, errors and shifts require a real slot.
            let mut height = states.len();
            loop {
                let action = if fused {
                    next
                } else {
                    direct.actions[state * direct.width + class]
                };
                debug_assert_eq!(
                    action,
                    if fused {
                        P::BATCH_ACTIONS[state * direct.width + class]
                    } else {
                        direct.actions[state * direct.width + class]
                    }
                );
                if action & (1 << 31) != 0 {
                    let rule = (action & 0xfff) as usize;
                    let len = (action >> 22 & 0x1ff) as usize;
                    let lhs = (action >> 12 & 0x3ff) as usize;
                    // The virtual start is always below the RHS. A viable
                    // reduction therefore has a goto, even for epsilon.
                    let depth = height - len;
                    let base = states[depth - 1].into_usize();
                    let goto = if fused {
                        let row = if P::XOR_CONTINUATIONS {
                            lhs ^ base
                        } else {
                            lhs + base
                        };
                        let pair = P::CONTINUATIONS[row * direct.width + class];
                        next = (pair >> 16) as u32;
                        debug_assert_eq!(
                            pair as u16,
                            direct.gotos[base * direct.goto_width
                                + ((direct.actions[state * direct.width + class] >> 12 & 0x3ff)
                                    as usize)]
                        );
                        pair as u16
                    } else {
                        direct.gotos[base * direct.goto_width + lhs]
                    };
                    let mut reduced = if Data::ELIDE_NOOP_LOCATION_STACK {
                        Data::Location::new(core::iter::empty(), 0)
                    } else {
                        Data::Location::new(locations.iter().rev(), len)
                    };
                    let result = if split {
                        slots
                            .reduce(
                                locations,
                                goto & 0x8000 != 0,
                                rule,
                                &term,
                                &mut branch.userdata,
                                &mut reduced,
                            )
                            .separate()?
                    } else {
                        Data::reduce_action(
                            values,
                            locations,
                            goto & 0x8000 != 0,
                            rule,
                            &term,
                            &mut branch.userdata,
                            &mut reduced,
                        )
                        .separate()?
                    };
                    if let Err(source) = result {
                        self.next_input_index = index;
                        return Err(Failure::Syntax(self.eager_error(
                            term,
                            location,
                            base,
                            Some(source),
                        )?));
                    }
                    if !Data::ELIDE_NOOP_LOCATION_STACK {
                        locations.push_checked(reduced)?;
                    }
                    state = (goto & 0x7fff) as usize;
                    height = depth + 1;
                    // The high bit marks a reduction and bits 22..31
                    // hold its length. Only a nonempty RHS hides this goto.
                    if fused && next > ((1_u32 << 31) | ((1 << 22) - 1)) {
                        offset = 0;
                        continue;
                    }
                    let target = StateIndex::from_usize_unchecked(state);
                    // Reuse the first RHS slot without shrinking and
                    // re-growing the state stack. Only epsilon needs space.
                    let grow = if fused {
                        depth == states.len()
                    } else {
                        len == 0
                    };
                    if grow {
                        states.push_checked(target)?;
                    } else {
                        states[depth] = target;
                        states.truncate(depth + 1);
                    }
                    offset = 0;
                    continue;
                }
                let (target, fold) = if action == 0 {
                    // Compressed states keep the next expected terminal
                    // in the chain, outside the action matrix.
                    let step = if P::HAS_CHAINS {
                        self.tables
                            .chain_step(state, offset as usize)
                            .filter(|s| s.expected.to_usize() == class)
                    } else {
                        None
                    };
                    let Some(step) = step else {
                        self.next_input_index = index;
                        return Err(Failure::Syntax(
                            self.eager_error(term, location, state, None)?,
                        ));
                    };
                    offset = step.next_offset;
                    (step.target, FoldAction::None)
                } else {
                    offset = 0;
                    let fold = if P::HAS_TERMINAL_FOLDS && action >> 16 > 1 {
                        FoldAction::from_packed(direct.folds[(action >> 16) as usize - 1])
                    } else {
                        FoldAction::None
                    };
                    (
                        ShiftTarget::new(
                            StateIndex::from_usize_unchecked((action & 0x7fff) as usize),
                            action & 0x8000 != 0,
                        ),
                        fold,
                    )
                };
                if P::HAS_TERMINAL_FOLDS
                    && matches!(fold, FoldAction::AppendEmptyLoop { pop_extra: 0, .. })
                {
                    if !Data::ELIDE_NOOP_LOCATION_STACK {
                        let old = locations.last_mut().unwrap();
                        *old = Data::Location::new([&location, &*old].into_iter(), 2);
                    } else if Data::HAS_BYTE_RUNS {
                        index += Data::skip_ignored(state, &mut input);
                    }
                    break;
                }
                state = target.state.into_usize();
                if !Data::ELIDE_NOOP_LOCATION_STACK {
                    locations.push_checked(location)?;
                }
                let TerminalSymbol::Terminal(t) = term else {
                    unreachable!()
                };
                if split {
                    slots.shift(t, target.push, self.allocator)?;
                } else {
                    values.push_checked(if target.push {
                        Data::new_terminal(t, self.allocator)?
                    } else {
                        Data::new_empty()
                    })?;
                }
                if P::HAS_TERMINAL_FOLDS && fold != FoldAction::None {
                    if split {
                        slots.load_rhs(
                            values,
                            self.tables.rule(fold.rule().unwrap() as usize).len,
                        )?;
                    }
                    crate::parser::fold::apply::<P, Data>(
                        states,
                        values,
                        locations,
                        self.tables,
                        target,
                        fold,
                    )?;
                    if split {
                        slots.store(values.pop().unwrap())?;
                    } else if Data::HAS_BYTE_RUNS && Data::ELIDE_NOOP_LOCATION_STACK {
                        match fold {
                            FoldAction::InitEmpty { .. } => {
                                index += Data::skip_ignored(state, &mut input)
                            }
                            FoldAction::AppendLoop { rule, .. } => {
                                index += Data::append_run(state, rule as usize, values, &mut input)?
                            }
                            _ => {}
                        }
                    }
                } else {
                    states.push_checked(target.state)?;
                }
                break;
            }
            index += 1;
            top.sub_offset = offset;
        }
        if split && !STREAM {
            slots.restore(states, values)?;
        }
        self.next_input_index = index;
        self.buffer_start_index = index;
        Ok(())
    }

    #[inline(always)]
    fn eager_action(
        tables: &P::Tables,
        state: usize,
        offset: u16,
        class: P::TermClass,
    ) -> Option<DirectAction<StateIndex>> {
        if let Some(rule) = P::default_reduction(state, class) {
            return Some(DirectAction::Reduce(rule));
        }
        match tables.term_action(state, class) {
            Some(TermActionRef::Reduce(rules)) => Some(DirectAction::Reduce(
                rules.to_iter().next().unwrap().into_usize(),
            )),
            Some(action) => action
                .shift_with_fold()
                .map(|(shift, fold)| DirectAction::Shift(shift, 0, fold)),
            None if P::HAS_CHAINS => {
                let step = tables.chain_step(state, offset as usize)?;
                (step.expected.to_usize() == class.to_usize()).then_some(DirectAction::Shift(
                    step.target,
                    step.next_offset,
                    FoldAction::None,
                ))
            }
            None => None,
        }
    }

    #[cold]
    fn eager_error(
        &mut self,
        term: TerminalSymbol<P::Term>,
        location: Data::Location,
        state: usize,
        source: Option<Data::ReduceActionError>,
    ) -> AllocResult<
        ParseError<
            Data::Term,
            Data::Location,
            Data::ReduceActionError,
            Data::UserData,
            Data::Allocator,
        >,
    > {
        let branch = self.active.take().unwrap();
        self.pool.clear();
        let failure = match source {
            Some(source) => ParseErrorBranch::reduce_action(state, source, branch.userdata),
            None => ParseErrorBranch::no_action(state, branch.userdata),
        };
        Ok(ParseError {
            term,
            location,
            branch_errors: singleton(failure, self.allocator)?,
            input_index: self.next_input_index,
            invalid_context: false,
        })
    }

    #[inline]
    fn feed_planned(
        &mut self,
        term: P::Term,
        location: Data::Location,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        if self.active.is_none() {
            return Err(Failure::Syntax(
                self.invalid_context_error(TerminalSymbol::Terminal(term), location),
            ));
        }
        let class = P::TermClass::from_term(&term);
        self.feed_classified(term, location, class, None)
    }

    // Walk a bounded, forced terminal suffix before running actions or
    // cloning the branch. Before a merge, it is also worth following
    // reductions whose entire stack effect is known from this suffix.
    // A fold, nested conflict or chunk boundary is inconclusive.
    fn viable(
        tables: &P::Tables,
        following: &mut Preview<'_, P::TermClass>,
        target: ShiftTarget<StateIndex>,
        mut offset: u16,
    ) -> bool {
        let mut state = target.state.into_usize();
        let mut class = following.first;
        const LIMIT: usize = 8;
        let mut prefix = ArrayVec::<usize, LIMIT>::new();
        let mut consumed = 0;
        for depth in 0..LIMIT {
            match tables.term_action(state, class) {
                Some(TermActionRef::Reduce(rules)) if Data::HAS_MERGES => {
                    let mut rules = rules.to_iter();
                    if rules.len() != 1 {
                        return true;
                    }
                    let id = rules.next().unwrap().into_usize();
                    let info = tables.rule(id);
                    // The prefix contains the state before each symbol.
                    // Never cross the fork, or speculate past a merge
                    // whose other participants are not yet known.
                    if info.len > prefix.len()
                        || Data::is_merge_target(info.lhs)
                        || Data::planned_list_fold(id) != FoldAction::None
                    {
                        return true;
                    }
                    if info.len == 0 {
                        prefix.push(state);
                    } else {
                        prefix.truncate(prefix.len() - info.len + 1);
                    }
                    let base = *prefix.last().unwrap();
                    let Some(goto) = tables.shift_goto_nonterm(base, info.lhs) else {
                        return true;
                    };
                    state = goto.state.into_usize();
                    offset = 0;
                    continue;
                }
                Some(TermActionRef::Shift(shift)) => {
                    if Data::HAS_MERGES {
                        prefix.push(state);
                    }
                    state = shift.state.into_usize();
                    offset = 0;
                }
                Some(_) => return true,
                None => {
                    if !P::HAS_CHAINS {
                        return false;
                    }
                    let Some(step) = tables.chain_step(state, offset as usize) else {
                        return false;
                    };
                    if step.expected.to_usize() != class.to_usize() {
                        return false;
                    }
                    if Data::HAS_MERGES {
                        prefix.push(state);
                    }
                    offset = step.next_offset;
                    state = step.target.state.into_usize();
                }
            }
            if depth + 1 == LIMIT {
                break;
            }
            let Some(next) = (following.more)(consumed) else {
                break;
            };
            consumed += 1;
            class = next;
        }
        true
    }

    fn prune_conflict(
        &mut self,
        id: usize,
        mut following: Preview<'_, P::TermClass>,
    ) -> StepEntry<StateIndex> {
        let plans = &mut self.feed_plan_container;
        let mut viable = |target, offset| Self::viable(self.tables, &mut following, target, offset);
        let plan = plans.plans[id];
        let shift = plan
            .shift
            .filter(|&target| viable(target, plan.next_sub_offset));
        let mut first = None;
        let mut last: Option<usize> = None;
        let mut cursor = plan.first_reduction();
        while let Some(index) = cursor {
            let red = plans.reductions[index];
            cursor = red.next_sibling;
            let mut next = plans.plans[red.next_plan];
            // At a nested conflict, conservatively retain this alternative.
            while let Some(index) = next.first_reduction() {
                let step = plans.reductions[index];
                if next.shift.is_some() || step.next_sibling.is_some() {
                    break;
                }
                next = plans.plans[step.next_plan];
            }
            if next.first_reduction().is_none()
                && !viable(next.shift.unwrap(), next.next_sub_offset)
            {
                continue;
            }
            if let Some(previous) = last {
                plans.reductions[previous].next_sibling = Some(index);
            } else {
                first = Some(index);
            }
            last = Some(index);
        }
        // Relink only this conflict. Keep DFS order, including all viable
        // participants in a merge. When no path survives, the original plan
        // is intact and supplies the ordinary error and branch data.
        if let (Some(first), Some(last)) = (first, last) {
            if first == last && shift.is_none() {
                let red = plans.reductions[first];
                return StepEntry::Reduce {
                    rule_index: red.rule_index,
                    can_reuse_node: true,
                    next_plan: Some(red.next_plan),
                };
            }
            plans.plans[id].shift = shift;
            plans.plans[id].set_first_reduction(first);
            plans.reductions[last].next_sibling = None;
        } else if let Some(target) = shift {
            return StepEntry::ResumeShift(target, plan.next_sub_offset, plan.fold());
        }
        StepEntry::Planned(id)
    }

    #[inline(always)]
    fn feed_classified(
        &mut self,
        term: P::Term,
        location: Data::Location,
        class: P::TermClass,
        following: Option<Preview<'_, P::TermClass>>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let Some(active) = self.active.as_ref() else {
            return Err(Failure::Syntax(
                self.invalid_context_error(TerminalSymbol::Terminal(term), location),
            ));
        };
        #[cfg(not(feature = "tree"))]
        if P::HAS_CONFLICTS
            && !P::ERROR_USED
            && !Data::HAS_MERGES
            && Data::ELIDE_NOOP_LOCATION_STACK
        {
            if let Some(ref direct) = P::DIRECT {
                let node = active.node;
                let top = self.pool.node_mut(node);
                if top.is_exclusive() && !top.state_stack.is_empty() {
                    let state = top.state_stack.last().unwrap().into_usize();
                    let action = direct.actions[state * direct.width + class.to_usize()];
                    if action >> 16 == 1 {
                        let shift = ShiftTarget::new(
                            StateIndex::from_usize_unchecked((action & 0x7fff) as usize),
                            action & 0x8000 != 0,
                        );
                        self.commit_shift(
                            TerminalSymbol::Terminal(term),
                            class,
                            location,
                            shift,
                            0,
                            FoldAction::None,
                        )?;
                        return Ok(());
                    }
                    if P::HAS_CHAINS && action == 0 {
                        if let Some(step) = self.tables.chain_step(state, top.sub_offset as usize) {
                            if step.expected.to_usize() == class.to_usize() {
                                self.commit_shift(
                                    TerminalSymbol::Terminal(term),
                                    class,
                                    location,
                                    step.target,
                                    step.next_offset,
                                    FoldAction::None,
                                )?;
                                return Ok(());
                            }
                        }
                    }
                    let symbol = TerminalSymbol::Terminal(term);
                    let path = Self::local_path(
                        direct,
                        top,
                        &mut self.active.as_mut().unwrap().userdata,
                        class,
                        &symbol,
                        self.tables,
                        following.as_ref().map(|p| p.first),
                        None,
                    )?;
                    let mut following = following;
                    let path = if path.is_none() && action == 0 {
                        self.local_fork(state, class, &symbol, following.as_mut())?
                    } else {
                        path
                    };
                    if let Some(result) = path {
                        match result {
                            Ok(shift) => {
                                self.commit_shift(
                                    symbol,
                                    class,
                                    location,
                                    shift,
                                    0,
                                    FoldAction::None,
                                )?;
                                return Ok(());
                            }
                            Err(err) => {
                                if !self.checkpoints.is_empty() {
                                    let active = self.active.take().unwrap();
                                    self.pool.release_node_recursive(active.node);
                                    return self.finish_feed(
                                        StepOutcome::ReduceError {
                                            state: err.state,
                                            source: err.source,
                                            userdata: active.userdata,
                                        },
                                        Some(BufferedInput {
                                            term: symbol,
                                            class,
                                            location,
                                        }),
                                        true,
                                        Vec::new_in(self.allocator),
                                    );
                                }
                                return Err(Failure::Syntax(self.eager_error(
                                    symbol,
                                    location,
                                    err.state,
                                    Some(err.source),
                                )?));
                            }
                        }
                    }
                    let TerminalSymbol::Terminal(term) = symbol else {
                        unreachable!()
                    };
                    return self.feed_with_plan(term, class, location, None, following);
                }
            }
        }
        // A forced shift needs no speculative reductions. While a
        // checkpoint is live, retain the original token for replay and
        // clone only the payload that the current shift will keep.
        match super::plan::direct_action::<P, _>(&self.pool, self.tables, active.node, class) {
            Some(DirectAction::Reduce(rule)) => {
                return self.feed_with_plan(term, class, location, Some(rule), following);
            }
            None => (),
            Some(DirectAction::Shift(shift, offset, fold)) => {
                self.commit_shift(
                    TerminalSymbol::Terminal(term),
                    class,
                    location,
                    shift,
                    offset,
                    fold,
                )?;
                return Ok(());
            }
        }
        self.feed_with_plan(term, class, location, None, following)
    }

    #[inline(always)]
    fn commit_shift(
        &mut self,
        term: TerminalSymbol<P::Term>,
        class: P::TermClass,
        location: Data::Location,
        shift: ShiftTarget<StateIndex>,
        offset: u16,
        fold: FoldAction,
    ) -> AllocResult<()>
    where
        P::Term: Clone,
    {
        let node = self.active.as_ref().unwrap().node;
        let next = if P::HAS_CONFLICTS && !self.checkpoints.is_empty() {
            let input = BufferedInput {
                term,
                class,
                location,
            };
            let payload = (shift.push || cfg!(feature = "tree")).then(|| input.term.clone());
            let next = self.shift_node_for_terminal(
                node,
                fold,
                shift,
                offset,
                payload,
                input.location.clone(),
            )?;
            self.push_accepted_input_if_needed(input, self.next_input_index)?;
            next
        } else {
            self.buffer_start_index = self.next_input_index + 1;
            self.shift_node_for_terminal(node, fold, shift, offset, Some(term), location)?
        };
        self.active.as_mut().unwrap().node = next;
        self.next_input_index += 1;
        Ok(())
    }

    #[inline(never)]
    fn feed_with_plan(
        &mut self,
        term: P::Term,
        class: P::TermClass,
        location: Data::Location,
        first_rule: Option<usize>,
        following: Option<Preview<'_, P::TermClass>>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let active_branch = self.active.take().unwrap();
        let target_idx = self.next_input_index;
        let mut current_input = Some(BufferedInput {
            term: TerminalSymbol::Terminal(term),
            class,
            location,
        });

        let mut reduce_errors_at_target: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        > = Vec::new_in(self.allocator);
        let mut feedable_at_target = false;

        // 1. Try the active branch first.
        let first = self
            .prepare_step(
                active_branch,
                class,
                &Lookahead::Borrowed(&current_input.as_ref().unwrap().term),
                &mut feedable_at_target,
                first_rule,
            )
            .separate()?;
        let outcome = match first {
            Err(failure) => failure,
            Ok((mut branch, FeedPath::Shift(target, offset, fold)))
                if !P::HAS_CONFLICTS || self.checkpoints.is_empty() =>
            {
                let input = current_input.take().unwrap();
                branch.node = self.shift_node_for_terminal(
                    branch.node,
                    fold,
                    target,
                    offset,
                    Some(input.term),
                    input.location,
                )?;
                self.active = Some(branch);
                self.next_input_index += 1;
                self.buffer_start_index = self.next_input_index;
                return Ok(());
            }
            Ok(_) if !P::HAS_CONFLICTS => unreachable!("a conflict-free feed must end in a shift"),
            Ok((mut branch, path)) => {
                let entry = match path {
                    FeedPath::Shift(target, offset, fold) => {
                        StepEntry::ResumeShift(target, offset, fold)
                    }
                    FeedPath::Pair(first, second, left, right) => {
                        let pair = self.pair_entry(
                            branch.node,
                            branch.userdata,
                            target_idx,
                            first,
                            second,
                            left,
                            right,
                            following,
                        )?;
                        branch.userdata = pair.0;
                        pair.1
                    }
                    FeedPath::Fork(rule, shift, next) => {
                        let pair = self.compact_fork(
                            branch.node,
                            branch.userdata,
                            target_idx,
                            rule,
                            shift,
                            next,
                            following,
                        )?;
                        branch.userdata = pair.0;
                        pair.1
                    }
                    FeedPath::Plan(id) => following
                        .map_or(StepEntry::Planned(id), |next| self.prune_conflict(id, next)),
                };
                self.run_owned_terminal_step(
                    branch.node,
                    branch.userdata,
                    target_idx,
                    &mut current_input,
                    entry,
                    &mut feedable_at_target,
                    &mut reduce_errors_at_target,
                )?
            }
        };
        self.finish_feed(
            outcome,
            current_input,
            feedable_at_target,
            reduce_errors_at_target,
        )
    }

    // Keep the bookkeeping for buffered shifts, backtracking and errors
    // out of the common path that reduces and shifts on a single branch.
    #[inline(never)]
    fn finish_feed(
        &mut self,
        outcome: StepOutcome<Data::UserData, Data::ReduceActionError>,
        mut current_input: Option<BufferedInput<P::Term, P::TermClass, Data::Location>>,
        mut feedable_at_target: bool,
        mut reduce_errors_at_target: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        >,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let target_idx = self.next_input_index;
        let mut no_action_at_target = Vec::new_in(self.allocator);
        match outcome {
            StepOutcome::Shifted(next_active) => {
                if let Some(input) = current_input {
                    self.push_accepted_input_if_needed(input, target_idx)?;
                }
                self.next_input_index += 1;
                self.trim_input_buffer();
                self.active = Some(next_active);
                return Ok(());
            }
            StepOutcome::NoAction(na)
                if P::ERROR_USED && !feedable_at_target && self.checkpoints.is_empty() =>
            {
                return self.recover_terminal(
                    na,
                    Vec::new_in(self.allocator).into_iter(),
                    current_input,
                );
            }
            StepOutcome::NoAction(na) => {
                no_action_at_target.push_checked(na)?;
            }
            StepOutcome::ReduceError {
                state,
                source,
                userdata,
            } => {
                reduce_errors_at_target
                    .push_checked(ParseErrorBranch::reduce_action(state, source, userdata))?;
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
        )? {
            // A checkpoint succeeded: discard all parked `NoAction` branches from earlier failed attempts.
            for branch in no_action_at_target {
                self.pool.release_node_recursive(branch.node);
            }
            if let Some(input) = current_input {
                self.push_accepted_input_if_needed(input, target_idx)?;
            }
            self.next_input_index += 1;
            self.trim_input_buffer();
            self.active = Some(recovered_active);
            return Ok(());
        }

        // 3. Every branch reaching `T_k` failed. Check whether panic-mode recovery applies.
        debug_assert!(self.checkpoints.is_empty());
        if !P::ERROR_USED || feedable_at_target || no_action_at_target.is_empty() {
            self.finish_failed_branches(no_action_at_target, &mut reduce_errors_at_target)?;
            let owned = current_input.unwrap();
            return Err(Failure::Syntax(ParseError {
                term: owned.term,
                location: owned.location,
                branch_errors: reduce_errors_at_target,
                input_index: self.next_input_index,
                invalid_context: false,
            }));
        }

        // 4. Lazy panic-mode recovery:
        // All surviving branches at `T_k` saw pure `NoAction` and `error` is used in the grammar.
        let mut candidates = no_action_at_target.into_iter();
        self.recover_terminal(candidates.next().unwrap(), candidates, current_input)
    }

    // A single failed path needs neither a candidate vector nor an error
    // vector unless recovery itself fails. Preserve the pre-recovery snapshot.
    #[cold]
    fn recover_terminal(
        &mut self,
        first_candidate: ActiveBranch<Data::UserData>,
        candidates: alloc::vec::IntoIter<ActiveBranch<Data::UserData>, Data::Allocator>,
        mut current_input: Option<BufferedInput<P::Term, P::TermClass, Data::Location>>,
    ) -> Result<
        (),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
        Data: Clone,
        Data::UserData: Clone,
    {
        let target_idx = self.next_input_index;
        let snapshot = |branch: &ActiveBranch<Data::UserData>| {
            ParseErrorBranch::no_action(self.pool.state(branch.node), branch.userdata.clone())
        };
        let mut tail = Vec::new_in(self.allocator);
        tail.try_reserve(candidates.len())?;
        tail.extend(candidates.as_slice().iter().map(snapshot));
        let initial_errors = (snapshot(&first_candidate), tail);

        // Older buffered inputs `< target_idx` are no longer needed because all recovery candidates
        // are materialized at `target_idx`.
        self.input_buffer.clear();
        self.buffer_start_index = target_idx;

        for branch in candidates.rev() {
            if Data::HAS_MERGES {
                self.park_recovery(branch, target_idx)?;
                continue;
            }
            self.pool.pin_node(branch.node);
            self.checkpoints.push_checked(Checkpoint {
                node: branch.node,
                userdata: branch.userdata,
                input_index: target_idx,
                kind: CheckpointKind::PanicRecovery,
            })?;
        }

        let mut recovery_reduce_errors: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        > = Vec::new_in(self.allocator);
        let mut recovery_target = ReplayTarget::Terminal {
            input: &mut current_input,
        };

        let recovered = match self.run_panic_recovery_branch(
            first_candidate,
            target_idx,
            &mut recovery_target,
            &mut recovery_reduce_errors,
        )? {
            Ok(active) => Some(active),
            Err(err_opt) => {
                if let Some(err) = err_opt {
                    recovery_reduce_errors.push_checked(err)?;
                }
                let mut dummy_na = Vec::new_in(self.allocator);
                let mut dummy_feedable = false;
                self.backtrack_until_success(
                    &mut recovery_target,
                    &mut dummy_na,
                    &mut recovery_reduce_errors,
                    &mut dummy_feedable,
                )?
            }
        };

        if let Some(recovered_active) = recovered {
            if let Some(input) = current_input {
                self.push_accepted_input_if_needed(input, target_idx)?;
            }
            self.next_input_index += 1;
            self.trim_input_buffer();
            self.active = Some(recovered_active);
            Ok(())
        } else {
            // Recovery failed on every candidate: context is consumed.
            debug_assert!(self.checkpoints.is_empty());
            self.active = None;
            self.input_buffer.clear();
            self.buffer_start_index = self.next_input_index;
            self.pool.clear();

            // If any recovery branch failed semantically during
            // `error` or lookahead replay, surface those; also include original `NoAction` errors
            // when no candidate even shifted `error`.
            if recovery_reduce_errors.is_empty() {
                recovery_reduce_errors.push_checked(initial_errors.0)?;
                recovery_reduce_errors.try_reserve(initial_errors.1.len())?;
                recovery_reduce_errors.extend(initial_errors.1);
            }
            let owned = current_input.unwrap();
            Err(Failure::Syntax(ParseError {
                term: owned.term,
                location: owned.location,
                branch_errors: recovery_reduce_errors,
                input_index: self.next_input_index,
                invalid_context: false,
            }))
        }
    }

    /// Explicitly discard the current active parse branch, returning its `UserData` while
    /// advancing the context to the next valid branch at the current input position.
    ///
    /// Returns `Ok(None)` if the context is already consumed. Otherwise
    /// `Ok(Some(userdata))` contains the discarded branch's data. Use
    /// [`Self::is_invalid`] to check whether the search is exhausted.
    ///
    /// # Errors
    ///
    /// If replay fails to allocate, the entire search stops. Call
    /// [`Self::reset`] successfully before providing new input.
    pub fn discard_branch(&mut self) -> AllocResult<Option<Data::UserData>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let result = self.discard_branch_inner();
        if result.is_err() {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn discard_branch_inner(&mut self) -> AllocResult<Option<Data::UserData>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        self.columns = Store::default();
        let ActiveBranch { node, userdata } = match self.active.take() {
            Some(v) => v,
            None => return Ok(None),
        };
        self.pool.release_node_recursive(node);

        let mut target = ReplayTarget::None;
        let mut dummy_na = Vec::new_in(self.allocator);
        let mut dummy_re = Vec::new_in(self.allocator);
        let mut dummy_feedable = false;

        if let Some(next_branch) = self.backtrack_until_success(
            &mut target,
            &mut dummy_na,
            &mut dummy_re,
            &mut dummy_feedable,
        )? {
            self.active = Some(next_branch);
            self.trim_input_buffer();
        } else {
            self.active = None;
            self.input_buffer.clear();
            self.buffer_start_index = self.next_input_index;
            self.pool.clear();
        }

        Ok(Some(userdata))
    }

    /// End this context by feeding EOF and returning the first successful `(start_value, userdata)`.
    ///
    /// On success, the context is consumed (remaining checkpoints and buffered inputs are freed).
    /// Failure also ends this parse. Use [Self::can_accept] to probe EOF.
    pub fn accept(
        &mut self,
    ) -> Result<
        (Start::StartType, Data::UserData),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.accept_with_eof(None)
    }

    /// Like [Self::accept], with an explicit EOF location for every branch.
    pub fn accept_location(
        &mut self,
        eof: Data::Location,
    ) -> Result<
        (Start::StartType, Data::UserData),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.accept_with_eof(Some(eof))
    }

    fn accept_with_eof(
        &mut self,
        eof: Option<Data::Location>,
    ) -> Result<
        (Start::StartType, Data::UserData),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        let result = self.accept_with_eof_inner(eof);
        if matches!(result, Err(Failure::Allocation(_))) {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn accept_with_eof_inner(
        &mut self,
        eof: Option<Data::Location>,
    ) -> Result<
        (Start::StartType, Data::UserData),
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.restore_columns()?;
        #[cfg(not(feature = "tree"))]
        if !P::HAS_CONFLICTS && !Data::HAS_MERGES && Data::ELIDE_NOOP_LOCATION_STACK {
            if let (Some(direct), Some(branch)) = (P::DIRECT, self.active.as_mut()) {
                let top = self.pool.node_mut(branch.node);
                if top.is_exclusive() && top.parent.is_none() && top.len() < 32 {
                    let plan = Self::short_eof(&direct, top, &mut branch.userdata)?;
                    match plan {
                        Some(Ok(())) => {
                            let value = Start::extract(top.data_stack.pop().unwrap()).unwrap();
                            let userdata = self.active.take().unwrap().userdata;
                            self.pool.clear();
                            return Ok((value, userdata));
                        }
                        Some(Err((state, source))) => {
                            return Err(Failure::Syntax(self.eager_error(
                                TerminalSymbol::Eof,
                                eof.unwrap_or_else(|| Data::Location::new(core::iter::empty(), 0)),
                                state,
                                source,
                            )?));
                        }
                        None => (),
                    }
                }
            }
        }
        let branch = self.accept_first(eof.as_ref())?;
        self.checkpoints.clear();
        let first = self.finish_branch(branch)?;
        self.pool.clear();
        self.input_buffer.clear();
        self.buffer_start_index = self.next_input_index;
        Ok(first)
    }

    /// Iterate over successful paths in depth-first order.
    ///
    /// Finds the first result just like [Self::accept] so that failure has the same error and
    /// termination semantics. On success the iterator owns the remaining search. Advancing it may
    /// replay input and run more reduce actions. Dropping it skips any unvisited alternatives.
    /// A later allocation failure yields a single error and terminates the
    /// iterator. Previously returned results remain valid.
    /// Equal results from distinct paths are preserved. For grammars with
    /// `%merge`, visiting a boundary resolves all matching alternatives
    /// before a parent action runs. These alternatives cannot be retried.
    pub fn accept_all(
        &mut self,
    ) -> Result<
        impl Iterator<Item = AllocResult<(Start::StartType, Data::UserData)>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.accept_all_with_eof(None)
    }

    /// Like [Self::accept_all], with an explicit EOF location for every branch.
    pub fn accept_all_location(
        &mut self,
        eof: Data::Location,
    ) -> Result<
        impl Iterator<Item = AllocResult<(Start::StartType, Data::UserData)>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.accept_all_with_eof(Some(eof))
    }

    fn accept_all_with_eof(
        &mut self,
        eof: Option<Data::Location>,
    ) -> Result<
        impl Iterator<Item = AllocResult<(Start::StartType, Data::UserData)>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        let result = self.accept_all_with_eof_inner(eof);
        if matches!(result, Err(Failure::Allocation(_))) {
            self.abandon();
        }
        result
    }
    #[inline(always)]
    fn accept_all_with_eof_inner(
        &mut self,
        eof: Option<Data::Location>,
    ) -> Result<
        impl Iterator<Item = AllocResult<(Start::StartType, Data::UserData)>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        self.restore_columns()?;
        let branch = self.accept_first(eof.as_ref())?;
        let first = self.finish_branch(branch)?;
        // Keep the iterator small and avoid allocating for the common single-path case.
        let mut search = if self.checkpoints.is_empty() {
            self.pool.clear();
            self.trim_input_buffer();
            None
        } else {
            let mut empty = Self::empty(self.tables, self.allocator);
            empty.next_input_index = self.next_input_index;
            empty.buffer_start_index = self.next_input_index;
            Some(crate::parser::allocation::try_box_in(
                core::mem::replace(self, empty),
                self.allocator,
            )?)
        };
        Ok(
            core::iter::once(Ok(first)).chain(core::iter::from_fn(move || {
                let ctx = search.as_mut()?;
                let result = ctx.next_result(eof.as_ref());
                if ctx.checkpoints.is_empty() || !matches!(result, Ok(Some(_))) {
                    search = None;
                }
                result.transpose()
            })),
        )
    }

    fn next_result(
        &mut self,
        eof: Option<&Data::Location>,
    ) -> AllocResult<Option<(Start::StartType, Data::UserData)>>
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
        P::NonTerm: core::fmt::Debug,
    {
        if !P::ERROR_USED && !Data::HAS_MERGES {
            return self.next_accepted(eof);
        }
        let mut rejected = Vec::new_in(self.allocator);
        let next = self.backtrack_until_success(
            &mut ReplayTarget::Eof(eof),
            &mut rejected,
            &mut Vec::new_in(self.allocator),
            &mut false,
        )?;
        for branch in rejected {
            self.pool.release_node_recursive(branch.node);
        }
        next.map(|branch| self.finish_branch(branch)).transpose()
    }

    fn accept_first(
        &mut self,
        eof: Option<&Data::Location>,
    ) -> Result<
        ActiveBranch<Data::UserData>,
        Failure<
            ParseError<
                Data::Term,
                Data::Location,
                Data::ReduceActionError,
                Data::UserData,
                Data::Allocator,
            >,
        >,
    >
    where
        Data: Clone,
        Data::UserData: Clone,
        P::Term: Clone,
    {
        let Some(active_branch) = self.active.take() else {
            return Err(Failure::Syntax(
                self.invalid_context_error(
                    TerminalSymbol::Eof,
                    eof.cloned()
                        .unwrap_or_else(|| Data::Location::new(core::iter::empty(), 0)),
                ),
            ));
        };

        let eof_location = eof
            .cloned()
            .unwrap_or_else(|| Data::Location::new(self.pool.location_iter(active_branch.node), 0));
        let target_idx = self.next_input_index;

        let mut no_action_at_target: Vec<ActiveBranch<Data::UserData>, Data::Allocator> =
            Vec::new_in(self.allocator);
        let mut reduce_errors_at_target: Vec<
            ParseErrorBranch<Data::ReduceActionError, Data::UserData>,
            Data::Allocator,
        > = Vec::new_in(self.allocator);
        let mut feedable_at_target = false;

        let mut target = ReplayTarget::Eof(eof);
        let accepted = self.replay_from_branch(
            active_branch,
            target_idx,
            &mut target,
            &mut no_action_at_target,
            &mut reduce_errors_at_target,
            &mut feedable_at_target,
        )?;
        let accepted = if accepted.is_some() {
            accepted
        } else {
            self.backtrack_until_success(
                &mut target,
                &mut no_action_at_target,
                &mut reduce_errors_at_target,
                &mut feedable_at_target,
            )?
        };

        if let Some(branch) = accepted {
            for failed in no_action_at_target {
                self.pool.release_node_recursive(failed.node);
            }
            Ok(branch)
        } else {
            self.finish_failed_branches(no_action_at_target, &mut reduce_errors_at_target)?;
            Err(Failure::Syntax(ParseError {
                term: TerminalSymbol::Eof,
                location: eof_location,
                branch_errors: reduce_errors_at_target,
                input_index: self.next_input_index,
                invalid_context: false,
            }))
        }
    }

    fn finish_branch(
        &mut self,
        branch: ActiveBranch<Data::UserData>,
    ) -> AllocResult<(Start::StartType, Data::UserData)>
    where
        Data: Clone,
    {
        let value = self.take_start_value_after_eof(branch.node)?;
        if !self.checkpoints.is_empty() {
            self.pool.release_node_recursive(branch.node);
        }
        Ok((value, branch.userdata))
    }

    /// Extract the start symbol semantic value immediately below the shifted `EOF` slot.
    fn take_start_value_after_eof(&mut self, mut node: NodeId) -> AllocResult<Start::StartType>
    where
        Data: Clone,
    {
        // First skip the 1 shifted `EOF` element.
        let mut to_skip = usize::from(
            !Data::ELIDE_NOOP_LOCATION_STACK || Data::HAS_MERGES || cfg!(feature = "tree"),
        );
        let start_data = loop {
            // EOF can live in a child of a still-pinned stack segment. Never pop
            // through a shared boundary while another result may need that prefix.
            if !self.checkpoints.is_empty() && !self.pool.node(node).is_exclusive() {
                break self
                    .pool
                    .data_iter(node)
                    .nth(to_skip)
                    .unwrap()
                    .copy_branch(Clone::clone)?;
            }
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
                        "Accepted parse for virtual start branch {} has no start value",
                        Start::BRANCH_INDEX
                    );
                }
            }
        };

        Ok(Start::extract(start_data).unwrap_or_else(|| {
            panic!(
                "Accepted parse produced a value that does not match virtual start branch {}",
                Start::BRANCH_INDEX
            )
        }))
    }

    // -------------------------------------------------------------------------
    // Pure-CFG query methods (`can_feed`, `can_accept`, `can_panic`, `expected_token`)
    // -------------------------------------------------------------------------

    fn collect_shifted_sim_stacks(
        &self,
        container: &FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>,
        plan_id: usize,
        node_range: Option<NodeSubRange>,
        extra: &mut Vec<StateIndex, Data::Allocator>,
        out: &mut Frontier<SimStack<StateIndex, Data::Allocator>, Data::Allocator>,
    ) -> AllocResult<()> {
        let plan = container.plans[plan_id];
        if let Some(shift) = plan.shift {
            let mut shifted_extra = copy_vec(&extra)?;
            let range = match plan.fold() {
                // An append retains the accumulator and discards the separator.
                FoldAction::AppendLoop { pop_extra, .. }
                | FoldAction::AppendEmptyLoop { pop_extra, .. } => {
                    FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::pop_simulated(
                        &self.pool,
                        &mut shifted_extra,
                        node_range,
                        pop_extra as usize,
                    )
                }
                _ => {
                    shifted_extra.push_checked(shift.state)?;
                    node_range
                }
            };
            out.try_reserve(1)
                .map_err(|_| crate::parser::AllocationError)?;
            out.insert(SimStack {
                node_range: range,
                extra: shifted_extra,
                sub_offset: plan.next_sub_offset,
            });
        }
        let mut cur_red = plan.first_reduction();
        Ok(while let Some(rid) = cur_red {
            let red = container.reductions[rid];
            let mut branch_extra = copy_vec(&extra)?;
            let (next_range, _, _, _) =
                FeedPlanContainer::<P::NonTerm, StateIndex,Data::Allocator>::simulate_planned_reduction(
                    &self.pool,
                    self.tables,
                    &mut branch_extra,
                    node_range,
                    red.rule_index,
                )?;
            self.collect_shifted_sim_stacks(
                container,
                red.next_plan,
                next_range,
                &mut branch_extra,
                out,
            )?;
            cur_red = red.next_sibling;
        })
    }

    fn advance_sim_frontier(
        &self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>,
        frontier: Frontier<SimStack<StateIndex, Data::Allocator>, Data::Allocator>,
        class: P::TermClass,
    ) -> AllocResult<Frontier<SimStack<StateIndex, Data::Allocator>, Data::Allocator>> {
        let mut next_frontier = empty_frontier(self.allocator);
        for mut stack in frontier {
            let mut plan_extra = copy_vec(&stack.extra)?;
            if let Some(plan_id) = container.plan_feed(
                &self.pool,
                self.tables,
                &mut plan_extra,
                stack.node_range,
                stack.sub_offset,
                class,
            )? {
                self.collect_shifted_sim_stacks(
                    container,
                    plan_id,
                    stack.node_range,
                    &mut stack.extra,
                    &mut next_frontier,
                )?;
            }
        }
        Ok(next_frontier)
    }

    fn simulate_checkpoint_to_current(
        &self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>,
        cp: &Checkpoint<Data::UserData, StateIndex, Data::Location, MAX_REDUCE_RULES>,
    ) -> AllocResult<Frontier<SimStack<StateIndex, Data::Allocator>, Data::Allocator>> {
        let base_range =
            FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::node_subrange(
                &self.pool, cp.node,
            );
        let mut frontier = empty_frontier(self.allocator);
        let start_replay_idx;

        match &cp.kind {
            CheckpointKind::PendingActions {
                remaining_reduces,
                pending_shift,
            } => {
                let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
                for &rule_index in remaining_reduces.iter().rev() {
                    let mut extra = Vec::new_in(self.allocator);
                    let (next_range, _, _, _) = FeedPlanContainer::<
                        P::NonTerm,
                        StateIndex,
                        Data::Allocator,
                    >::simulate_planned_reduction(
                        &self.pool,
                        self.tables,
                        &mut extra,
                        base_range,
                        rule_index,
                    )?;
                    let mut plan_extra = copy_vec(&extra)?;
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        next_range,
                        0,
                        class,
                    )? {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            next_range,
                            &mut extra,
                            &mut frontier,
                        )?;
                    }
                }
                if let Some(shift) = *pending_shift {
                    frontier
                        .try_reserve(1)
                        .map_err(|_| crate::parser::AllocationError)?;
                    frontier.insert(SimStack {
                        node_range: base_range,
                        extra: singleton(shift.state, self.allocator)?,
                        sub_offset: 0,
                    });
                }
                start_replay_idx = cp.input_index + 1;
            }
            CheckpointKind::PanicRecovery => {
                let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
                let mut error_frontier = empty_frontier(self.allocator);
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
                        )? {
                            let mut empty = Vec::new_in(self.allocator);
                            self.collect_shifted_sim_stacks(
                                container,
                                plan_id,
                                range,
                                &mut empty,
                                &mut error_frontier,
                            )?;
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
                container.put_extra_state_stack(extra_scratch)?;

                for mut stack in error_frontier {
                    let mut plan_extra = copy_vec(&stack.extra)?;
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    )? {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            stack.node_range,
                            &mut stack.extra,
                            &mut frontier,
                        )?;
                    } else {
                        // Lookahead absorbed into `error`.
                        frontier
                            .try_reserve(1)
                            .map_err(|_| crate::parser::AllocationError)?;
                        frontier.insert(stack);
                    }
                }
                start_replay_idx = cp.input_index + 1;
            }
            CheckpointKind::PendingErrorActions {
                remaining_reduces,
                pending_shift,
                ..
            } => {
                let class = self.input_buffer[cp.input_index - self.buffer_start_index].class;
                let mut error_frontier = empty_frontier(self.allocator);
                for &rule_index in remaining_reduces.iter().rev() {
                    let mut extra = Vec::new_in(self.allocator);
                    let (next_range, _, _, _) = FeedPlanContainer::<
                        P::NonTerm,
                        StateIndex,
                        Data::Allocator,
                    >::simulate_planned_reduction(
                        &self.pool,
                        self.tables,
                        &mut extra,
                        base_range,
                        rule_index,
                    )?;
                    let mut plan_extra = copy_vec(&extra)?;
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        next_range,
                        0,
                        P::TermClass::ERROR,
                    )? {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            next_range,
                            &mut extra,
                            &mut error_frontier,
                        )?;
                    }
                }
                if let Some(shift) = *pending_shift {
                    error_frontier
                        .try_reserve(1)
                        .map_err(|_| crate::parser::AllocationError)?;
                    error_frontier.insert(SimStack {
                        node_range: base_range,
                        extra: singleton(shift.state, self.allocator)?,
                        sub_offset: 0,
                    });
                }
                for mut stack in error_frontier {
                    let mut plan_extra = copy_vec(&stack.extra)?;
                    if let Some(plan_id) = container.plan_feed(
                        &self.pool,
                        self.tables,
                        &mut plan_extra,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    )? {
                        self.collect_shifted_sim_stacks(
                            container,
                            plan_id,
                            stack.node_range,
                            &mut stack.extra,
                            &mut frontier,
                        )?;
                    } else {
                        frontier
                            .try_reserve(1)
                            .map_err(|_| crate::parser::AllocationError)?;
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
            frontier = self.advance_sim_frontier(container, frontier, class)?;
        }

        Ok(frontier)
    }

    fn sim_stack_can_panic(
        &self,
        container: &mut FeedPlanContainer<P::NonTerm, StateIndex, Data::Allocator>,
        stack: &SimStack<StateIndex, Data::Allocator>,
        extra_scratch: &mut Vec<StateIndex, Data::Allocator>,
    ) -> AllocResult<bool> {
        let mut total_popped = 0usize;
        // First try prefixes inside `stack.extra` (descending length down to 1).
        for extra_len in (1..=stack.extra.len()).rev() {
            extra_scratch.clear();
            extra_scratch.try_reserve(extra_len)?;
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
                )?
                .is_some()
            {
                return Ok(true);
            }
            total_popped += 1;
        }
        // Then try concrete node prefixes down through parents.
        let Some(range) = stack.node_range else {
            return Ok(false);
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
                )?
                .is_some()
            {
                return Ok(true);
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
                                return Ok(false);
                            }
                        }
                    }
                } else {
                    return Ok(false);
                }
            }
        }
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
    /// # Errors
    ///
    /// If the simulation cannot allocate scratch storage, returns
    /// [`AllocationError`](crate::parser::AllocationError). The search is unchanged.
    pub fn can_feed(&self, term: &P::Term) -> AllocResult<bool> {
        Ok(!self.is_invalid() && self.can_feed_class(P::TermClass::from_term(term))?)
    }

    fn can_feed_class(&self, class: P::TermClass) -> AllocResult<bool> {
        let Some(active) = self.active.as_ref() else {
            return Ok(false);
        };
        let mut container = self.can_feed_plan_container.borrow_mut();
        let mut extra_state_stack = container.take_extra_state_stack();

        // Fast path: check active branch first.
        let active_range =
            FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::node_subrange(
                &self.pool,
                active.node,
            );
        if container
            .plan_feed(
                &self.pool,
                self.tables,
                &mut extra_state_stack,
                active_range,
                self.pool.sub_offset(active.node),
                class,
            )?
            .is_some()
        {
            container.put_extra_state_stack(extra_state_stack)?;
            return Ok(true);
        }

        // Fallback: simulate unvisited checkpoints (most recent first) using pure CFG transitions.
        for cp in self.checkpoints.iter().rev() {
            let frontier = self.simulate_checkpoint_to_current(&mut container, cp)?;
            for stack in frontier {
                extra_state_stack.clear();
                extra_state_stack.try_reserve(stack.extra.len())?;
                extra_state_stack.extend_from_slice(&stack.extra);
                if container
                    .plan_feed(
                        &self.pool,
                        self.tables,
                        &mut extra_state_stack,
                        stack.node_range,
                        stack.sub_offset,
                        class,
                    )?
                    .is_some()
                {
                    container.put_extra_state_stack(extra_state_stack)?;
                    return Ok(true);
                }
            }
        }

        container.put_extra_state_stack(extra_state_stack)?;
        Ok(false)
    }

    /// Check if the current context can accept `EOF` according to CFG simulation.
    ///
    /// Uses the same pure-CFG checkpoint simulation caveat as [`Context::can_feed`].
    pub fn can_accept(&self) -> AllocResult<bool> {
        Ok(!self.is_invalid() && self.can_feed_class(P::TermClass::EOF)?)
    }

    /// Check if the current context can enter panic mode according to CFG simulation.
    ///
    /// Uses the same pure-CFG checkpoint simulation caveat as [`Context::can_feed`].
    pub fn can_panic(&self) -> AllocResult<bool> {
        if self.is_invalid() || !P::ERROR_USED {
            return Ok(false);
        }
        let active = self.active.as_ref().unwrap();
        let mut container = self.can_feed_plan_container.borrow_mut();
        let mut extra_scratch = container.take_extra_state_stack();

        let active_stack = SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::node_subrange(
                &self.pool,
                active.node,
            ),
            extra: Vec::new_in(self.allocator),
            sub_offset: self.pool.sub_offset(active.node),
        };
        if self.sim_stack_can_panic(&mut container, &active_stack, &mut extra_scratch)? {
            container.put_extra_state_stack(extra_scratch)?;
            return Ok(true);
        }

        for cp in self.checkpoints.iter().rev() {
            let frontier = self.simulate_checkpoint_to_current(&mut container, cp)?;
            for stack in frontier {
                if self.sim_stack_can_panic(&mut container, &stack, &mut extra_scratch)? {
                    container.put_extra_state_stack(extra_scratch)?;
                    return Ok(true);
                }
            }
        }

        container.put_extra_state_stack(extra_scratch)?;
        Ok(false)
    }

    /// Get next expected `(terminals, non-terminals)` reachable from the active branch and any
    /// CFG-viable unvisited checkpoints.
    ///
    /// Because unvisited checkpoints have not replayed earlier buffered tokens yet, they are
    /// simulated using pure CFG transitions only (see [`Context::can_feed`]). Checkpoints that
    /// would be pruned by a semantic error (`Err`) on an earlier token may
    /// temporarily still contribute expected symbols here until replay occurs.
    /// Both vectors are sorted and contain no duplicates. They use the
    /// context's allocator and can outlive the context.
    ///
    /// # Errors
    ///
    /// If simulation or collection cannot allocate storage, returns
    /// [`AllocationError`](crate::parser::AllocationError). The original
    /// search remains usable. An empty result means no symbols are expected.
    pub fn expected_token(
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
        let Some(active) = self.active.as_ref() else {
            return Ok((terms, nonterms));
        };

        let mut all_stacks = empty_frontier(self.allocator);
        all_stacks
            .try_reserve(1)
            .map_err(|_| crate::parser::AllocationError)?;
        all_stacks.insert(SimStack {
            node_range: FeedPlanContainer::<P::NonTerm, StateIndex, Data::Allocator>::node_subrange(
                &self.pool,
                active.node,
            ),
            extra: Vec::new_in(self.allocator),
            sub_offset: self.pool.sub_offset(active.node),
        });

        if !self.checkpoints.is_empty() {
            let mut container = self.can_feed_plan_container.borrow_mut();
            for cp in &self.checkpoints {
                let frontier = self.simulate_checkpoint_to_current(&mut container, cp)?;
                all_stacks
                    .try_reserve(frontier.len())
                    .map_err(|_| crate::parser::AllocationError)?;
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
            )?;
        }

        terms.sort_unstable();
        terms.dedup();
        nonterms.sort_unstable();
        nonterms.dedup();
        Ok((terms, nonterms))
    }

    /// Same as [`Context::expected_token`], returning printable `&'static str` iterators.
    pub fn expected_token_str(
        &self,
    ) -> AllocResult<(
        impl Iterator<Item = &'static str>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        impl Iterator<Item = &'static str>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
    )>
    where
        P::TermClass: Ord,
        P::NonTerm: Ord,
    {
        let (terms, nonterms) = self.expected_token()?;
        Ok((
            terms.into_iter().map(|term| term.as_str()),
            nonterms.into_iter().map(|nonterm| nonterm.as_str()),
        ))
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize,
    Store: StreamStorage<Data>,
> Clone for Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>
where
    Data: SemanticValue<Allocator = alloc::alloc::Global>,
    Store: Clone,
    Node<Data, StateIndex>: Clone,
    Data::UserData: Clone,
    P::Term: Clone,
    Data::Location: Clone,
{
    fn clone(&self) -> Self {
        Context {
            allocator: self.allocator,
            columns: self.columns.clone(),
            return_root: self.return_root,
            pool: self.pool.clone(),
            active: self.active.clone(),
            checkpoints: self.checkpoints.clone(),
            input_buffer: self.input_buffer.clone(),
            buffer_start_index: self.buffer_start_index,
            next_input_index: self.next_input_index,
            linear: Vec::new_in(self.allocator),
            simulated: Vec::new_in(self.allocator),
            feed_plan_container: FeedPlanContainer::new_in(self.allocator),
            can_feed_plan_container: RefCell::new(FeedPlanContainer::new_in(self.allocator)),
            tables: self.tables,
            _phantom: core::marker::PhantomData,
        }
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize,
    Store: StreamStorage<Data>,
> core::fmt::Debug for Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>
where
    Data: core::fmt::Debug,
    Data::UserData: core::fmt::Debug,
{
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        let mut s = f.debug_struct("DfsContext");
        s.field("checkpoint_count", &self.checkpoints.len())
            .field("buffered_inputs", &self.input_buffer.len());
        if let Some(active) = self.active.as_ref() {
            // Preserve root-to-leaf order. Only the parent chain needs
            // scratch space, not every state and value in the parse.
            struct Entries<I>(I);
            impl<I: Clone + Iterator<Item: core::fmt::Debug>> core::fmt::Debug for Entries<I> {
                fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
                    f.debug_list().entries(self.0.clone()).finish()
                }
            }
            let mut path = Vec::new_in(self.allocator);
            for node in self.pool.node_iter(active.node) {
                if path.push_checked(node).is_err() {
                    return s.field("stack", &"allocation failed").finish();
                }
            }
            let state_stack = Entries(
                path.iter()
                    .rev()
                    .flat_map(|node| node.state_stack.iter().map(|state| state.into_usize())),
            );
            s.field("state", &self.pool.state(active.node))
                .field("state_stack", &state_stack);
            if let Some(columns) = self.columns.columns() {
                struct Variant(&'static str);
                impl core::fmt::Debug for Variant {
                    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
                        f.write_str(self.0)
                    }
                }
                let states = &self.pool.node(active.node).state_stack;
                let labels =
                    Entries((0..states.len()).map(|i| Variant(columns.debug_name(states, i))));
                s.field("data_stack", &labels);
            } else {
                let data_stack = Entries(path.iter().rev().flat_map(|node| node.data_stack.iter()));
                s.field("data_stack", &data_stack);
            }
            s.field("userdata", &active.userdata);
        } else {
            s.field("consumed", &true);
        }
        s.finish()
    }
}

#[cfg(all(test, feature = "builder"))]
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

    #[test]
    fn no_fold_payload_in_plain_reductions() {
        let step = LinearReduction {
            rule: 7,
            goto: ShiftTarget {
                state: 1u8,
                push: false,
            },
            fold: [],
        };
        assert_eq!(core::mem::size_of_val(&step.fold), 0);
        assert_eq!(step.list_fold(), FoldAction::None);
        let action = FoldAction::InitEmpty { rule: 7 };
        let folded = LinearReduction {
            rule: 7,
            goto: step.goto,
            fold: [action],
        };
        assert_eq!(folded.list_fold(), action);
    }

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
    enum TestData<const MERGE: bool = false> {
        Pair(usize, usize),
        Count(usize),
        Empty,
    }

    struct StartS;
    impl<const M: bool> StartExtractor<TestData<M>> for StartS {
        type StartType = (usize, usize);
        const BRANCH_INDEX: u32 = 0;

        fn extract(value: TestData<M>) -> Option<Self::StartType> {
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
    impl<const M: bool> SemanticValue for TestData<M> {
        type Allocator = alloc::alloc::Global;
        const HAS_MERGES: bool = M;
        fn is_merge_target(lhs: TestNonTerm) -> bool {
            matches!(lhs, TestNonTerm::S | TestNonTerm::Rep)
        }
        fn merge(
            lhs: TestNonTerm,
            (left, mut data): (Self, Self::UserData),
            (right, _): (Self, Self::UserData),
            term: &TerminalSymbol<char>,
            _: &Self::Location,
            _: Self::Allocator,
        ) -> crate::parser::allocation::AllocResult<(Self, Self::UserData)> {
            assert_eq!(lhs, TestNonTerm::S);
            assert!(matches!(term, TerminalSymbol::Eof));
            let (Self::Pair(a, b), Self::Pair(c, d)) = (left, right) else {
                unreachable!()
            };
            data.push("join");
            Ok((Self::Pair(a + c, b + d), data))
        }
        type Term = char;
        type NonTerm = TestNonTerm;
        type ReduceActionError = &'static str;
        type UserData = Vec<&'static str>;
        type Location = DefaultLocation;

        fn new_empty() -> Self {
            Self::Empty
        }

        fn new_terminal(
            _term: Self::Term,
            _: Self::Allocator,
        ) -> crate::parser::allocation::AllocResult<Self> {
            Ok(Self::Empty)
        }

        fn reduce_action(
            data_stack: &mut Vec<Self>,
            location_stack: &mut Vec<Self::Location>,
            _push_data: bool,
            rule_index: usize,
            _lookahead: &TerminalSymbol<Self::Term>,
            user_data: &mut Self::UserData,
            _location0: &mut Self::Location,
        ) -> Result<(), crate::parser::Failure<Self::ReduceActionError>> {
            match rule_index {
                0 => {
                    data_stack.truncate(data_stack.len() - 3);
                    location_stack.truncate(location_stack.len() - 3);
                    data_stack.push(Self::Empty);
                }
                1 => {
                    let Self::Count(tail) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    let Self::Count(rep) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    location_stack.truncate(location_stack.len() - 2);
                    data_stack.push(Self::Pair(rep, tail));
                }
                2 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    user_data.push("rep_base");
                    data_stack.push(Self::Count(1));
                }
                3 => {
                    let Self::Count(rep) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    data_stack.pop().unwrap();
                    location_stack.truncate(location_stack.len() - 2);
                    user_data.push("rep_cons");
                    data_stack.push(Self::Count(rep + 1));
                }
                4 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    data_stack.push(Self::Count(1));
                }
                5 => {
                    let Self::Count(tail) = data_stack.pop().unwrap() else {
                        unreachable!()
                    };
                    data_stack.pop().unwrap();
                    location_stack.truncate(location_stack.len() - 2);
                    data_stack.push(Self::Count(tail + 1));
                }
                6 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    data_stack.push(Self::Count(0));
                }
                7 => {
                    data_stack.pop().unwrap();
                    location_stack.pop().unwrap();
                    user_data.push("rep_fail");
                    return Err(crate::parser::Failure::Syntax("rep_fail"));
                }
                _ => unreachable!(),
            }
            Ok(())
        }
    }

    #[test]
    fn exhaustive_eof_merge_replays_survivors_once() {
        macro_rules! check {
            ($parser:ty) => {{
                for n in 2..12 {
                    let mut ctx =
                        Context::<$parser, TestData<true>, StartS, u8, 4>::new(vec![]).unwrap();
                    for _ in 0..n {
                        ctx.feed('a').unwrap();
                        ctx.debug_check().unwrap();
                    }
                    assert!(ctx.can_accept().unwrap());
                    let all = ctx
                        .clone()
                        .accept_all()
                        .unwrap()
                        .map(Result::unwrap)
                        .collect::<Vec<_>>();
                    assert_eq!(all.len(), 1);
                    let sum = n * (n - 1) / 2;
                    assert_eq!(all[0].0, (sum, sum));
                    assert_eq!(all[0].1.iter().filter(|&&v| v == "join").count(), n - 2);
                    assert_eq!(ctx.accept().unwrap(), all[0]);
                }
            }};
        }
        check!(ReduceFirstSparseParser);
        check!(ShiftFirstSparseParser);
        check!(ShiftFirstDenseMultiReduceParser);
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
        let mut rf =
            Context::<ReduceFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
        for ch in ['a', 'a', 'a', 'a'] {
            rf.feed(ch).unwrap();
        }
        let mut rf_results = Vec::new();
        while !rf.is_invalid() {
            let mut probe = rf.clone();
            if let Ok((val, _)) = probe.accept() {
                rf_results.push(val);
            } else {
                // Only the final shifted-4-'a' Rep branch rejects EOF; it accepts 'b' as (4, 0).
                let mut probe_b = rf.clone();
                probe_b.feed('b').unwrap();
                assert_eq!(probe_b.accept().unwrap().0, (4, 0));
            }
            rf.discard_branch().unwrap();
        }
        assert_eq!(rf_results, vec![(1, 3), (2, 2), (3, 1)]);

        // With ShiftFirst, DFS shifts greedily into Rep first:
        // After feeding "aaaa", the active branch is the 4-'a' Rep branch (so feeding 'b' yields (4, 0)),
        // while calling accept() backtracks one step to (3, 1), and discard_branch() visits (3, 1), (2, 2), (1, 3).
        let mut sf =
            Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
        for ch in ['a', 'a', 'a', 'a'] {
            sf.feed(ch).unwrap();
        }
        // Pure-CFG queries must still see EOF as acceptable via the saved reduce checkpoints even
        // though the active branch shifted all 4 'a's into Rep.
        assert!(sf.can_accept().unwrap());
        assert!(sf.can_feed(&'a').unwrap());
        assert!(sf.can_feed(&'b').unwrap());
        let (exp_terms, _) = sf.expected_token().unwrap();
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
        sf.discard_branch().unwrap().unwrap();
        let mut sf_results = Vec::new();
        while !sf.is_invalid() {
            let mut probe = sf.clone();
            sf_results.push(probe.accept().unwrap().0);
            sf.discard_branch().unwrap();
        }
        assert_eq!(sf_results, vec![(3, 1), (2, 2), (1, 3)]);
    }

    #[test]
    fn shift_first_greedy_match_without_backtrack_before_b() {
        // Input "aaab": only (3, 0) is valid.
        // ShiftFirst greedily shifts all 3 'a's and directly reduces on 'b' without trying earlier reductions.
        let mut sf =
            Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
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
        // checkpoint at index 1 with pending reductions 2 and 7, tries rule 2 first and succeeds with (1, 1).
        let mut sf =
            Context::<ShiftFirstDenseMultiReduceParser, TestData, StartS, u8, 4>::new(Vec::new())
                .unwrap();
        sf.feed('a').unwrap();
        sf.feed('a').unwrap();
        assert!(sf.can_accept().unwrap());
        let (val, log) = sf.accept().unwrap();
        assert_eq!(val, (1, 1));
        assert_eq!(log, vec!["rep_base"]);

        // Now test failure on invalid token: feed 'a', 'a', then invalid 'c' (maps to Error -> NoAction).
        // A failed lookahead discards all saved branches.
        let mut sf_recover =
            Context::<ShiftFirstDenseMultiReduceParser, TestData, StartS, u8, 4>::new(Vec::new())
                .unwrap();
        sf_recover.feed('a').unwrap();
        sf_recover.feed('a').unwrap();
        let err = sf_recover.feed('c').unwrap_err().into_syntax().unwrap();
        assert!(!err.invalid_context);
        assert!(!err.branch_errors.is_empty());

        assert_eq!(err.input_index, 2);
        assert!(sf_recover.is_invalid());
        assert_eq!(sf_recover.checkpoint_count(), 0);
    }

    #[test]
    fn deep_reduction_chain_plan_continuation_and_backtrack() {
        const DEPTH: usize = 500;

        // 1. Deep single-step reduction chain on 'b' via `next_plan: Some(...)` continuation.
        let mut sf =
            Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
        for _ in 0..DEPTH {
            sf.feed('a').unwrap();
        }
        sf.feed('b').unwrap();
        sf.debug_check().unwrap();
        let (val, log) = sf.accept().unwrap();
        assert_eq!(val, (DEPTH, 0));
        assert_eq!(log.len(), DEPTH);
        assert_eq!(log[0], "rep_base");

        // 2. Backtrack from greedy branch on EOF: resumes checkpoint with `next_plan: None`,
        // then completes the remaining (DEPTH - 2) reductions via plan continuation.
        let mut sf_bt =
            Context::<ShiftFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
        for _ in 0..DEPTH {
            sf_bt.feed('a').unwrap();
        }
        sf_bt.debug_check().unwrap();
        let (val, log) = sf_bt.accept().unwrap();
        assert_eq!(val, (DEPTH - 1, 1));
        assert_eq!(log.len(), DEPTH - 1);
        assert_eq!(log[0], "rep_base");
    }

    #[test]
    fn plan_continuation_reduce_first_errors_and_discard_branch() {
        // 1. ReduceFirst deep continuation chain on 'b' and branch ordering on discard_branch().
        const DEPTH: usize = 200;
        let mut rf =
            Context::<ReduceFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
        for _ in 0..DEPTH {
            rf.feed('a').unwrap();
        }
        rf.feed('b').unwrap();
        rf.debug_check().unwrap();
        let (val, log) = rf.accept().unwrap();
        // ReduceFirst reduces `Rep -> 'a'` on the first 'a', then shifts the remaining
        // DEPTH - 1 'a's into right-recursive `Tail -> 'a' Tail` and unwinds all DEPTH - 1
        // reductions through plan continuation on 'b'.
        assert_eq!(val, (1, DEPTH - 1));
        assert_eq!(log, vec!["rep_base"]);

        // Discard branches created across continuation checkpoints in ReduceFirst order.
        let mut rf_discard =
            Context::<ReduceFirstSparseParser, TestData, StartS, u8, 4>::new(Vec::new()).unwrap();
        for _ in 0..5 {
            rf_discard.feed('a').unwrap();
        }
        rf_discard.debug_check().unwrap();
        let mut results = Vec::new();
        while !rf_discard.is_invalid() {
            let mut probe = rf_discard.clone();
            if let Ok((pair, _)) = probe.accept() {
                results.push(pair);
            }
            let _ = rf_discard.discard_branch().unwrap();
            rf_discard.debug_check().unwrap();
        }
        assert_eq!(results, vec![(1, 4), (2, 3), (3, 2), (4, 1)]);

        // 2. Multi-reduce continuation with failing reduce action (rule 7 -> Err("bad")):
        // discarding branches walks through the continuation-created rule-7 checkpoint
        // (which fails with ReduceAction error and is pruned) and yields all remaining valid
        // ShiftFirst parses in exact order while keeping pool/checkpoint invariants intact.
        let mut mr =
            Context::<ShiftFirstDenseMultiReduceParser, TestData, StartS, u8, 4>::new(Vec::new())
                .unwrap();
        for _ in 0..5 {
            mr.feed('a').unwrap();
        }
        mr.feed('b').unwrap();
        mr.debug_check().unwrap();
        let mut mr_results = Vec::new();
        while !mr.is_invalid() {
            let mut probe = mr.clone();
            mr_results.push(probe.accept().unwrap().0);
            let _ = mr.discard_branch().unwrap();
            mr.debug_check().unwrap();
        }
        assert_eq!(mr_results, vec![(5, 0), (4, 1), (3, 2), (2, 3), (1, 4)]);
    }
}
