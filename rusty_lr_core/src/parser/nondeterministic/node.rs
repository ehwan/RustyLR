use alloc::vec;
use alloc::vec::Vec;
use core::num::NonZeroUsize;

use crate::parser::semantic_value::SemanticValue;
use crate::parser::table::{FoldAction, Index};

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct NodeId(NonZeroUsize);

impl NodeId {
    #[inline]
    pub(crate) fn new(index: usize) -> Self {
        NodeId(NonZeroUsize::new(index + 1).expect("NodeId index overflow"))
    }

    #[inline]
    pub(crate) fn index(self) -> usize {
        self.0.get() - 1
    }
}

/// A segment of one deterministic subpath in the GLR graph-structured stack.
///
/// A full nondeterministic parse path is represented by walking from an active
/// leaf node through its parent links. Each `Node` stores a maximal contiguous
/// LR stack segment that can still be handled deterministically. Splitting a
/// path creates new nodes only at branch points, so grammars that do not branch
/// keep memory usage and stack operations low on unbranched paths.
#[derive(Clone)]
pub struct Node<Data: SemanticValue, StateIndex> {
    pub(super) parent: Option<NodeId>,
    pub(super) first_child: Option<NodeId>,
    pub(super) next_sibling: Option<NodeId>,
    pub(super) prev_sibling: Option<NodeId>,

    pub(super) child_count: usize,

    /// Number of DFS checkpoints currently pinning this node as an immutable snapshot.
    ///
    /// Pinning prevents the active branch from
    /// mutating or freeing this node in-place while an older checkpoint still references it.
    pub(super) checkpoint_refs: usize,

    pub(super) state_stack: Vec<StateIndex>,
    /// Offset cursor inside a compressed linear terminal-shift chain state (`0` for normal states
    /// and when freshly entering a chain state).
    pub(super) sub_offset: u16,
    /// `true` while this slot is allocated in `NodePool`, `false` when on the free list.
    pub(super) alive: bool,
    pub(super) data_stack: Vec<Data>,
    pub(super) location_stack: Vec<Data::Location>,
    #[cfg(feature = "tree")]
    pub(super) tree_stack: Vec<crate::tree::Tree<Data::Term, Data::NonTerm>>,
}

impl<Data: SemanticValue, StateIndex> Default for Node<Data, StateIndex> {
    fn default() -> Self {
        Node {
            parent: None,
            first_child: None,
            next_sibling: None,
            prev_sibling: None,
            child_count: 0,
            checkpoint_refs: 0,
            state_stack: Vec::new(),
            sub_offset: 0,
            alive: false,
            data_stack: Vec::new(),
            location_stack: Vec::new(),
            #[cfg(feature = "tree")]
            tree_stack: Vec::new(),
        }
    }
}

impl<Data: SemanticValue, StateIndex> Node<Data, StateIndex> {
    /// The preceding reduction has committed the item and its goto.
    /// Check ownership here so a rejected item never clones a shared accumulator.
    /// If the list or separator is in a parent, ordinary reduction handles the split.
    #[inline(always)]
    pub(super) fn try_fold_list<P>(
        &mut self,
        tables: &P::Tables,
        item: crate::parser::table::ShiftTarget<StateIndex>,
        target: crate::parser::table::ShiftTarget<StateIndex>,
        fold: FoldAction,
    ) -> bool
    where
        P: crate::parser::Parser<
                Term = Data::Term,
                NonTerm = Data::NonTerm,
                StateIndex = StateIndex,
            >,
        StateIndex: Index,
    {
        if !self.is_exclusive() {
            return false;
        }
        if matches!(
            fold,
            FoldAction::Init { .. } | FoldAction::AppendLoop { .. }
        ) && !(item.push && target.push)
        {
            return false;
        }
        if let FoldAction::AppendLoop { pop_extra, .. }
        | FoldAction::AppendEmptyLoop { pop_extra, .. } = fold
        {
            // The list state must survive popping the separator. An exclusive
            // leaf may still have its accumulator in a shared parent.
            let depth = self.state_stack.len();
            let width = 2 + pop_extra as usize;
            if depth < width
                || self.state_stack[depth - width].into_usize() != target.state.into_usize()
            {
                return false;
            }
        }
        // apply expects the incoming value, location and tree without its state.
        self.state_stack.pop();
        crate::parser::fold::apply::<P, Data>(
            &mut self.state_stack,
            &mut self.data_stack,
            &mut self.location_stack,
            tables,
            #[cfg(feature = "tree")]
            &mut self.tree_stack,
            target,
            fold,
        );
        true
    }

    #[inline(always)]
    pub(super) fn shift_terminal<P>(
        &mut self,
        tables: &P::Tables,
        fold: FoldAction,
        shift: crate::parser::table::ShiftTarget<StateIndex>,
        next_sub_offset: u16,
        term: Option<crate::TerminalSymbol<Data::Term>>,
        location: Data::Location,
    ) where
        P: crate::parser::Parser<
                Term = Data::Term,
                NonTerm = Data::NonTerm,
                StateIndex = StateIndex,
            >,
        Data::Term: Clone,
        StateIndex: Index,
    {
        // The most frequent discarded loop needs no stack traffic.
        if P::HAS_TERMINAL_FOLDS
            && !cfg!(feature = "tree")
            && matches!(fold, FoldAction::AppendEmptyLoop { pop_extra: 0, .. })
        {
            debug_assert_eq!(
                self.state_stack.last().unwrap().into_usize(),
                shift.state.into_usize()
            );
            if !Data::ELIDE_NOOP_LOCATION_STACK {
                let previous = self.location_stack.last_mut().unwrap();
                *previous = <Data::Location as crate::Location>::new(
                    [&location, &*previous].into_iter(),
                    2,
                );
            }
            self.sub_offset = 0;
            return;
        }
        self.sub_offset = next_sub_offset;
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            self.location_stack.push(location);
        }

        if shift.push {
            let term = term.expect("term required when shift.push is true");
            #[cfg(feature = "tree")]
            self.tree_stack
                .push(crate::tree::Tree::new_terminal(term.clone()));
            match term {
                crate::TerminalSymbol::Terminal(t) => {
                    self.data_stack.push(Data::new_terminal(t));
                }
                crate::TerminalSymbol::Error
                | crate::TerminalSymbol::Eof
                | crate::TerminalSymbol::VirtualStart(_) => {
                    self.data_stack.push(Data::new_empty());
                }
            }
        } else {
            #[cfg(feature = "tree")]
            {
                let tree_term = term.expect("term required when tree feature is enabled");
                self.tree_stack
                    .push(crate::tree::Tree::new_terminal(tree_term));
            }
            self.data_stack.push(Data::new_empty());
        }
        if P::HAS_TERMINAL_FOLDS && fold != FoldAction::None {
            debug_assert!(self.is_exclusive());
            crate::parser::fold::apply::<P, Data>(
                &mut self.state_stack,
                &mut self.data_stack,
                &mut self.location_stack,
                tables,
                #[cfg(feature = "tree")]
                &mut self.tree_stack,
                shift,
                fold,
            );
        } else {
            self.state_stack.push(shift.state);
        }
    }

    /// Clear this node to `Default::default()`.
    pub fn clear(&mut self) {
        self.parent = None;
        self.first_child = None;
        self.next_sibling = None;
        self.prev_sibling = None;
        self.child_count = 0;
        self.checkpoint_refs = 0;
        self.state_stack.clear();
        self.sub_offset = 0;
        self.alive = false;
        self.data_stack.clear();
        self.location_stack.clear();
        #[cfg(feature = "tree")]
        self.tree_stack.clear();
    }
    pub fn len(&self) -> usize {
        self.state_stack.len()
    }
    pub fn is_leaf(&self) -> bool {
        self.child_count == 0
    }

    /// Returns `true` when neither child nodes nor checkpoints reference this node,
    /// so the single active branch may mutate, truncate, or consume it in place without cloning.
    pub(super) fn is_exclusive(&self) -> bool {
        self.child_count == 0 && self.checkpoint_refs == 0
    }

    pub fn parent(&self) -> Option<usize> {
        self.parent.map(NodeId::index)
    }

    pub fn child_count(&self) -> usize {
        self.child_count
    }

    pub fn state_stack(&self) -> &[StateIndex] {
        &self.state_stack
    }

    pub fn data_stack(&self) -> &[Data] {
        &self.data_stack
    }

    pub fn location_stack(&self) -> &[Data::Location] {
        &self.location_stack
    }

    #[cfg(feature = "tree")]
    pub fn tree_stack(&self) -> &[crate::tree::Tree<Data::Term, Data::NonTerm>] {
        &self.tree_stack
    }

    pub fn with_capacity(capacity: usize) -> Self {
        Node {
            parent: None,
            first_child: None,
            next_sibling: None,
            prev_sibling: None,
            child_count: 0,
            checkpoint_refs: 0,
            state_stack: Vec::with_capacity(capacity),
            sub_offset: 0,
            alive: false,
            data_stack: Vec::with_capacity(capacity),
            location_stack: if Data::ELIDE_NOOP_LOCATION_STACK {
                Vec::new()
            } else {
                Vec::with_capacity(capacity)
            },
            #[cfg(feature = "tree")]
            tree_stack: Vec::with_capacity(capacity),
        }
    }
    pub fn reserve(&mut self, additional: usize) {
        self.state_stack.reserve(additional);
        self.data_stack.reserve(additional);
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            self.location_stack.reserve(additional);
        }
        #[cfg(feature = "tree")]
        self.tree_stack.reserve(additional);
    }
}

/// Iterator that traverses nodes from a leaf node up to the root in a `NodePool`.
pub(super) struct PoolNodeRefIterator<'a, Data: SemanticValue, StateIndex> {
    pool: &'a NodePool<Data, StateIndex>,
    node: Option<NodeId>,
}

impl<'a, Data: SemanticValue, StateIndex> Clone for PoolNodeRefIterator<'a, Data, StateIndex> {
    fn clone(&self) -> Self {
        PoolNodeRefIterator {
            pool: self.pool,
            node: self.node,
        }
    }
}

impl<'a, Data: SemanticValue, StateIndex> Iterator for PoolNodeRefIterator<'a, Data, StateIndex> {
    type Item = &'a Node<Data, StateIndex>;

    fn next(&mut self) -> Option<Self::Item> {
        let node = self.pool.node(self.node?);
        self.node = node.parent;
        Some(node)
    }
}

/// The single cleared stack a generated parser may keep between parses.
/// The private field ensures that only the runtime can provide a stack.
#[doc(hidden)]
pub struct SpareStack<Data: SemanticValue, I>(Vec<Node<Data, I>>);

impl<Data: SemanticValue + 'static, I: 'static> SpareStack<Data, I> {
    pub const fn empty() -> Self {
        Self(Vec::new())
    }

    // The generated slot has a concrete state index. Hand-written contexts
    // using another index type must not reinterpret the saved vector.
    #[inline(always)]
    #[cfg(feature = "std")]
    pub fn exchange<J: 'static>(
        &mut self,
        key: &'static std::thread::LocalKey<core::cell::Cell<SpareStack<Data, J>>>,
    ) {
        let Some(stack) = (self as &mut dyn core::any::Any).downcast_mut::<SpareStack<Data, J>>()
        else {
            return;
        };
        // Take sole ownership before any user action. A nested parse can
        // use the empty slot, and thread teardown can skip it altogether.
        let _ = key.try_with(|slot| slot.swap(core::cell::Cell::from_mut(stack)));
    }
}

// Expand in the parser's crate so each concrete parser gets its own slot.
// Select the implementation here, where `std` describes the target runtime.
// A build script or proc macro is compiled separately for the host.
#[cfg(feature = "std")]
#[doc(hidden)]
#[macro_export]
macro_rules! __rusty_lr_spare_stack {
    ($data:ty, $index:ty) => {
        #[inline(always)]
        fn exchange_spare<I: 'static>(
            slot: &mut $crate::parser::nondeterministic::SpareStack<Self, I>,
        ) {
            extern crate std;
            type Stack = $crate::parser::nondeterministic::SpareStack<$data, $index>;
            std::thread_local! {
                static SPARE: ::core::cell::Cell<Stack> =
                    const { ::core::cell::Cell::new(Stack::empty()) };
            }
            slot.exchange(&SPARE);
        }
    };
}

#[cfg(not(feature = "std"))]
#[doc(hidden)]
#[macro_export]
macro_rules! __rusty_lr_spare_stack {
    ($data:ty, $index:ty) => {};
}

// Keep at most one small empty root per parser and thread. Address the
// state type through Parser so it has the static lifetime required by TLS.
const fn reuse_root<Data: SemanticValue>() -> bool {
    cfg!(feature = "std")
        && !cfg!(feature = "tree")
        && Data::COMPILED_BATCH
        && Data::ELIDE_NOOP_LOCATION_STACK
        && core::mem::size_of::<Data>() <= 64
}

#[inline(always)]
pub(super) fn new_root<P: crate::parser::Parser, Data: SemanticValue>(
    pool: &mut NodePool<Data, P::StateIndex>,
    capacity: usize,
) -> NodeId {
    debug_assert!(pool.nodes.is_empty());
    if reuse_root::<Data>() && capacity == 32 {
        let mut stack = SpareStack(Vec::new());
        Data::exchange_spare(&mut stack);
        if let Some(node) = stack.0.first_mut() {
            debug_assert!(node.state_stack.is_empty() && node.data_stack.is_empty());
            node.alive = true;
            pool.nodes = stack.0;
            return NodeId::new(0);
        }
    }
    pool.new_node_with_capacity(capacity)
}

#[inline(always)]
pub(super) fn store_spare<P: crate::parser::Parser, Data: SemanticValue>(
    pool: &mut NodePool<Data, P::StateIndex>,
) {
    if !reuse_root::<Data>() || pool.nodes.len() != 1 || pool.nodes.capacity() > 4 {
        return;
    }
    let node = &pool.nodes[0];
    // Respect explicit reservations, and avoid retaining deep stacks.
    if !node.alive
        && (32..=128).contains(&node.state_stack.capacity())
        && node.data_stack.capacity() >= 32
        && node
            .data_stack
            .capacity()
            .saturating_mul(core::mem::size_of::<Data>())
            <= 4096
    {
        pool.free_head = None;
        let mut stack = SpareStack(core::mem::take(&mut pool.nodes));
        Data::exchange_spare(&mut stack);
    }
}

/// Arena pool storing parent-linked stack segments shared by DFS checkpoints.
pub(super) struct NodePool<Data: SemanticValue, StateIndex> {
    pub(super) nodes: Vec<Node<Data, StateIndex>>,
    // A recycled node has no siblings. Reuse that link to avoid allocating
    // a separate free list, even when the only recycled node is the root.
    free_head: Option<NodeId>,
}

impl<Data: SemanticValue, StateIndex> Default for NodePool<Data, StateIndex> {
    fn default() -> Self {
        NodePool {
            nodes: Vec::new(),
            free_head: None,
        }
    }
}

impl<Data: SemanticValue, StateIndex> Clone for NodePool<Data, StateIndex>
where
    Node<Data, StateIndex>: Clone,
{
    fn clone(&self) -> Self {
        NodePool {
            nodes: self.nodes.clone(),
            free_head: self.free_head,
        }
    }
}

impl<Data: SemanticValue, StateIndex> NodePool<Data, StateIndex> {
    pub(super) fn clear(&mut self) {
        // Retain just one empty stack for the next parse. No parent,
        // checkpoint or semantic value may survive a reset.
        self.nodes.truncate(1);
        self.free_head = None;
        if let Some(node) = self.nodes.first_mut() {
            node.clear();
            self.free_head = Some(NodeId::new(0));
        }
    }

    #[inline]
    pub(super) fn node(&self, node: NodeId) -> &Node<Data, StateIndex> {
        debug_assert!(
            self.node_is_live(node),
            "accessed invalid or freed node {}",
            node.index()
        );
        &self.nodes[node.index()]
    }

    #[inline]
    pub(super) fn node_mut(&mut self, node: NodeId) -> &mut Node<Data, StateIndex> {
        debug_assert!(
            self.node_is_live(node),
            "accessed invalid or freed node {}",
            node.index()
        );
        &mut self.nodes[node.index()]
    }

    #[inline]
    pub(super) fn node_is_live(&self, node: NodeId) -> bool {
        self.nodes
            .get(node.index())
            .is_some_and(|node_data| node_data.alive)
    }

    pub(super) fn new_node_with_capacity(&mut self, capacity: usize) -> NodeId {
        if let Some(idx) = self.free_head {
            let node = &mut self.nodes[idx.index()];
            debug_assert!(!node.alive);
            self.free_head = node.next_sibling.take();
            node.alive = true;
            node.reserve(capacity);
            idx
        } else {
            let idx = NodeId::new(self.nodes.len());
            // The first shift or reduction in a new branch is typically
            // followed by another push before we recycle the segment.
            let capacity = if core::mem::size_of::<Data>() <= 128
                && core::mem::size_of::<Data::Location>() <= 32
            {
                capacity.max(4)
            } else {
                capacity
            };
            let mut node = Node::with_capacity(capacity);
            node.alive = true;
            self.nodes.push(node);
            idx
        }
    }

    pub(super) fn new_node(&mut self) -> NodeId {
        if let Some(idx) = self.free_head {
            let node = &mut self.nodes[idx.index()];
            debug_assert!(!node.alive);
            self.free_head = node.next_sibling.take();
            node.alive = true;
            idx
        } else {
            let idx = NodeId::new(self.nodes.len());
            let mut node = Node::default();
            node.alive = true;
            self.nodes.push(node);
            idx
        }
    }

    pub(super) fn add_child(&mut self, parent: NodeId, child: NodeId) {
        debug_assert_ne!(parent, child);
        debug_assert!(self.node(child).parent.is_none());
        debug_assert!(self.node(child).prev_sibling.is_none());
        debug_assert!(self.node(child).next_sibling.is_none());

        let old_first = self.node(parent).first_child;
        {
            let parent_node = self.node_mut(parent);
            parent_node.child_count += 1;
            parent_node.first_child = Some(child);
        }
        if let Some(old_first) = old_first {
            let old_first_node = self.node_mut(old_first);
            debug_assert!(old_first_node.prev_sibling.is_none());
            old_first_node.prev_sibling = Some(child);
        }
        let child_node = self.node_mut(child);
        child_node.parent = Some(parent);
        child_node.prev_sibling = None;
        child_node.next_sibling = old_first;
    }

    /// Unlink `child` from its parent's intrusive child list and decrement the parent's `child_count`.
    pub(super) fn detach_from_parent(&mut self, child: NodeId) -> Option<NodeId> {
        let (parent, prev, next) = {
            let child_node = self.node_mut(child);
            let Some(parent) = child_node.parent.take() else {
                debug_assert!(child_node.prev_sibling.is_none());
                debug_assert!(child_node.next_sibling.is_none());
                return None;
            };
            let prev = child_node.prev_sibling.take();
            let next = child_node.next_sibling.take();
            (parent, prev, next)
        };

        if let Some(prev) = prev {
            let prev_node = self.node_mut(prev);
            debug_assert_eq!(prev_node.next_sibling, Some(child));
            prev_node.next_sibling = next;
        } else {
            let parent_node = self.node_mut(parent);
            debug_assert_eq!(parent_node.first_child, Some(child));
            parent_node.first_child = next;
        }

        if let Some(next) = next {
            let next_node = self.node_mut(next);
            debug_assert_eq!(next_node.prev_sibling, Some(child));
            next_node.prev_sibling = prev;
        }

        let parent_node = self.node_mut(parent);
        debug_assert!(parent_node.child_count > 0);
        parent_node.child_count -= 1;

        Some(parent)
    }

    /// Clear `node` (retaining its stack `Vec` capacities) and return its slot to the free list.
    #[inline]
    fn recycle_node(&mut self, node: NodeId) {
        let next = self.free_head;
        let node_ = self.node_mut(node);
        debug_assert!(node_.is_exclusive());
        debug_assert!(node_.parent.is_none());
        debug_assert!(node_.first_child.is_none());
        debug_assert!(node_.prev_sibling.is_none());
        debug_assert!(node_.next_sibling.is_none());
        node_.clear();
        node_.next_sibling = next;
        self.free_head = Some(node);
    }

    pub(super) fn pin_node(&mut self, node: NodeId) {
        self.node_mut(node).checkpoint_refs += 1;
    }

    pub(super) fn unpin_node(&mut self, node: NodeId) {
        let node_ = self.node_mut(node);
        debug_assert!(node_.checkpoint_refs > 0);
        node_.checkpoint_refs -= 1;
    }

    pub(super) fn free_exclusive_node(&mut self, node: NodeId) -> Option<NodeId> {
        debug_assert!(self.node(node).is_exclusive());
        let parent = self.detach_from_parent(node);
        self.recycle_node(node);
        parent
    }

    /// Free `node` and any ancestors that become exclusively unreferenced (`child_count == 0`
    /// and `checkpoint_refs == 0`). Stops without mutating any node still referenced by a
    /// sibling child or live checkpoint.
    pub(super) fn release_node_recursive(&mut self, mut node: NodeId) {
        while self.node_is_live(node) && self.node(node).is_exclusive() {
            if let Some(parent) = self.free_exclusive_node(node) {
                node = parent;
            } else {
                break;
            }
        }
    }

    pub(super) fn node_iter(&self, node: NodeId) -> PoolNodeRefIterator<'_, Data, StateIndex> {
        PoolNodeRefIterator {
            pool: self,
            node: Some(node),
        }
    }

    pub(super) fn location_iter(
        &self,
        node: NodeId,
    ) -> impl Iterator<Item = &Data::Location> + Clone {
        self.node_iter(node)
            .flat_map(|node| node.location_stack.iter().rev())
    }

    pub(super) fn data_iter(&self, node: NodeId) -> impl Iterator<Item = &Data> + '_ {
        self.node_iter(node)
            .flat_map(|node| node.data_stack.iter().rev())
    }

    #[cfg(feature = "tree")]
    pub(super) fn tree_iter(
        &self,
        node: NodeId,
    ) -> impl Iterator<Item = &crate::tree::Tree<Data::Term, Data::NonTerm>> {
        self.node_iter(node)
            .flat_map(|node| node.tree_stack.iter().rev())
    }

    pub(super) fn skip_last_n(
        &self,
        mut node: NodeId,
        mut count: usize,
    ) -> Option<(NodeId, usize)> {
        loop {
            let node_ = self.node(node);
            if count < node_.len() {
                break Some((node, node_.len() - 1 - count));
            } else if let Some(parent) = node_.parent {
                count -= node_.len();
                node = parent;
            } else {
                break None;
            }
        }
    }

    /// From `node`, prepare a node whose `data_stack`, `location_stack`, and `tree_stack`
    /// contain at least `reduce_token_count` elements at their back while `state_stack` has
    /// already been truncated by `reduce_token_count`.
    ///
    /// When `can_reuse_node_for_reduce && node.is_exclusive()`, this mutates or moves stacks
    /// in place without cloning semantic values. When a node is shared with sibling branches or
    /// pinned by a DFS checkpoint, only the popped suffix is cloned while the untouched prefix
    /// remains structurally shared in a parent node.
    #[inline(always)]
    pub(super) fn prepare_reduce_node(
        &mut self,
        node_idx: NodeId,
        reduce_token_count: usize,
        capacity: usize,
        can_reuse_node_for_reduce: bool,
    ) -> NodeId
    where
        Data: Clone,
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        let node = self.node_mut(node_idx);
        if can_reuse_node_for_reduce && node.is_exclusive() && reduce_token_count <= node.len() {
            node.state_stack.truncate(node.len() - reduce_token_count);
            node.sub_offset = 0;
            return node_idx;
        }
        self.prepare_shared_or_spanning_reduce(
            node_idx,
            reduce_token_count,
            capacity,
            can_reuse_node_for_reduce,
        )
    }

    // A checkpoint keeps its node ID across a split. Borrow both slots
    // together to transfer stacks without replacing recycled Vec buffers.
    #[inline]
    fn pair_mut(
        &mut self,
        a: NodeId,
        b: NodeId,
    ) -> (&mut Node<Data, StateIndex>, &mut Node<Data, StateIndex>) {
        debug_assert!(self.node_is_live(a) && self.node_is_live(b));
        if a.index() < b.index() {
            let (left, right) = self.nodes.split_at_mut(b.index());
            (&mut left[a.index()], &mut right[0])
        } else {
            let (left, right) = self.nodes.split_at_mut(a.index());
            (&mut right[0], &mut left[b.index()])
        }
    }

    // Trial reductions only need their own RHS. Leave the checkpoint
    // stack whole until the action has actually accepted this branch.
    #[cfg(not(feature = "tree"))]
    pub(super) fn trial_suffix(&mut self, node: NodeId, len: usize) -> NodeId
    where
        Data: Clone,
    {
        debug_assert!(Data::ELIDE_NOOP_LOCATION_STACK);
        let trial = self.new_node_with_capacity(len);
        let (src, out) = self.pair_mut(node, trial);
        out.data_stack
            .extend_from_slice(&src.data_stack[src.len() - len..]);
        trial
    }

    #[cfg(not(feature = "tree"))]
    pub(super) fn commit_trial(&mut self, node: NodeId, len: usize, trial: NodeId) {
        let prefix = self.node(node).len() - len;
        debug_assert!(prefix > 0);
        let parent = if len == 0 {
            node
        } else {
            self.split_shared(node, prefix)
        };
        self.add_child(parent, trial);
    }

    fn clone_inputs(&mut self, from: NodeId, capacity: usize) -> NodeId
    where
        Data: Clone,
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        let dst = self.new_node_with_capacity(capacity);
        let (src, out) = self.pair_mut(from, dst);
        out.data_stack.extend_from_slice(&src.data_stack);
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            out.location_stack.extend_from_slice(&src.location_stack);
        }
        #[cfg(feature = "tree")]
        out.tree_stack.extend_from_slice(&src.tree_stack);
        dst
    }

    // Retain the original allocation for the usually longer shared prefix.
    // Drain only the suffix into the spare buffer that came from the pool.
    fn split_shared(&mut self, node: NodeId, at: usize) -> NodeId {
        fn split<T>(prefix: &mut Vec<T>, suffix: &mut Vec<T>, at: usize) {
            core::mem::swap(prefix, suffix);
            suffix.extend(prefix.drain(at..));
        }
        let prefix = self.new_node();
        let (src, out) = self.pair_mut(node, prefix);
        split(&mut out.data_stack, &mut src.data_stack, at);
        split(&mut out.state_stack, &mut src.state_stack, at);
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            split(&mut out.location_stack, &mut src.location_stack, at);
        }
        #[cfg(feature = "tree")]
        split(&mut out.tree_stack, &mut src.tree_stack, at);
        if let Some(parent) = self.detach_from_parent(node) {
            self.add_child(parent, prefix);
        }
        self.add_child(prefix, node);
        prefix
    }

    #[inline(never)]
    fn prepare_shared_or_spanning_reduce(
        &mut self,
        node_idx: NodeId,
        reduce_token_count: usize,
        capacity: usize,
        can_reuse_node_for_reduce: bool,
    ) -> NodeId
    where
        Data: Clone,
        Data::Term: Clone,
        Data::NonTerm: Clone,
    {
        let node = self.node(node_idx);
        let len = node.len();
        let parent = node.parent;
        if reduce_token_count <= len {
            let prefix = len - reduce_token_count;
            if reduce_token_count == 0 && len != 0 {
                let dst = self.new_node_with_capacity(capacity);
                self.add_child(node_idx, dst);
                return dst;
            }
            let shared = if prefix == 0 {
                parent
            } else {
                Some(self.split_shared(node_idx, prefix))
            };
            let dst = self.clone_inputs(node_idx, capacity);
            if let Some(parent) = shared {
                self.add_child(parent, dst);
            }
            return dst;
        }

        // Detach before recursing so the parent can become exclusive. The
        // suffix stays live until its inputs have moved in left-to-right
        // order. A shared suffix must still be cloned before its ancestors.
        let suffix = if can_reuse_node_for_reduce && node.is_exclusive() {
            self.detach_from_parent(node_idx);
            node_idx
        } else {
            self.clone_inputs(node_idx, len)
        };
        let dst = self.prepare_reduce_node(
            parent.unwrap(),
            reduce_token_count - len,
            capacity,
            can_reuse_node_for_reduce,
        );
        let (out, src) = self.pair_mut(dst, suffix);
        out.data_stack.append(&mut src.data_stack);
        if !Data::ELIDE_NOOP_LOCATION_STACK {
            out.location_stack.append(&mut src.location_stack);
        }
        #[cfg(feature = "tree")]
        out.tree_stack.append(&mut src.tree_stack);
        self.recycle_node(suffix);
        dst
    }

    /// Verify that all live nodes are reachable from `roots`, no freed node is reachable,
    /// `alive` matches the free list, `child_count` and intrusive child lists match live
    /// parent links, and `checkpoint_refs` matches `checkpoint_nodes`.
    pub(super) fn debug_check(
        &self,
        roots: impl IntoIterator<Item = NodeId>,
        checkpoint_nodes: impl IntoIterator<Item = NodeId>,
    ) {
        let mut active_nodes = alloc::collections::BTreeSet::new();

        for tail_node in roots {
            let mut node = tail_node;
            loop {
                active_nodes.insert(node);
                if let Some(parent) = self.node(node).parent {
                    node = parent;
                } else {
                    break;
                }
            }
        }

        let mut on_free_list = vec![false; self.nodes.len()];
        let mut next = self.free_head;
        while let Some(empty_node) = next {
            let idx = empty_node.index();
            assert!(
                idx < self.nodes.len(),
                "free list contains out-of-bounds node {}",
                idx
            );
            assert!(
                !on_free_list[idx],
                "free list contains duplicate node {}",
                idx
            );
            assert!(
                !self.nodes[idx].alive,
                "free list contains node {} marked alive",
                idx
            );
            on_free_list[idx] = true;
            next = self.nodes[idx].next_sibling;
        }

        let mut expected_child_counts = vec![0usize; self.nodes.len()];
        let mut expected_checkpoint_refs = vec![0usize; self.nodes.len()];
        for cp_node in checkpoint_nodes {
            assert!(
                self.node_is_live(cp_node),
                "checkpoint references freed node {}",
                cp_node.index()
            );
            expected_checkpoint_refs[cp_node.index()] += 1;
        }

        for (idx, node_data) in self.nodes.iter().enumerate() {
            let node = NodeId::new(idx);
            assert_eq!(
                node_data.alive, !on_free_list[idx],
                "node {} alive flag disagrees with free list",
                idx
            );
            if !node_data.alive {
                if active_nodes.contains(&node) {
                    panic!("empty node {} is in active nodes", node.index());
                }
                assert!(
                    node_data.parent.is_none()
                        && node_data.first_child.is_none()
                        && node_data.prev_sibling.is_none()
                        && node_data.child_count == 0
                        && node_data.checkpoint_refs == 0,
                    "freed node {} has stale metadata",
                    idx
                );
                assert!(
                    node_data.state_stack.is_empty()
                        && node_data.data_stack.is_empty()
                        && node_data.location_stack.is_empty(),
                    "freed node {} has non-empty stacks",
                    idx
                );
                #[cfg(feature = "tree")]
                assert!(
                    node_data.tree_stack.is_empty(),
                    "freed node {} has non-empty tree_stack",
                    idx
                );
                continue;
            } else {
                if !active_nodes.contains(&node) {
                    panic!("node {} is not in active nodes", node.index());
                }
                active_nodes.remove(&node);
                if let Some(parent) = node_data.parent {
                    assert!(
                        self.node_is_live(parent),
                        "live node {} has dead parent {}",
                        idx,
                        parent.index()
                    );
                    expected_child_counts[parent.index()] += 1;
                } else {
                    assert!(
                        node_data.prev_sibling.is_none() && node_data.next_sibling.is_none(),
                        "root node {} has sibling links",
                        idx
                    );
                }
            }
        }
        if !active_nodes.is_empty() {
            panic!("active nodes are not empty: {:?}", active_nodes);
        }

        let mut visited_in_child_list = vec![false; self.nodes.len()];
        for (idx, node_data) in self.nodes.iter().enumerate() {
            if !node_data.alive {
                continue;
            }
            let parent_id = NodeId::new(idx);
            assert_eq!(
                node_data.child_count, expected_child_counts[idx],
                "node {} child_count mismatch",
                idx
            );
            assert_eq!(
                node_data.checkpoint_refs, expected_checkpoint_refs[idx],
                "node {} checkpoint_refs mismatch",
                idx
            );

            let mut list_count = 0usize;
            let mut prev = None;
            let mut cur = node_data.first_child;
            while let Some(child_id) = cur {
                assert!(
                    self.node_is_live(child_id),
                    "node {} child list references dead node {}",
                    idx,
                    child_id.index()
                );
                assert!(
                    !visited_in_child_list[child_id.index()],
                    "child node {} appears multiple times in child lists",
                    child_id.index()
                );
                visited_in_child_list[child_id.index()] = true;

                let child = &self.nodes[child_id.index()];
                assert_eq!(
                    child.parent,
                    Some(parent_id),
                    "child {} in node {} child list has mismatched parent",
                    child_id.index(),
                    idx
                );
                assert_eq!(
                    child.prev_sibling,
                    prev,
                    "child {} prev_sibling mismatch",
                    child_id.index()
                );
                prev = Some(child_id);
                cur = child.next_sibling;
                list_count += 1;
            }
            assert_eq!(
                list_count, node_data.child_count,
                "node {} intrusive child list length mismatch",
                idx
            );
        }

        for (idx, node_data) in self.nodes.iter().enumerate() {
            if node_data.alive && node_data.parent.is_some() {
                assert!(
                    visited_in_child_list[idx],
                    "live child {} missing from its parent's intrusive child list",
                    idx
                );
            }
        }
    }
}

impl<Data: SemanticValue, StateIndex: Index> NodePool<Data, StateIndex> {
    #[inline(always)]
    pub(super) fn shift_terminal<P>(
        &mut self,
        node: NodeId,
        tables: &P::Tables,
        fold: FoldAction,
        shift: crate::parser::table::ShiftTarget<StateIndex>,
        next_sub_offset: u16,
        term: Option<crate::TerminalSymbol<Data::Term>>,
        location: Data::Location,
    ) -> NodeId
    where
        P: crate::parser::Parser<
                Term = Data::Term,
                NonTerm = Data::NonTerm,
                StateIndex = StateIndex,
            >,
        Data::Term: Clone,
    {
        let shift_node = if self.node(node).is_exclusive() {
            node
        } else {
            let child = self.new_node_with_capacity(1);
            self.add_child(node, child);
            child
        };
        self.node_mut(shift_node).shift_terminal::<P>(
            tables,
            fold,
            shift,
            next_sub_offset,
            term,
            location,
        );
        shift_node
    }

    pub(super) fn state_iter(&self, node: NodeId) -> impl Iterator<Item = usize> + '_ {
        self.node_iter(node).flat_map(|node| {
            node.state_stack
                .iter()
                .rev()
                .copied()
                .map(Index::into_usize)
        })
    }

    pub(super) fn state(&self, mut node: NodeId) -> usize {
        while self.node(node).state_stack.is_empty() {
            if let Some(parent) = self.node(node).parent {
                node = parent;
            } else {
                return 0;
            }
        }
        self.node(node).state_stack.last().unwrap().into_usize()
    }

    pub(super) fn sub_offset(&self, mut node: NodeId) -> u16 {
        while self.node(node).state_stack.is_empty() {
            if let Some(parent) = self.node(node).parent {
                node = parent;
            } else {
                return 0;
            }
        }
        self.node(node).sub_offset
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::DefaultLocation;
    use crate::parser::nonterminal::{NonTerminal, NonTerminalType};

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
    struct DummyNonTerm;

    impl NonTerminal for DummyNonTerm {
        fn to_usize(&self) -> usize {
            0
        }
        fn as_str(&self) -> &'static str {
            "S"
        }
        fn nonterm_type(&self) -> Option<NonTerminalType> {
            None
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq)]
    struct DummyData(usize);

    impl SemanticValue for DummyData {
        type Term = char;
        type NonTerm = DummyNonTerm;
        type ReduceActionError = ();
        type UserData = ();
        type Location = DefaultLocation;

        fn new_empty() -> Self {
            DummyData(0)
        }

        fn new_terminal(_term: Self::Term) -> Self {
            DummyData(0)
        }

        fn reduce_action(
            _data_stack: &mut Vec<Self>,
            _location_stack: &mut Vec<Self::Location>,
            _push_data: bool,
            _rule_index: usize,
            _lookahead: &crate::TerminalSymbol<Self::Term>,
            _userdata: &mut Self::UserData,
            _location0: &mut Self::Location,
        ) -> Result<(), Self::ReduceActionError> {
            Ok(())
        }
    }

    fn push_entry(pool: &mut NodePool<DummyData, u16>, node: NodeId, state: u16, val: usize) {
        let n = pool.node_mut(node);
        n.state_stack.push(state);
        n.data_stack.push(DummyData(val));
        n.location_stack.push(DefaultLocation);
        #[cfg(feature = "tree")]
        n.tree_stack
            .push(crate::tree::Tree::Terminal(crate::TerminalSymbol::Error));
    }

    #[cfg(feature = "std")]
    #[test]
    fn spare_stack_requires_the_original_state_type() {
        std::thread_local! {
            static SLOT: core::cell::Cell<SpareStack<DummyData, u16>> =
                const { core::cell::Cell::new(SpareStack::empty()) };
        }
        let mut pool = NodePool::<DummyData, u16>::default();
        pool.new_node();
        let mut original = SpareStack(pool.nodes);
        let ptr = original.0.as_ptr();
        original.exchange(&SLOT);
        assert!(original.0.is_empty());
        let mut other = SpareStack::<DummyData, u8>::empty();
        other.exchange(&SLOT);
        assert!(other.0.is_empty());
        original.exchange(&SLOT);
        assert_eq!(original.0.len(), 1);
        assert_eq!(original.0.as_ptr(), ptr);
    }

    #[test]
    fn exclusive_reduction_keeps_semantic_inputs_until_the_action() {
        let mut pool = NodePool::<DummyData, u16>::default();
        let node = pool.new_node();
        push_entry(&mut pool, node, 1, 10);
        push_entry(&mut pool, node, 2, 20);
        pool.node_mut(node).sub_offset = 1;
        let data = pool.node(node).data_stack.as_ptr();
        assert_eq!(pool.prepare_reduce_node(node, 1, 1, true), node);
        let top = pool.node(node);
        assert_eq!(top.state_stack, [1]);
        assert_eq!(top.sub_offset, 0);
        assert_eq!(top.data_stack.as_ptr(), data);
        assert_eq!(top.data_stack[1].0, 20);
        assert_eq!(top.location_stack.len(), 2);
        #[cfg(feature = "tree")]
        assert_eq!(top.tree_stack.len(), 2);
    }

    #[test]
    fn spanning_reduction_moves_only_exclusive_inputs_and_reuses_buffers() {
        for shared in [false, true] {
            let mut pool = NodePool::<DummyData, u16>::default();
            let root = pool.new_node();
            let leaf = pool.new_node_with_capacity(8);
            pool.add_child(root, leaf);
            push_entry(&mut pool, root, 1, 10);
            push_entry(&mut pool, root, 2, 20);
            push_entry(&mut pool, leaf, 3, 30);
            let original = pool.node(leaf).data_stack.as_ptr();
            if shared {
                pool.pin_node(leaf);
            }
            let dst = pool.prepare_reduce_node(leaf, 2, 2, true);
            let out = pool.node(dst);
            assert_eq!(out.location_stack.len(), out.data_stack.len());
            #[cfg(feature = "tree")]
            assert_eq!(out.tree_stack.len(), out.data_stack.len());
            if shared {
                assert_eq!(out.data_stack, [DummyData(20), DummyData(30)]);
                assert_eq!(pool.node(leaf).data_stack, [DummyData(30)]);
                assert_eq!(pool.node(leaf).data_stack.as_ptr(), original);
                pool.debug_check([leaf, dst], [leaf]);
            } else {
                assert_eq!(out.state_stack, [1]);
                assert_eq!(
                    out.data_stack,
                    [DummyData(10), DummyData(20), DummyData(30)]
                );
                assert!(!pool.node_is_live(leaf));
                let recycled = pool.new_node();
                assert_eq!(pool.node(recycled).data_stack.as_ptr(), original);
                pool.debug_check([dst, recycled], []);
            }
        }
    }

    #[test]
    fn tail_node_recycling_retains_vec_capacities_and_o1_liveness() {
        let mut pool = NodePool::<DummyData, u16>::default();
        let root = pool.new_node_with_capacity(16);
        let child = pool.new_node_with_capacity(32);
        pool.add_child(root, child);
        push_entry(&mut pool, child, 1, 10);
        push_entry(&mut pool, child, 2, 20);
        assert!(pool.node_is_live(root));
        assert!(pool.node_is_live(child));
        pool.debug_check([child], []);

        let state_cap = pool.node(child).state_stack.capacity();
        let data_cap = pool.node(child).data_stack.capacity();
        let loc_cap = pool.node(child).location_stack.capacity();
        #[cfg(feature = "tree")]
        let tree_cap = pool.node(child).tree_stack.capacity();
        assert!(state_cap >= 32);

        // Tail node is recycled rather than popped, retaining its heap buffers.
        let parent = pool.free_exclusive_node(child);
        assert_eq!(parent, Some(root));
        assert!(!pool.node_is_live(child));
        assert_eq!(pool.nodes.len(), 2);
        assert_eq!(pool.free_head, Some(child));
        pool.debug_check([root], []);

        let reused = pool.new_node();
        assert_eq!(reused, child);
        assert!(pool.node_is_live(reused));
        assert!(pool.node(reused).state_stack.is_empty());
        assert!(pool.node(reused).data_stack.is_empty());
        assert!(pool.node(reused).location_stack.is_empty());
        #[cfg(feature = "tree")]
        assert!(pool.node(reused).tree_stack.is_empty());
        assert!(pool.node(reused).state_stack.capacity() >= state_cap);
        assert!(pool.node(reused).data_stack.capacity() >= data_cap);
        assert!(pool.node(reused).location_stack.capacity() >= loc_cap);
        #[cfg(feature = "tree")]
        assert!(pool.node(reused).tree_stack.capacity() >= tree_cap);
        pool.add_child(root, reused);
        pool.debug_check([reused], []);
    }

    #[test]
    fn intrusive_child_list_detach_and_subtree_removal() {
        let mut pool = NodePool::<DummyData, u16>::default();
        let root = pool.new_node();
        let c1 = pool.new_node();
        let c2 = pool.new_node();
        let c3 = pool.new_node();
        let c2a = pool.new_node();
        let c2b = pool.new_node();
        pool.add_child(root, c1);
        pool.add_child(root, c2);
        pool.add_child(root, c3);
        pool.add_child(c2, c2a);
        pool.add_child(c2, c2b);
        pool.debug_check([c1, c2a, c2b, c3], []);

        // Clone preserves live flags, intrusive links, and passes debug_check.
        let mut cloned = pool.clone();
        cloned.debug_check([c1, c2a, c2b, c3], []);

        // Remove middle subtree `c2` (cascades to free `c2a`, `c2b`, and `c2`, leaving `c1` and `c3`).
        pool.release_node_recursive(c2a);
        pool.release_node_recursive(c2b);
        assert!(!pool.node_is_live(c2));
        assert!(!pool.node_is_live(c2a));
        assert!(!pool.node_is_live(c2b));
        assert!(pool.node_is_live(root));
        assert!(pool.node_is_live(c1));
        assert!(pool.node_is_live(c3));
        pool.debug_check([c1, c3], []);

        // Removing an already-dead node is an O(1) no-op.
        pool.release_node_recursive(c2);
        pool.debug_check([c1, c3], []);

        // A pinned descendant keeps the shared prefix alive.
        cloned.pin_node(c2a);
        cloned.release_node_recursive(c2a);
        cloned.release_node_recursive(c2b);
        assert!(cloned.node_is_live(c2a));
        assert_eq!(cloned.node(c2a).parent, Some(c2));
        assert!(!cloned.node_is_live(c2b));
        assert!(cloned.node_is_live(c2));
        cloned.debug_check([c1, c3, c2a], [c2a]);
        cloned.unpin_node(c2a);
        cloned.release_node_recursive(c2a);
        cloned.debug_check([c1, c3], []);
    }

    #[test]
    fn prepare_reduce_node_split_maintains_intrusive_child_list() {
        let mut pool = NodePool::<DummyData, u16>::default();
        let root = pool.new_node();
        let mid = pool.new_node();
        let sibling = pool.new_node();
        pool.add_child(root, mid);
        pool.add_child(root, sibling);
        push_entry(&mut pool, mid, 1, 1);
        push_entry(&mut pool, mid, 2, 2);
        push_entry(&mut pool, mid, 3, 3);
        pool.pin_node(mid);
        pool.debug_check([mid, sibling], [mid]);

        // Split `mid` at offset 1 (reduce_token_count = 2 out of 3).
        let reduced = pool.prepare_reduce_node(mid, 2, 2, true);
        pool.debug_check([mid, reduced, sibling], [mid]);
        assert_eq!(
            pool.node(reduced).data_stack,
            vec![DummyData(2), DummyData(3)]
        );
        assert_eq!(pool.node(mid).data_stack, vec![DummyData(2), DummyData(3)]);
        let split_parent = pool.node(mid).parent.unwrap();
        assert_eq!(pool.node(reduced).parent, Some(split_parent));
        assert_eq!(pool.node(split_parent).parent, Some(root));
        assert_eq!(pool.node(split_parent).data_stack, vec![DummyData(1)]);
    }
}
