use crate::parser::semantic_value::SemanticValue;
use crate::parser::table::Index;

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub(crate) struct NodeId(usize);

impl NodeId {
    pub(crate) fn new(index: usize) -> Self {
        NodeId(index)
    }

    pub(crate) fn index(self) -> usize {
        self.0
    }
}

/// A segment of one deterministic subpath in the GLR graph-structured stack.
///
/// A full nondeterministic parse path is represented by walking from an active
/// leaf node through its parent links. Each `Node` stores a maximal contiguous
/// LR stack segment that can still be handled deterministically. Splitting a
/// path creates new nodes only at branch points, so grammars that do not branch
/// keep memory usage and stack operations close to the deterministic parser.
#[derive(Clone)]
pub struct Node<Data: SemanticValue, StateIndex> {
    pub(super) parent: Option<NodeId>,

    pub(super) child_count: usize,

    /// Number of DFS checkpoints currently pinning this node as an immutable snapshot.
    ///
    /// In BFS GLR this is always `0`. In DFS GLR, pinning prevents the active branch from
    /// mutating or freeing this node in-place while an older checkpoint still references it.
    pub(super) checkpoint_refs: usize,

    pub(super) state_stack: Vec<StateIndex>,
    /// Offset cursor inside a compressed linear terminal-shift chain state (`0` for normal states
    /// and when freshly entering a chain state).
    pub(super) sub_offset: u16,
    pub(super) data_stack: Vec<Data>,
    pub(super) location_stack: Vec<Data::Location>,
    #[cfg(feature = "tree")]
    pub(super) tree_stack: Vec<crate::tree::Tree<Data::Term, Data::NonTerm>>,
}

impl<Data: SemanticValue, StateIndex> Default for Node<Data, StateIndex> {
    fn default() -> Self {
        Node {
            parent: None,
            child_count: 0,
            checkpoint_refs: 0,
            state_stack: Vec::new(),
            sub_offset: 0,
            data_stack: Vec::new(),
            location_stack: Vec::new(),
            #[cfg(feature = "tree")]
            tree_stack: Vec::new(),
        }
    }
}

impl<Data: SemanticValue, StateIndex> Node<Data, StateIndex> {
    /// Clear this node to `Default::default()`.
    pub fn clear(&mut self) {
        self.parent = None;
        self.child_count = 0;
        self.checkpoint_refs = 0;
        self.state_stack.clear();
        self.sub_offset = 0;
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
            child_count: 0,
            checkpoint_refs: 0,
            state_stack: Vec::with_capacity(capacity),
            sub_offset: 0,
            data_stack: Vec::with_capacity(capacity),
            location_stack: Vec::with_capacity(capacity),
            #[cfg(feature = "tree")]
            tree_stack: Vec::with_capacity(capacity),
        }
    }
    pub fn reserve(&mut self, additional: usize) {
        self.state_stack.reserve(additional);
        self.data_stack.reserve(additional);
        self.location_stack.reserve(additional);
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

/// Arena pool storing parent-linked stack segments shared by BFS and DFS GLR contexts.
pub(super) struct NodePool<Data: SemanticValue, StateIndex> {
    pub(super) nodes: Vec<Node<Data, StateIndex>>,
    pub(super) empty_indices: Vec<NodeId>,
}

impl<Data: SemanticValue, StateIndex> Default for NodePool<Data, StateIndex> {
    fn default() -> Self {
        NodePool {
            nodes: Vec::new(),
            empty_indices: Vec::new(),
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
            empty_indices: self.empty_indices.clone(),
        }
    }
}

impl<Data: SemanticValue, StateIndex> NodePool<Data, StateIndex> {
    pub(super) fn clear(&mut self) {
        self.nodes.clear();
        self.empty_indices.clear();
    }

    pub(super) fn node(&self, node: NodeId) -> &Node<Data, StateIndex> {
        debug_assert!(
            !self.empty_indices.contains(&node) && node.index() < self.nodes.len(),
            "accessed invalid or freed node {:?}",
            node
        );
        &self.nodes[node.index()]
    }

    pub(super) fn node_mut(&mut self, node: NodeId) -> &mut Node<Data, StateIndex> {
        debug_assert!(
            !self.empty_indices.contains(&node) && node.index() < self.nodes.len(),
            "accessed invalid or freed node {:?}",
            node
        );
        &mut self.nodes[node.index()]
    }

    pub(super) fn node_is_live(&self, node: NodeId) -> bool {
        node.index() < self.nodes.len() && !self.empty_indices.contains(&node)
    }

    pub(super) fn new_node_with_capacity(&mut self, capacity: usize) -> NodeId {
        if let Some(idx) = self.empty_indices.pop() {
            self.node_mut(idx).reserve(capacity);
            idx
        } else {
            let idx = NodeId::new(self.nodes.len());
            self.nodes.push(Node::with_capacity(capacity));
            idx
        }
    }

    pub(super) fn new_node(&mut self) -> NodeId {
        if let Some(idx) = self.empty_indices.pop() {
            idx
        } else {
            let idx = NodeId::new(self.nodes.len());
            self.nodes.push(Node::default());
            idx
        }
    }

    pub(super) fn add_child(&mut self, parent: NodeId, child: NodeId) {
        debug_assert!(self.node(child).parent.is_none());
        self.node_mut(parent).child_count += 1;
        self.node_mut(child).parent = Some(parent);
    }

    pub(super) fn pin_node(&mut self, node: NodeId) {
        self.node_mut(node).checkpoint_refs += 1;
    }

    pub(super) fn unpin_node(&mut self, node: NodeId) {
        let node_ = self.node_mut(node);
        debug_assert!(node_.checkpoint_refs > 0);
        node_.checkpoint_refs -= 1;
    }

    /// Decrement a checkpoint reference and free any newly unreferenced tail chain.
    pub(super) fn unpin_and_release(&mut self, node: NodeId) {
        self.unpin_node(node);
        self.release_node_recursive(node);
    }

    fn free_exclusive_node(&mut self, node: NodeId) -> Option<NodeId> {
        debug_assert!(self.node(node).is_exclusive());
        let parent = self.node(node).parent;
        if node.index() == self.nodes.len() - 1 {
            self.nodes.pop();
        } else {
            self.node_mut(node).clear();
            self.empty_indices.push(node);
        }
        if let Some(parent) = parent {
            let parent_node = self.node_mut(parent);
            debug_assert!(parent_node.child_count > 0);
            parent_node.child_count -= 1;
        }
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

    pub(super) fn try_remove_node(&mut self, node: NodeId) -> Option<NodeId> {
        let node_ = self.node_mut(node);
        let parent = node_.parent;

        if node_.is_exclusive() {
            if node.index() == self.nodes.len() - 1 {
                self.nodes.pop();
            } else {
                self.node_mut(node).clear();
                self.empty_indices.push(node);
            }
        } else {
            node_.parent = None;
        }

        if let Some(parent) = parent {
            let parent_node = self.node_mut(parent);
            parent_node.child_count -= 1;
        }
        parent
    }

    pub(super) fn try_remove_node_recursive(&mut self, mut node: NodeId) -> Option<NodeId> {
        loop {
            let parent = self.try_remove_node(node);
            if let Some(parent) = parent {
                if self.node(parent).is_exclusive() {
                    node = parent;
                    continue;
                }
            }
            break parent;
        }
    }

    pub(super) fn try_remove_node_subtree_recursive(&mut self, node: NodeId) -> Option<NodeId> {
        let children = self
            .nodes
            .iter()
            .enumerate()
            .filter_map(|(idx, child)| {
                let child_id = NodeId::new(idx);
                if !self.empty_indices.contains(&child_id) && child.parent == Some(node) {
                    Some(child_id)
                } else {
                    None
                }
            })
            .collect::<Vec<_>>();

        for child in children {
            self.try_remove_node_subtree_recursive(child);
        }

        if self.node_is_live(node) {
            self.try_remove_node_recursive(node)
        } else {
            None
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
        let node = self.node(node_idx);
        if reduce_token_count <= node.len() {
            let i = node.len() - reduce_token_count;

            if can_reuse_node_for_reduce && node.is_exclusive() {
                let node = self.node_mut(node_idx);
                node.state_stack.truncate(i);
                node.sub_offset = 0;
                node_idx
            } else {
                let parent = node.parent;

                if i == 0 {
                    let node_data_stack = node.data_stack.clone();
                    let node_location_stack = node.location_stack.clone();
                    #[cfg(feature = "tree")]
                    let node_tree_stack = node.tree_stack.clone();

                    let new_node_idx = self.new_node_with_capacity(capacity);
                    if let Some(parent) = parent {
                        self.add_child(parent, new_node_idx);
                    }
                    let new_node = self.node_mut(new_node_idx);
                    new_node.data_stack = node_data_stack;
                    new_node.location_stack = node_location_stack;
                    #[cfg(feature = "tree")]
                    {
                        new_node.tree_stack = node_tree_stack;
                    }

                    new_node_idx
                } else if i == node.len() {
                    let new_node_idx = self.new_node_with_capacity(capacity);
                    self.add_child(node_idx, new_node_idx);
                    new_node_idx
                } else {
                    // Split `node_idx` into `new_parent[..i] <- node_idx[i..]` so existing
                    // children and checkpoints pointing to `node_idx` keep seeing the full
                    // logical stack while `new_node` clones only the popped `[i..]` suffix.
                    let new_parent = self.new_node();
                    let node = self.node_mut(node_idx);

                    let mut parent_data_stack = node.data_stack.split_off(i);
                    let mut parent_state_stack = node.state_stack.split_off(i);
                    let mut parent_location_stack = node.location_stack.split_off(i);
                    #[cfg(feature = "tree")]
                    let mut parent_tree_stack = node.tree_stack.split_off(i);

                    std::mem::swap(&mut parent_data_stack, &mut node.data_stack);
                    std::mem::swap(&mut parent_state_stack, &mut node.state_stack);
                    std::mem::swap(&mut parent_location_stack, &mut node.location_stack);
                    #[cfg(feature = "tree")]
                    std::mem::swap(&mut parent_tree_stack, &mut node.tree_stack);

                    let node_data_stack = node.data_stack.clone();
                    let node_location_stack = node.location_stack.clone();
                    #[cfg(feature = "tree")]
                    let node_tree_stack = node.tree_stack.clone();

                    let parent_node = self.node_mut(new_parent);
                    parent_node.data_stack = parent_data_stack;
                    parent_node.state_stack = parent_state_stack;
                    parent_node.location_stack = parent_location_stack;
                    #[cfg(feature = "tree")]
                    {
                        parent_node.tree_stack = parent_tree_stack;
                    }

                    if let Some(parent) = parent {
                        self.node_mut(node_idx).parent = None;
                        self.node_mut(parent).child_count -= 1;

                        self.add_child(parent, new_parent);
                    }
                    self.add_child(new_parent, node_idx);

                    let new_node = self.new_node_with_capacity(capacity);
                    self.add_child(new_parent, new_node);
                    {
                        let new_node = self.node_mut(new_node);
                        new_node.data_stack = node_data_stack;
                        new_node.location_stack = node_location_stack;
                        #[cfg(feature = "tree")]
                        {
                            new_node.tree_stack = node_tree_stack;
                        }
                    }

                    new_node
                }
            }
        } else {
            let len = node.len();
            let parent = node.parent;
            let node_stack = if can_reuse_node_for_reduce && node.is_exclusive() {
                let node = self.node_mut(node_idx);
                let node_data_stack = std::mem::take(&mut node.data_stack);
                let node_location_stack = std::mem::take(&mut node.location_stack);
                #[cfg(feature = "tree")]
                let node_tree_stack = std::mem::take(&mut node.tree_stack);

                self.free_exclusive_node(node_idx);

                #[cfg(feature = "tree")]
                let ret = (node_data_stack, node_location_stack, node_tree_stack);

                #[cfg(not(feature = "tree"))]
                let ret = (node_data_stack, node_location_stack);

                ret
            } else {
                let node_data_stack = node.data_stack.clone();
                let node_location_stack = node.location_stack.clone();
                #[cfg(feature = "tree")]
                let node_tree_stack = node.tree_stack.clone();

                #[cfg(feature = "tree")]
                let ret = (node_data_stack, node_location_stack, node_tree_stack);

                #[cfg(not(feature = "tree"))]
                let ret = (node_data_stack, node_location_stack);

                ret
            };

            #[cfg(feature = "tree")]
            let (mut node_data_stack, mut node_location_stack, mut node_tree_stack) = node_stack;
            #[cfg(not(feature = "tree"))]
            let (mut node_data_stack, mut node_location_stack) = node_stack;

            let reduce_node_idx = self.prepare_reduce_node(
                parent.unwrap(),
                reduce_token_count - len,
                capacity,
                can_reuse_node_for_reduce,
            );
            let reduce_node = self.node_mut(reduce_node_idx);
            reduce_node.data_stack.append(&mut node_data_stack);
            reduce_node.location_stack.append(&mut node_location_stack);
            #[cfg(feature = "tree")]
            reduce_node.tree_stack.append(&mut node_tree_stack);

            reduce_node_idx
        }
    }

    /// Verify that all live nodes are reachable from `roots`, no freed node is reachable,
    /// `child_count` matches live parent links, and `checkpoint_refs` matches `checkpoint_nodes`.
    pub(super) fn debug_check(
        &self,
        roots: impl IntoIterator<Item = NodeId>,
        checkpoint_nodes: impl IntoIterator<Item = NodeId>,
    ) {
        let mut active_nodes = std::collections::BTreeSet::new();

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
            if self.empty_indices.contains(&node) {
                if active_nodes.contains(&node) {
                    panic!("empty node {} is in active nodes", node.index());
                }
                continue;
            } else {
                if !active_nodes.contains(&node) {
                    panic!("node {} is not in active nodes", node.index());
                }
                active_nodes.remove(&node);
                if let Some(parent) = node_data.parent {
                    expected_child_counts[parent.index()] += 1;
                }
            }
        }
        if !active_nodes.is_empty() {
            panic!("active nodes are not empty: {:?}", active_nodes);
        }

        for (idx, node_data) in self.nodes.iter().enumerate() {
            let node = NodeId::new(idx);
            if self.empty_indices.contains(&node) {
                continue;
            }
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
        }
    }
}

impl<Data: SemanticValue, StateIndex: Index> NodePool<Data, StateIndex> {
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
