use std::fmt::Debug;
use std::fmt::Display;
use std::ops::Deref;
use std::ops::DerefMut;

use termtree::Tree as TermTree;

use crate::TerminalSymbol;
use crate::parser::nonterminal::NonTerminal;
use crate::parser::nonterminal::NonTerminalType;

/// Tree represention of single non-terminal token.
/// User must enable feature `tree` to use this.
#[derive(Clone)]
pub struct TreeNonTerminal<Term, NonTerm, A: alloc::alloc::Allocator + Copy = alloc::alloc::Global>
{
    /// non terminal symbol that this tree reduced to
    pub nonterm: NonTerm,

    /// children of this token consumed by reduction
    pub tokens: Vec<Tree<Term, NonTerm, A>, A>,
}

impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy> Drop for TreeNonTerminal<Term, NonTerm, A> {
    fn drop(&mut self) {
        // Traverse a deep tree without recursion or a second work stack.
        // The slot freed by popping the first child stores the suspended
        // parent vector. A link is always slot zero of a non-root vector.
        if self.tokens.is_empty() {
            return;
        }
        let a = *self.tokens.allocator();
        let mut stack = core::mem::replace(&mut self.tokens, Vec::new_in(a));
        let mut depth = 0usize;
        while let Some(mut item) = stack.pop() {
            if depth != 0 && stack.is_empty() {
                let Tree::Packed(parent) = item else {
                    unreachable!()
                };
                stack = parent;
                depth -= 1;
                continue;
            }
            loop {
                let children = match &mut item {
                    Tree::NonTerminal(nt) => &mut nt.tokens,
                    Tree::Packed(v) => v,
                    Tree::Terminal(_) => break,
                };
                let Some(first) = children.pop() else { break };
                let parent = core::mem::replace(
                    &mut stack,
                    core::mem::replace(children, Vec::new_in(*children.allocator())),
                );
                let last = stack.len();
                stack.push(Tree::Packed(parent));
                stack.swap(0, last);
                depth += 1;
                item = first;
            }
        }
    }
}

impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy> TreeNonTerminal<Term, NonTerm, A> {
    pub fn new(nonterm: NonTerm, tokens: Vec<Tree<Term, NonTerm, A>, A>) -> Self {
        Self { nonterm, tokens }
    }

    /// convert this tree to termtree::Tree using Display trait
    pub(crate) fn to_term_tree<D: Display + From<&'static str>>(
        &self,
        term_to_display: &impl Fn(&TerminalSymbol<Term>) -> D,
        nonterm_to_display: &impl Fn(&NonTerm) -> D,
    ) -> Vec<TermTree<D>>
    where
        NonTerm: NonTerminal,
    {
        // Manually configure the format for the auto-generated non-teminals.
        // for example, one or more repetitions A+ will be implemented as left recursion,
        // but we want to display the tree as flat array.
        let nonterm_name = nonterm_to_display(&self.nonterm);
        match self.nonterm.nonterm_type() {
            // normal tree
            None
            | Some(NonTerminalType::Augmented)
            | Some(NonTerminalType::Error)
            | Some(NonTerminalType::Group) => {
                let tree = TermTree::new(nonterm_name);
                vec![
                    tree.with_leaves(
                        self.tokens.iter().flat_map(|token| {
                            token.to_term_tree(term_to_display, nonterm_to_display)
                        }),
                    ),
                ]
            }

            // remove parent, directly add children
            Some(NonTerminalType::TerminalSet) => self
                .tokens
                .iter()
                .flat_map(|token| token.to_term_tree(term_to_display, nonterm_to_display))
                .collect(),

            // remove left/right recursion, make it to flat array
            Some(NonTerminalType::Star) | Some(NonTerminalType::Plus) => {
                let tree = TermTree::new(nonterm_name);
                let tree = if self.tokens.is_empty() {
                    tree
                } else {
                    let plus = self.tokens[0]
                        .to_term_tree(term_to_display, nonterm_to_display)
                        .into_iter()
                        .next()
                        .unwrap();
                    // A separated list may end with one explicit separator.
                    tree.with_leaves(plus.leaves.into_iter().chain(
                        self.tokens[1..].iter().flat_map(|token| {
                            token.to_term_tree(term_to_display, nonterm_to_display)
                        }),
                    ))
                };
                vec![tree]
            }
            // remove left/right recursion, make it to flat array
            Some(NonTerminalType::PlusLeft) => {
                let tree = TermTree::new(nonterm_name);
                let tree = match self.tokens.len() {
                    1 => {
                        let child = self.tokens[0]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        tree.with_leaves([child])
                    }
                    2 => {
                        let mut child_list = self.tokens[0]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap()
                            .leaves;
                        let child = self.tokens[1]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        child_list.push(child);
                        tree.with_leaves(child_list)
                    }
                    3 => {
                        let mut child_list = self.tokens[0]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap()
                            .leaves;
                        let separator = self.tokens[1]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        let child = self.tokens[2]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        child_list.push(separator);
                        child_list.push(child);
                        tree.with_leaves(child_list)
                    }
                    _ => {
                        unreachable!("PlusLeft length of child: {}", self.tokens.len())
                    }
                };
                vec![tree]
            }
            // remove left/right recursion, make it to flat array
            Some(NonTerminalType::PlusRight) => {
                let tree = TermTree::new(nonterm_name);
                let tree = match self.tokens.len() {
                    1 => {
                        let child = self.tokens[0]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        tree.with_leaves([child])
                    }
                    2 => {
                        let child = self.tokens[0]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        let mut child_list = self.tokens[1]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap()
                            .leaves;
                        let mut children = vec![child];
                        children.append(&mut child_list);

                        tree.with_leaves(children)
                    }
                    3 => {
                        // with separator
                        let child = self.tokens[0]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        let separator = self.tokens[1]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap();
                        let mut child_list = self.tokens[2]
                            .to_term_tree(term_to_display, nonterm_to_display)
                            .into_iter()
                            .next()
                            .unwrap()
                            .leaves;
                        let mut children = vec![child];
                        children.push(separator);
                        children.append(&mut child_list);

                        tree.with_leaves(children)
                    }
                    _ => {
                        unreachable!("PlusRight length of child: {}", self.tokens.len())
                    }
                };
                vec![tree]
            }
            // remove left/right recursion, make it to flat array
            Some(NonTerminalType::Optional) => {
                let tree = TermTree::new(nonterm_name);
                let tree =
                    if self.tokens.is_empty() {
                        tree
                    } else {
                        tree.with_leaves(self.tokens.iter().flat_map(|token| {
                            token.to_term_tree(term_to_display, nonterm_to_display)
                        }))
                    };
                vec![tree]
            }

            // show the literal directly
            Some(NonTerminalType::LiteralString) => {
                let tree = TermTree::new(nonterm_name);
                vec![tree]
            }
        }
    }
}

/// Tree representation of single token.
/// User must enable feature `tree` to use this.
#[derive(Clone)]
pub enum Tree<Term, NonTerm, A: alloc::alloc::Allocator + Copy = alloc::alloc::Global> {
    Terminal(TerminalSymbol<Term>),
    NonTerminal(TreeNonTerminal<Term, NonTerm, A>),
    /// Alternative reductions of one symbol and span. Each child is a
    /// complete derivation, including alternatives discarded by the action.
    Packed(Vec<Self, A>),
}

impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy> Tree<Term, NonTerm, A> {
    pub(crate) fn try_copy(&self) -> crate::parser::allocation::AllocResult<Self>
    where
        Term: Clone,
        NonTerm: Clone,
    {
        use crate::parser::allocation::CheckedVec;
        let a = match self {
            Self::Terminal(t) => return Ok(Self::Terminal(t.clone())),
            Self::NonTerminal(n) => *n.tokens.allocator(),
            Self::Packed(v) => *v.allocator(),
        };
        // An explicit traversal also permits failure while copying a deep
        // tree. Each constructed subtree already owns its children.
        let mut pending = Vec::new_in(a);
        let mut built = Vec::new_in(a);
        pending.push_checked((self, false))?;
        while let Some((t, visited)) = pending.pop() {
            let children = match t {
                Self::Terminal(t) => {
                    built.push_checked(Self::Terminal(t.clone()))?;
                    continue;
                }
                Self::NonTerminal(n) => &n.tokens,
                Self::Packed(v) => v,
            };
            if !visited {
                pending.push_checked((t, true))?;
                for child in children.iter().rev() {
                    pending.push_checked((child, false))?;
                }
            } else {
                let at = built.len() - children.len();
                let mut out = Vec::new_in(a);
                out.try_reserve_exact(children.len())?;
                crate::parser::nondeterministic::storage::move_suffix(&mut built, &mut out, at)?;
                built.push_checked(match t {
                    Self::NonTerminal(n) => Self::new_nonterminal(n.nonterm.clone(), out),
                    _ => Self::Packed(out),
                })?;
            }
        }
        Ok(built.pop().unwrap())
    }
    pub fn new_terminal(term: TerminalSymbol<Term>) -> Self {
        Tree::Terminal(term)
    }
    pub fn new_nonterminal(nonterm: NonTerm, tokens: Vec<Tree<Term, NonTerm, A>, A>) -> Self {
        Tree::NonTerminal(TreeNonTerminal::new(nonterm, tokens))
    }

    /// convert this tree to termtree::Tree using Display trait
    pub(crate) fn to_term_tree<D: Display + From<&'static str>>(
        &self,
        term_to_display: &impl Fn(&TerminalSymbol<Term>) -> D,
        nonterm_to_display: &impl Fn(&NonTerm) -> D,
    ) -> Vec<TermTree<D>>
    where
        NonTerm: NonTerminal,
    {
        match self {
            // A repetition consumes one tree per element when flattening.
            // Keep the entire set of alternatives under one visible root.
            Tree::Packed(alternatives) => vec![
                TermTree::new(D::from("Packed")).with_leaves(
                    alternatives
                        .iter()
                        .flat_map(|tree| tree.to_term_tree(term_to_display, nonterm_to_display)),
                ),
            ],
            Tree::Terminal(term) => vec![TermTree::new(term_to_display(term))],
            Tree::NonTerminal(nonterm) => nonterm.to_term_tree(term_to_display, nonterm_to_display),
        }
    }
}

impl<Term: Display, NonTerm: NonTerminal, A: alloc::alloc::Allocator + Copy> Display
    for Tree<Term, NonTerm, A>
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let child = self.to_term_tree(&|term| term.to_string(), &|nonterm| {
            nonterm.as_str().to_string()
        });
        write!(
            f,
            "{}",
            TermTree::new("Tree".to_string()).with_leaves(child)
        )
    }
}
impl<Term: Debug, NonTerm: NonTerminal, A: alloc::alloc::Allocator + Copy> Debug
    for Tree<Term, NonTerm, A>
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let child = self.to_term_tree(&|term| format!("{:?}", term), &|nonterm| {
            nonterm.as_str().to_string()
        });
        write!(
            f,
            "{}",
            TermTree::new("Tree".to_string()).with_leaves(child)
        )
    }
}

/// List of [`Tree`]
#[derive(Clone)]
pub struct TreeList<Term, NonTerm, A: alloc::alloc::Allocator + Copy = alloc::alloc::Global> {
    pub trees: Vec<Tree<Term, NonTerm, A>, A>,
}
impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy> Deref for TreeList<Term, NonTerm, A> {
    type Target = Vec<Tree<Term, NonTerm, A>, A>;
    fn deref(&self) -> &Self::Target {
        &self.trees
    }
}
impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy> DerefMut for TreeList<Term, NonTerm, A> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.trees
    }
}
impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy> TreeList<Term, NonTerm, A> {
    /// create new empty tree list
    pub fn new() -> Self
    where
        A: Default,
    {
        Self {
            trees: Vec::new_in(Default::default()),
        }
    }
}
impl<Term: Display, NonTerm: NonTerminal, A: alloc::alloc::Allocator + Copy> Display
    for TreeList<Term, NonTerm, A>
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let tree =
            TermTree::new("TreeList".to_string()).with_leaves(self.trees.iter().flat_map(|tree| {
                tree.to_term_tree(&|term| term.to_string(), &|nonterm| {
                    nonterm.as_str().to_string()
                })
            }));
        write!(f, "{}", tree)
    }
}
impl<Term: Debug, NonTerm: NonTerminal, A: alloc::alloc::Allocator + Copy> Debug
    for TreeList<Term, NonTerm, A>
{
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let tree =
            TermTree::new("TreeList".to_string()).with_leaves(self.trees.iter().flat_map(|tree| {
                tree.to_term_tree(&|term| format!("{:?}", term), &|nonterm| {
                    nonterm.as_str().to_string()
                })
            }));
        write!(f, "{}", tree)
    }
}
impl<Term, NonTerm, A: alloc::alloc::Allocator + Copy + Default> Default
    for TreeList<Term, NonTerm, A>
{
    /// create new empty tree list
    fn default() -> Self {
        Self::new()
    }
}
