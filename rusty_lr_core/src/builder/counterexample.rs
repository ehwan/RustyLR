use std::collections::{BTreeMap, BTreeSet, VecDeque};
use std::hash::Hash;

use crate::TerminalSymbol;
use crate::hash::HashSet;
use crate::production::{LR0ItemRef, ShiftReduceOrder};
use crate::symbol::Symbol;

use super::lookahead::{Analysis, Diagnosis};
use super::{ConfirmedAmbiguity, Grammar, State};

/// Maximum number of counterexamples collected per conflict group.
pub(crate) const MAX_COUNTEREXAMPLES_PER_CONFLICT: usize = 3;
/// Maximum number of shared symbols shifted after the conflict point during product BFS.
const MAX_SEARCH_DEPTH: usize = 7;
/// Maximum number of `(stack1, stack2)` pairs expanded per conflict pair search.
const MAX_EXPANDED_PAIRS: usize = 350;
/// Bound pair searches per group independently of the number of displayed examples.
const MAX_ACTION_PAIRS: usize = 32;
/// Maximum number of reduction-closure variants kept per side at one BFS step.
const MAX_CLOSURE_VARIANTS: usize = 16;
/// Maximum number of expected next terminals collected for a lookahead conflict report.
const MAX_LOOKAHEAD_TERMS: usize = 6;

/// Identifies which parser action a branch took at a conflict point.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum ConflictAction {
    Shift {
        /// Production indices whose items shift the lookahead terminal.
        shift_rules: Vec<usize>,
    },
    Reduce {
        production_idx: usize,
    },
}

/// Tree representation of a sentential parse fragment constructed during counterexample search.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum DerivationTree<Term, NonTerm> {
    /// A leaf symbol (either a terminal or an unexpanded non-terminal placeholder).
    Symbol(Symbol<Term, NonTerm>),
    /// A reduction `lhs -> children` applied along a branch.
    Reduced {
        production_idx: usize,
        lhs: NonTerm,
        children: Vec<DerivationTree<Term, NonTerm>>,
    },
}

impl<Term, NonTerm> DerivationTree<Term, NonTerm> {
    /// Collect all visible leaf symbols (skipping internal `VirtualStart` markers).
    pub fn collect_leaves<T>(&self, out: &mut Vec<Symbol<TerminalSymbol<T>, NonTerm>>)
    where
        Term: Copy + Into<TerminalSymbol<T>>,
        NonTerm: Copy,
    {
        match self {
            DerivationTree::Symbol(sym) => match *sym {
                Symbol::Terminal(t) => {
                    let ts: TerminalSymbol<T> = t.into();
                    if !matches!(ts, TerminalSymbol::VirtualStart(_)) {
                        out.push(Symbol::Terminal(ts));
                    }
                }
                Symbol::NonTerminal(nt) => out.push(Symbol::NonTerminal(nt)),
            },
            DerivationTree::Reduced { children, .. } => {
                for child in children {
                    child.collect_leaves(out);
                }
            }
        }
    }

    fn format_node<FT, FN>(
        &self,
        fmt_term: &FT,
        fmt_nonterm: &FN,
        is_root: bool,
        labeled: bool,
    ) -> Option<String>
    where
        Term: Copy,
        NonTerm: Copy,
        FT: Fn(Term) -> Option<String>,
        FN: Fn(NonTerm) -> String,
    {
        match self {
            DerivationTree::Symbol(Symbol::Terminal(t)) => fmt_term(*t),
            DerivationTree::Symbol(Symbol::NonTerminal(nt)) => Some(fmt_nonterm(*nt)),
            DerivationTree::Reduced { lhs, children, .. } => {
                let parts: Vec<String> = children
                    .iter()
                    .filter_map(|child| child.format_node(fmt_term, fmt_nonterm, false, labeled))
                    .collect();

                if parts.is_empty() {
                    Some(format!("{}(ε)", fmt_nonterm(*lhs)))
                } else if parts.len() == 1 {
                    Some(format!("{}({})", fmt_nonterm(*lhs), parts[0]))
                } else {
                    let inner = parts.join(" ");
                    if labeled {
                        Some(format!("{}({})", fmt_nonterm(*lhs), inner))
                    } else if is_root {
                        Some(inner)
                    } else {
                        Some(format!("({inner})"))
                    }
                }
            }
        }
    }
}

/// Format two competing derivation forest views into concise, contrasting strings.
///
/// Automatically strips shared outer unary wrappers when doing so keeps the two views distinct,
/// and upgrades from concise parenthesized grouping to LHS-labeled grouping if plain grouping
/// would render identically (e.g. `A(id id)` vs `B(id id)`).
pub fn format_derivation_pair<Term, NonTerm, FT, FN>(
    tree1: &[DerivationTree<Term, NonTerm>],
    tree2: &[DerivationTree<Term, NonTerm>],
    fmt_term: FT,
    fmt_nonterm: FN,
) -> (String, String)
where
    Term: Copy + PartialEq,
    NonTerm: Copy + PartialEq,
    FT: Fn(Term) -> Option<String>,
    FN: Fn(NonTerm) -> String,
{
    // Drop invisible marker leaves (e.g. `VirtualStart`) before deciding root status and wrapper peeling.
    let is_visible = |node: &DerivationTree<Term, NonTerm>| -> bool {
        match node {
            DerivationTree::Symbol(Symbol::Terminal(t)) => fmt_term(*t).is_some(),
            _ => true,
        }
    };
    let v1: Vec<&DerivationTree<Term, NonTerm>> = tree1.iter().filter(|n| is_visible(n)).collect();
    let v2: Vec<&DerivationTree<Term, NonTerm>> = tree2.iter().filter(|n| is_visible(n)).collect();

    let (mut s1, mut s2) = (v1, v2);
    // Peel identical outer single-child wrappers (e.g. both wrapped in `S(...)`) as long as
    // the inner subtrees remain distinct.
    while s1.len() == 1 && s2.len() == 1 {
        if let (
            DerivationTree::Reduced {
                lhs: lhs1,
                children: c1,
                ..
            },
            DerivationTree::Reduced {
                lhs: lhs2,
                children: c2,
                ..
            },
        ) = (s1[0], s2[0])
        {
            let vc1: Vec<&DerivationTree<Term, NonTerm>> =
                c1.iter().filter(|n| is_visible(n)).collect();
            let vc2: Vec<&DerivationTree<Term, NonTerm>> =
                c2.iter().filter(|n| is_visible(n)).collect();
            if lhs1 == lhs2 && vc1.len() == 1 && vc2.len() == 1 && vc1 != vc2 {
                s1 = vc1;
                s2 = vc2;
                continue;
            }
        }
        break;
    }

    let render = |forest: &[&DerivationTree<Term, NonTerm>], labeled: bool| -> String {
        let single_root = forest.len() == 1;
        forest
            .iter()
            .filter_map(|node| node.format_node(&fmt_term, &fmt_nonterm, single_root, labeled))
            .collect::<Vec<_>>()
            .join(" ")
    };

    let plain1 = render(&s1, false);
    let plain2 = render(&s2, false);
    if plain1 != plain2 {
        (plain1, plain2)
    } else {
        (render(&s1, true), render(&s2, true))
    }
}

/// Sufficient lookahead for the reported pair in one LR table cell.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct LookaheadBound {
    /// State in the analyzed automaton, before runtime table compression.
    pub state: usize,
    /// Includes the token on which the actions conflict.
    pub tokens: usize,
}

/// Concrete prefix recovered while confirming a conflict. A common accepting
/// continuation may have been proved without materializing the entire suffix.
/// Consumers must check both paths to acceptance before offering a replay.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct ReplayCandidate<T> {
    /// Includes the virtual start marker and at most one token past the merge.
    pub input: Vec<T>,
    /// A shift is None, a reduction is the production index in the analysis table.
    pub paths: [Vec<Option<usize>>; 2],
    /// State at the divergence before compression.
    pub state: usize,
}

/// Result of static counterexample analysis for a pair of conflicting parser actions.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub enum ConflictCounterexample<Term, NonTerm> {
    /// Both branches derive the same sentential form. For unresolved conflicts,
    /// the generator also checks a common accepting continuation.
    Ambiguous {
        /// Optional context outside the displayed fragment.
        #[cfg(feature = "diagnostic-replay")]
        replay: Option<Box<ReplayCandidate<Term>>>,
        /// Shared sentential form (visible leaves of both trees).
        example: Vec<Symbol<Term, NonTerm>>,
        /// Earlier of these two DFS actions, or the statically selected action.
        branch1_action: ConflictAction,
        /// Later of these two DFS actions, or the statically discarded action.
        branch2_action: ConflictAction,
        /// Derivation forest along branch 1.
        branch1_tree: Vec<DerivationTree<Term, NonTerm>>,
        /// Derivation forest along branch 2.
        branch2_tree: Vec<DerivationTree<Term, NonTerm>>,
        /// True when the two branches merged immediately without consuming any additional symbol.
        zero_token_merge: bool,
    },
    /// A lookahead example for this stack. The search did not find a shared parse.
    /// This does not establish a grammar-wide lookahead bound or unambiguity.
    LookaheadConflict {
        /// Visible symbols already on the parser stack before the conflict.
        prefix: Vec<Symbol<Term, NonTerm>>,
        /// The lookahead terminal where LR(1) cannot yet distinguish the branches.
        lookahead: Term,
        branch1_action: ConflictAction,
        branch2_action: ConflictAction,
        /// Shared terminals after the conflict token in this example.
        continuation: Vec<Term>,
        /// Representative next terminals for branch 1 after the continuation.
        branch1_next: Vec<Term>,
        /// Representative next terminals for branch 2 after the continuation.
        branch2_next: Vec<Term>,
        /// Covers all incoming stacks. Exactly one of bound, witness and unknown is present.
        bound: Option<LookaheadBound>,
        /// A constructive proof of unbounded common prefixes, if found.
        witness: Option<Box<super::LookaheadWitness<Term>>>,
        /// Pre-compression state and the reason the prefix pass stopped.
        unknown: Option<(usize, super::LookaheadReason)>,
    },
}

// Display limits apply to the minimized fragments. Two contexts that
// differ only in their outer replay must continue to share a single slot.
impl<T: Eq, N: Eq> ConflictCounterexample<T, N> {
    pub(crate) fn same_example(&self, other: &Self) -> bool {
        #[cfg(feature = "diagnostic-replay")]
        if let (
            Self::Ambiguous {
                example: a,
                branch1_action: a1,
                branch2_action: a2,
                branch1_tree: at,
                branch2_tree: au,
                zero_token_merge: az,
                ..
            },
            Self::Ambiguous {
                example: b,
                branch1_action: b1,
                branch2_action: b2,
                branch1_tree: bt,
                branch2_tree: bu,
                zero_token_merge: bz,
                ..
            },
        ) = (self, other)
        {
            return (a, a1, a2, at, au, az) == (b, b1, b2, bt, bu, bz);
        }
        self == other
    }
}

/// Sentinel state index representing a completed parse (reduction of the augmented start rule).
const ACCEPT_STATE: usize = usize::MAX;

#[derive(Debug, Clone)]
struct StackFrame<Term, NonTerm> {
    state: usize,
    tree: Option<DerivationTree<Term, NonTerm>>,
}

#[derive(Debug, Clone)]
struct SimStack<Term, NonTerm> {
    frames: Vec<StackFrame<Term, NonTerm>>,
}

impl<Term, NonTerm> SimStack<Term, NonTerm> {
    fn top_state(&self) -> usize {
        self.frames.last().expect("stack is never empty").state
    }

    fn is_accepted(&self) -> bool {
        self.top_state() == ACCEPT_STATE
    }

    fn state_key(&self) -> Vec<usize> {
        self.frames.iter().map(|f| f.state).collect()
    }

    fn push(&mut self, state: usize, tree: DerivationTree<Term, NonTerm>) {
        self.frames.push(StackFrame {
            state,
            tree: Some(tree),
        });
    }

    fn visible_trees(&self) -> Vec<DerivationTree<Term, NonTerm>>
    where
        Term: Clone,
        NonTerm: Clone,
    {
        self.frames.iter().filter_map(|f| f.tree.clone()).collect()
    }
}

/// Precomputed shortest viable prefixes from state `0` to every reachable state in an automaton.
pub(crate) struct StatePrefixes<Term, NonTerm> {
    parents: Vec<Option<(usize, Symbol<Term, NonTerm>)>>,
}

impl<Term: Copy, NonTerm: Copy> StatePrefixes<Term, NonTerm> {
    pub(crate) fn compute(states: &[State<Term, NonTerm>]) -> Self {
        let mut parents = vec![None; states.len()];
        if states.is_empty() {
            return Self { parents };
        }
        let mut visited = vec![false; states.len()];
        let mut queue = VecDeque::new();
        visited[0] = true;
        queue.push_back(0usize);

        while let Some(state_id) = queue.pop_front() {
            let state = &states[state_id];
            // Prefer non-terminal transitions first so prefixes stay concise (e.g. `E '+' E` instead of expanding `E`).
            for (&nonterm, &next_state) in &state.shift_goto_map_nonterm {
                if !visited[next_state] {
                    visited[next_state] = true;
                    parents[next_state] = Some((state_id, Symbol::NonTerminal(nonterm)));
                    queue.push_back(next_state);
                }
            }
            for (&term, &next_state) in &state.shift_goto_map_term {
                if !visited[next_state] {
                    visited[next_state] = true;
                    parents[next_state] = Some((state_id, Symbol::Terminal(term)));
                    queue.push_back(next_state);
                }
            }
        }

        Self { parents }
    }

    pub(crate) fn prefix_for(
        &self,
        state_id: usize,
    ) -> Option<(Vec<usize>, Vec<Symbol<Term, NonTerm>>)> {
        if state_id >= self.parents.len() {
            return None;
        }
        let mut states = Vec::new();
        let mut symbols = Vec::new();
        let mut cur = state_id;
        states.push(cur);
        while cur != 0 {
            let (prev, sym) = self.parents[cur]?;
            symbols.push(sym);
            states.push(prev);
            cur = prev;
        }
        states.reverse();
        symbols.reverse();
        Some((states, symbols))
    }

    fn stack_for(&self, state_id: usize) -> Option<SimStack<Term, NonTerm>> {
        let (states, symbols) = self.prefix_for(state_id)?;
        let mut frames = Vec::with_capacity(states.len());
        frames.push(StackFrame {
            state: states[0],
            tree: None,
        });
        for (idx, sym) in symbols.into_iter().enumerate() {
            frames.push(StackFrame {
                state: states[idx + 1],
                tree: Some(DerivationTree::Symbol(sym)),
            });
        }
        Some(SimStack { frames })
    }
}

/// Abstract automaton view used by the product BFS simulator.
trait AutomatonView<Term, NonTerm> {
    fn shift_term(&mut self, state: usize, term: TerminalSymbol<Term>) -> Option<usize>;
    fn goto_nonterm(&mut self, state: usize, nonterm: NonTerm) -> Option<usize>;
    fn shift_terms(&mut self, state: usize) -> Vec<TerminalSymbol<Term>>;
    fn goto_nonterms(&mut self, state: usize) -> Vec<NonTerm>;
    /// Returns `(production_idx, optional_lookahead_set)`. `None` means unconstrained (LR(0)).
    fn reductions(&mut self, state: usize) -> Vec<(usize, Option<BTreeSet<TerminalSymbol<Term>>>)>;
    /// Reductions specifically valid on a given terminal lookahead.
    fn reductions_on(&mut self, state: usize, term: TerminalSymbol<Term>) -> Vec<usize>;
}

/// Exact LR(1) view backed directly by the constructed parser states.
struct Lr1View<'a, Term, NonTerm> {
    states: &'a [State<TerminalSymbol<Term>, NonTerm>],
}

impl<'a, Term, NonTerm> AutomatonView<Term, NonTerm> for Lr1View<'a, Term, NonTerm>
where
    Term: Copy + Ord,
    NonTerm: Copy + Ord,
{
    fn shift_term(&mut self, state: usize, term: TerminalSymbol<Term>) -> Option<usize> {
        self.states
            .get(state)?
            .shift_goto_map_term
            .get(&term)
            .copied()
    }

    fn goto_nonterm(&mut self, state: usize, nonterm: NonTerm) -> Option<usize> {
        self.states
            .get(state)?
            .shift_goto_map_nonterm
            .get(&nonterm)
            .copied()
    }

    fn shift_terms(&mut self, state: usize) -> Vec<TerminalSymbol<Term>> {
        self.states
            .get(state)
            .map(|s| s.shift_goto_map_term.keys().copied().collect())
            .unwrap_or_default()
    }

    fn goto_nonterms(&mut self, state: usize) -> Vec<NonTerm> {
        self.states
            .get(state)
            .map(|s| s.shift_goto_map_nonterm.keys().copied().collect())
            .unwrap_or_default()
    }

    fn reductions(&mut self, state: usize) -> Vec<(usize, Option<BTreeSet<TerminalSymbol<Term>>>)> {
        let Some(st) = self.states.get(state) else {
            return Vec::new();
        };
        let mut by_rule: BTreeMap<usize, BTreeSet<TerminalSymbol<Term>>> = BTreeMap::new();
        for (&term, rules) in &st.reduce_map {
            for &rule_idx in rules {
                by_rule.entry(rule_idx).or_default().insert(term);
            }
        }
        by_rule
            .into_iter()
            .map(|(rule_idx, terms)| (rule_idx, Some(terms)))
            .collect()
    }

    fn reductions_on(&mut self, state: usize, term: TerminalSymbol<Term>) -> Vec<usize> {
        self.states
            .get(state)
            .and_then(|s| s.reduce_map.get(&term))
            .map(|rules| rules.iter().copied().collect())
            .unwrap_or_default()
    }
}

/// Lazily constructed unpruned LR(0) automaton used to simulate resolved conflicts
/// whose losing shift/reduce action was removed from the LR(1) state table.
struct Lr0State<Term, NonTerm> {
    items: BTreeSet<LR0ItemRef>,
    reduces: Vec<usize>,
    transitions_built: bool,
    shift_term: BTreeMap<TerminalSymbol<Term>, usize>,
    goto_nonterm: BTreeMap<NonTerm, usize>,
}

pub(crate) struct Lr0Fallback<'a, Term, NonTerm> {
    grammar: &'a Grammar<TerminalSymbol<Term>, NonTerm>,
    states: Vec<Lr0State<Term, NonTerm>>,
    state_map: BTreeMap<BTreeSet<LR0ItemRef>, usize>,
}

impl<'a, Term, NonTerm> Lr0Fallback<'a, Term, NonTerm>
where
    Term: Copy + Ord + Hash,
    NonTerm: Copy + Ord + Hash,
{
    pub(crate) fn new(
        grammar: &'a Grammar<TerminalSymbol<Term>, NonTerm>,
        augmented_name: NonTerm,
    ) -> Self {
        let mut fallback = Self {
            grammar,
            states: Vec::new(),
            state_map: BTreeMap::new(),
        };
        let mut kernel = BTreeSet::new();
        if let Some(rules) = grammar.rules_map.get(&augmented_name) {
            for &rule_idx in rules {
                kernel.insert(LR0ItemRef {
                    production_idx: rule_idx,
                    dot: 0,
                });
            }
        }
        let _ = fallback.intern_kernel(kernel);
        fallback
    }

    fn closure(&self, mut items: BTreeSet<LR0ItemRef>) -> BTreeSet<LR0ItemRef> {
        let mut queue: VecDeque<LR0ItemRef> = items.iter().copied().collect();
        let mut expanded_nonterms = BTreeSet::new();
        while let Some(item) = queue.pop_front() {
            if let Some(Symbol::NonTerminal(nt)) = self.grammar.rules[item.production_idx]
                .rule
                .rhs
                .get(item.dot)
            {
                if expanded_nonterms.insert(*nt) {
                    if let Some(rules) = self.grammar.rules_map.get(nt) {
                        for &rule_idx in rules {
                            let new_item = LR0ItemRef {
                                production_idx: rule_idx,
                                dot: 0,
                            };
                            if items.insert(new_item) {
                                queue.push_back(new_item);
                            }
                        }
                    }
                }
            }
        }
        items
    }

    fn intern_kernel(&mut self, kernel: BTreeSet<LR0ItemRef>) -> usize {
        let closed = self.closure(kernel);
        if let Some(&id) = self.state_map.get(&closed) {
            return id;
        }
        let reduces = closed
            .iter()
            .filter_map(|item| {
                let len = self.grammar.rules[item.production_idx].rule.rhs.len();
                (item.dot == len).then_some(item.production_idx)
            })
            .collect();
        let id = self.states.len();
        self.state_map.insert(closed.clone(), id);
        self.states.push(Lr0State {
            items: closed,
            reduces,
            transitions_built: false,
            shift_term: BTreeMap::new(),
            goto_nonterm: BTreeMap::new(),
        });
        id
    }

    fn ensure_transitions(&mut self, state_id: usize) {
        if self.states[state_id].transitions_built {
            return;
        }
        let items = self.states[state_id].items.clone();
        let mut term_kernels: BTreeMap<TerminalSymbol<Term>, BTreeSet<LR0ItemRef>> =
            BTreeMap::new();
        let mut nonterm_kernels: BTreeMap<NonTerm, BTreeSet<LR0ItemRef>> = BTreeMap::new();
        for mut item in items {
            match self.grammar.rules[item.production_idx]
                .rule
                .rhs
                .get(item.dot)
            {
                Some(&Symbol::Terminal(t)) => {
                    item.dot += 1;
                    term_kernels.entry(t).or_default().insert(item);
                }
                Some(&Symbol::NonTerminal(nt)) => {
                    item.dot += 1;
                    nonterm_kernels.entry(nt).or_default().insert(item);
                }
                None => {}
            }
        }
        let mut shift_term = BTreeMap::new();
        for (t, kernel) in term_kernels {
            let next_id = self.intern_kernel(kernel);
            shift_term.insert(t, next_id);
        }
        let mut goto_nonterm = BTreeMap::new();
        for (nt, kernel) in nonterm_kernels {
            let next_id = self.intern_kernel(kernel);
            goto_nonterm.insert(nt, next_id);
        }
        let st = &mut self.states[state_id];
        st.shift_term = shift_term;
        st.goto_nonterm = goto_nonterm;
        st.transitions_built = true;
    }

    /// Walk a viable prefix of symbols from LR(0) state 0 to construct a `SimStack`.
    fn stack_from_prefix(
        &mut self,
        prefix: &[Symbol<TerminalSymbol<Term>, NonTerm>],
    ) -> Option<SimStack<TerminalSymbol<Term>, NonTerm>> {
        let mut frames = Vec::with_capacity(prefix.len() + 1);
        let mut cur = 0usize;
        frames.push(StackFrame {
            state: cur,
            tree: None,
        });
        for &sym in prefix {
            let next = match sym {
                Symbol::Terminal(t) => self.shift_term(cur, t)?,
                Symbol::NonTerminal(nt) => self.goto_nonterm(cur, nt)?,
            };
            frames.push(StackFrame {
                state: next,
                tree: Some(DerivationTree::Symbol(sym)),
            });
            cur = next;
        }
        Some(SimStack { frames })
    }
}

impl<'a, Term, NonTerm> AutomatonView<Term, NonTerm> for Lr0Fallback<'a, Term, NonTerm>
where
    Term: Copy + Ord + Hash,
    NonTerm: Copy + Ord + Hash,
{
    fn shift_term(&mut self, state: usize, term: TerminalSymbol<Term>) -> Option<usize> {
        if state >= self.states.len() {
            return None;
        }
        self.ensure_transitions(state);
        self.states[state].shift_term.get(&term).copied()
    }

    fn goto_nonterm(&mut self, state: usize, nonterm: NonTerm) -> Option<usize> {
        if state >= self.states.len() {
            return None;
        }
        self.ensure_transitions(state);
        self.states[state].goto_nonterm.get(&nonterm).copied()
    }

    fn shift_terms(&mut self, state: usize) -> Vec<TerminalSymbol<Term>> {
        if state >= self.states.len() {
            return Vec::new();
        }
        self.ensure_transitions(state);
        self.states[state].shift_term.keys().copied().collect()
    }

    fn goto_nonterms(&mut self, state: usize) -> Vec<NonTerm> {
        if state >= self.states.len() {
            return Vec::new();
        }
        self.ensure_transitions(state);
        self.states[state].goto_nonterm.keys().copied().collect()
    }

    fn reductions(&mut self, state: usize) -> Vec<(usize, Option<BTreeSet<TerminalSymbol<Term>>>)> {
        self.states
            .get(state)
            .map(|s| s.reduces.iter().map(|&r| (r, None)).collect())
            .unwrap_or_default()
    }

    fn reductions_on(&mut self, state: usize, _term: TerminalSymbol<Term>) -> Vec<usize> {
        self.states
            .get(state)
            .map(|s| s.reduces.clone())
            .unwrap_or_default()
    }
}

fn intersect_lookaheads<Term: Copy + Ord>(
    a: &Option<BTreeSet<TerminalSymbol<Term>>>,
    b: &Option<BTreeSet<TerminalSymbol<Term>>>,
) -> Option<Option<BTreeSet<TerminalSymbol<Term>>>> {
    match (a, b) {
        (None, None) => Some(None),
        (Some(sa), None) => (!sa.is_empty()).then(|| Some(sa.clone())),
        (None, Some(sb)) => (!sb.is_empty()).then(|| Some(sb.clone())),
        (Some(sa), Some(sb)) => {
            let inter: BTreeSet<_> = sa.intersection(sb).copied().collect();
            (!inter.is_empty()).then_some(Some(inter))
        }
    }
}

fn lookahead_allows_term<Term: Copy + Ord>(
    la: &Option<BTreeSet<TerminalSymbol<Term>>>,
    term: TerminalSymbol<Term>,
) -> bool {
    match la {
        None => true,
        Some(set) => set.contains(&term),
    }
}

fn lookahead_allows_nonterm<Term, NonTerm>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    la: &Option<BTreeSet<TerminalSymbol<Term>>>,
    nonterm: NonTerm,
) -> bool
where
    Term: Copy + Ord,
    NonTerm: Copy + Eq + Hash,
{
    let Some((first_set, nullable)) = grammar.firsts.get(&nonterm) else {
        return false;
    };
    if first_set.is_empty() && !*nullable {
        return false;
    }
    match la {
        None => true,
        Some(set) => {
            if *nullable && !set.is_empty() {
                return true;
            }
            set.iter().any(|t| first_set.contains(t))
        }
    }
}

fn apply_reduce<Term, NonTerm, V>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    view: &mut V,
    augmented_name: NonTerm,
    stack: &SimStack<TerminalSymbol<Term>, NonTerm>,
    production_idx: usize,
) -> Option<SimStack<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord,
    NonTerm: Copy + Ord,
    V: AutomatonView<Term, NonTerm>,
{
    let rule = &grammar.rules[production_idx].rule;
    let rhs_len = rule.rhs.len();
    if stack.frames.len() <= rhs_len {
        return None;
    }
    let split = stack.frames.len() - rhs_len;
    let children: Vec<_> = stack.frames[split..]
        .iter()
        .filter_map(|f| f.tree.clone())
        .collect();
    let mut new_frames = stack.frames[..split].to_vec();
    let reduced_tree = DerivationTree::Reduced {
        production_idx,
        lhs: rule.lhs,
        children,
    };

    if rule.lhs == augmented_name && new_frames.len() == 1 {
        new_frames.push(StackFrame {
            state: ACCEPT_STATE,
            tree: Some(reduced_tree),
        });
        return Some(SimStack { frames: new_frames });
    }

    let base_state = new_frames.last()?.state;
    let goto_state = view.goto_nonterm(base_state, rule.lhs)?;
    new_frames.push(StackFrame {
        state: goto_state,
        tree: Some(reduced_tree),
    });
    Some(SimStack { frames: new_frames })
}

fn apply_shift_term<Term, NonTerm, V>(
    view: &mut V,
    stack: &SimStack<TerminalSymbol<Term>, NonTerm>,
    term: TerminalSymbol<Term>,
) -> Option<SimStack<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord,
    NonTerm: Copy + Ord,
    V: AutomatonView<Term, NonTerm>,
{
    if stack.is_accepted() {
        return None;
    }
    let next_state = view.shift_term(stack.top_state(), term)?;
    let mut next = stack.clone();
    next.push(next_state, DerivationTree::Symbol(Symbol::Terminal(term)));
    Some(next)
}

fn apply_shift_nonterm<Term, NonTerm, V>(
    view: &mut V,
    stack: &SimStack<TerminalSymbol<Term>, NonTerm>,
    nonterm: NonTerm,
) -> Option<SimStack<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord,
    NonTerm: Copy + Ord,
    V: AutomatonView<Term, NonTerm>,
{
    if stack.is_accepted() {
        return None;
    }
    let next_state = view.goto_nonterm(stack.top_state(), nonterm)?;
    let mut next = stack.clone();
    next.push(
        next_state,
        DerivationTree::Symbol(Symbol::NonTerminal(nonterm)),
    );
    Some(next)
}

#[derive(Clone)]
struct ClosureVariant<Term, NonTerm> {
    stack: SimStack<TerminalSymbol<Term>, NonTerm>,
    allowed_lookaheads: Option<BTreeSet<TerminalSymbol<Term>>>,
}

/// Expand bounded reductions from `stack` while tracking intersected lookahead constraints.
fn reduce_closure<Term, NonTerm, V>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    view: &mut V,
    augmented_name: NonTerm,
    stack: &SimStack<TerminalSymbol<Term>, NonTerm>,
    fixed_lookahead: Option<TerminalSymbol<Term>>,
) -> Vec<ClosureVariant<Term, NonTerm>>
where
    Term: Copy + Ord,
    NonTerm: Copy + Ord,
    V: AutomatonView<Term, NonTerm>,
{
    let initial_la = fixed_lookahead.map(|t| {
        let mut s = BTreeSet::new();
        s.insert(t);
        s
    });
    let mut result = vec![ClosureVariant {
        stack: stack.clone(),
        allowed_lookaheads: initial_la,
    }];
    let mut visited: HashSet<Vec<usize>> = HashSet::default();
    visited.insert(stack.state_key());

    let mut idx = 0;
    while idx < result.len() && result.len() < MAX_CLOSURE_VARIANTS {
        let cur_stack = result[idx].stack.clone();
        let cur_la = result[idx].allowed_lookaheads.clone();
        idx += 1;

        if cur_stack.is_accepted() {
            continue;
        }

        let top = cur_stack.top_state();
        let candidates: Vec<(usize, Option<BTreeSet<TerminalSymbol<Term>>>)> =
            if let Some(term) = fixed_lookahead {
                view.reductions_on(top, term)
                    .into_iter()
                    .map(|r| (r, cur_la.clone()))
                    .collect()
            } else {
                view.reductions(top)
            };

        for (rule_idx, rule_la) in candidates {
            if result.len() >= MAX_CLOSURE_VARIANTS {
                break;
            }
            let Some(next_la) = intersect_lookaheads(&cur_la, &rule_la) else {
                continue;
            };
            let Some(next_stack) =
                apply_reduce(grammar, view, augmented_name, &cur_stack, rule_idx)
            else {
                continue;
            };
            let key = next_stack.state_key();
            if visited.insert(key) {
                result.push(ClosureVariant {
                    stack: next_stack,
                    allowed_lookaheads: next_la,
                });
            }
        }
    }

    result
}

/// Extract minimal contrasting subtrees after the longest shared identical prefix of frames.
fn build_ambiguous_counterexample<Term, NonTerm>(
    stack1: &SimStack<TerminalSymbol<Term>, NonTerm>,
    stack2: &SimStack<TerminalSymbol<Term>, NonTerm>,
    branch1_action: ConflictAction,
    branch2_action: ConflictAction,
    zero_token_merge: bool,
    replay: Option<Box<ReplayCandidate<TerminalSymbol<Term>>>>,
) -> ConflictCounterexample<TerminalSymbol<Term>, NonTerm>
where
    Term: Copy + PartialEq,
    NonTerm: Copy + PartialEq,
{
    let mut trees1 = stack1.visible_trees();
    let mut trees2 = stack2.visible_trees();

    // Strip any shared unchanged leading context (e.g. an outer `lparen`) so the example focuses
    // on the minimal diverged region and deduplicates cleanly across multiple LR(1) contexts.
    let shared_prefix = trees1
        .iter()
        .zip(trees2.iter())
        .take_while(|(a, b)| a == b)
        .count();
    if shared_prefix > 0 && shared_prefix < trees1.len() && shared_prefix < trees2.len() {
        trees1.drain(..shared_prefix);
        trees2.drain(..shared_prefix);
    }

    let mut example = Vec::new();
    for tree in &trees1 {
        tree.collect_leaves(&mut example);
    }

    #[cfg(not(feature = "diagnostic-replay"))]
    let _ = replay;
    ConflictCounterexample::Ambiguous {
        #[cfg(feature = "diagnostic-replay")]
        replay,
        example,
        branch1_action,
        branch2_action,
        branch1_tree: trees1,
        branch2_tree: trees2,
        zero_token_merge,
    }
}

fn collect_expected_terms<Term, NonTerm, V>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    view: &mut V,
    augmented_name: NonTerm,
    stacks: &[SimStack<TerminalSymbol<Term>, NonTerm>],
) -> Vec<TerminalSymbol<Term>>
where
    Term: Copy + Ord,
    NonTerm: Copy + Ord,
    V: AutomatonView<Term, NonTerm>,
{
    let mut terms = BTreeSet::new();
    for stack in stacks {
        let closure = reduce_closure(grammar, view, augmented_name, stack, None);
        for var in closure {
            if var.stack.is_accepted() {
                terms.insert(TerminalSymbol::Eof);
                continue;
            }
            for t in view.shift_terms(var.stack.top_state()) {
                if !matches!(t, TerminalSymbol::VirtualStart(_))
                    && lookahead_allows_term(&var.allowed_lookaheads, t)
                {
                    terms.insert(t);
                }
            }
            if lookahead_allows_term(&var.allowed_lookaheads, TerminalSymbol::Eof) {
                for r in view.reductions_on(var.stack.top_state(), TerminalSymbol::Eof) {
                    if grammar.rules[r].rule.lhs == augmented_name {
                        terms.insert(TerminalSymbol::Eof);
                    }
                }
            }
        }
    }
    terms.into_iter().take(MAX_LOOKAHEAD_TERMS).collect()
}

fn is_merged_pair<Term, NonTerm>(
    a: &ClosureVariant<Term, NonTerm>,
    b: &ClosureVariant<Term, NonTerm>,
) -> bool
where
    Term: Copy + Ord,
    NonTerm: Copy + PartialEq,
{
    let same_states = (a.stack.is_accepted() && b.stack.is_accepted())
        || (a.stack.frames.len() == b.stack.frames.len()
            && a.stack
                .frames
                .iter()
                .zip(b.stack.frames.iter())
                .all(|(fa, fb)| fa.state == fb.state));
    if !same_states {
        return false;
    }
    if intersect_lookaheads(&a.allowed_lookaheads, &b.allowed_lookaheads).is_none() {
        return false;
    }
    // Ensure the two derivations actually differ (always true unless identical action was passed).
    a.stack
        .frames
        .iter()
        .map(|f| &f.tree)
        .ne(b.stack.frames.iter().map(|f| &f.tree))
}

pub(super) struct ConflictAnalysis<'a, T, N> {
    primary: Analysis<'a, T, N>,
    #[cfg(feature = "verification-tests")]
    pub(super) evidence: Option<super::AmbiguityEvidence<TerminalSymbol<T>>>,
    tracking: Option<Box<AmbiguityTracking<'a, T, N>>>,
}

struct AmbiguityTracking<'a, T, N> {
    // Once a shared shift has a report, further replays must not consume
    // the table-wide budget used by later diagnostics and deny policies.
    extra: Analysis<'a, T, N>,
    pairs: Vec<ConfirmedAmbiguity<TerminalSymbol<T>>>,
}

impl<'a, T: Copy + Ord, N: Copy + Ord> ConflictAnalysis<'a, T, N> {
    pub(super) fn new(
        grammar: &'a Grammar<TerminalSymbol<T>, N>,
        states: &'a [State<TerminalSymbol<T>, N>],
    ) -> Self {
        Self {
            primary: Analysis::new(grammar, states),
            #[cfg(feature = "verification-tests")]
            evidence: grammar
                .ambiguity_evidence
                .as_ref()
                .map(|_| Default::default()),
            tracking: grammar.confirmed_ambiguities.as_ref().map(|_| {
                Box::new(AmbiguityTracking {
                    extra: Analysis::new(grammar, states),
                    pairs: Vec::new(),
                })
            }),
        }
    }

    pub(super) fn into_confirmed(self) -> Option<Vec<ConfirmedAmbiguity<TerminalSymbol<T>>>> {
        self.tracking.map(|tracking| tracking.pairs)
    }
}

// A shift can advance several items. Attribute it only to the production
// that consumes this occurrence of the terminal in the replayed derivation.
// Each prefix frame is one leaf, including placeholders and start markers.
// Count them before trimming common context for display.
fn shifted_production<T, N>(
    stack: &SimStack<T, N>,
    mut prefix_len: usize,
    rules: &[usize],
) -> Option<usize> {
    if let [only] = rules {
        return Some(*only);
    }
    let mut pending = Vec::new();
    for tree in stack.frames.iter().filter_map(|f| f.tree.as_ref()) {
        pending.push((tree, None));
        while let Some((node, parent)) = pending.pop() {
            match node {
                DerivationTree::Symbol(_) if prefix_len == 0 => {
                    // The branches may merge before the shift is reduced.
                    return parent.filter(|id| rules.contains(id));
                }
                DerivationTree::Symbol(_) => prefix_len -= 1,
                DerivationTree::Reduced {
                    production_idx,
                    children,
                    ..
                } => {
                    pending.extend(
                        children
                            .iter()
                            .rev()
                            .map(|child| (child, Some(*production_idx))),
                    );
                }
            }
        }
    }
    None
}

/// Core bounded product BFS comparing two conflicting actions starting from `initial_stack`.
fn search_pair<Term, NonTerm, V>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    view: &mut V,
    augmented_name: NonTerm,
    initial_stack: &SimStack<TerminalSymbol<Term>, NonTerm>,
    lookahead: TerminalSymbol<Term>,
    action1: ConflictAction,
    action2: ConflictAction,
    mut analysis: Option<&mut ConflictAnalysis<Term, NonTerm>>,
) -> Option<ConflictCounterexample<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord + Hash,
    NonTerm: Copy + Ord + Hash,
    V: AutomatonView<Term, NonTerm>,
{
    let resolved = analysis.is_none();
    let mut pending = Vec::new();
    let mut first = None;
    let mut replay = None;
    let mut confirmed =
        |a: &ClosureVariant<Term, NonTerm>,
         b: &ClosureVariant<Term, NonTerm>,
         pending: &mut Vec<usize>,
         replay: &mut Option<Box<ReplayCandidate<TerminalSymbol<Term>>>>| {
            *replay = None;
            if !is_merged_pair(a, b) {
                return false;
            }
            // Resolved conflicts intentionally compare against the unpruned table.
            let Some(search) = analysis.as_deref_mut() else {
                return true;
            };
            let lr = match &mut search.tracking {
                Some(tracking) if !pending.is_empty() => &mut tracking.extra,
                _ => &mut search.primary,
            };
            if !lr.confirm_merge(
                augmented_name,
                &a.stack.state_key(),
                #[cfg(feature = "verification-tests")]
                // Extra shift-item probes do not issue another report.
                search.evidence.as_mut().filter(|_| pending.is_empty()),
                [&a.stack, &b.stack]
                    .map(|stack| stack.frames.iter().filter_map(|f| f.tree.as_ref())),
                |t| {
                    lookahead_allows_term(&a.allowed_lookaheads, t)
                        && lookahead_allows_term(&b.allowed_lookaheads, t)
                },
                |word, paths, state| {
                    let d = paths[0]
                        .iter()
                        .zip(&paths[1])
                        .take_while(|(x, y)| x == y)
                        .count();
                    let offset = paths[0][..d].iter().filter(|id| id.is_none()).count();
                    let matches = |path: &[Option<usize>], action: &ConflictAction| match action {
                        ConflictAction::Shift { .. } => path.get(d) == Some(&None),
                        ConflictAction::Reduce { production_idx } => {
                            path.get(d) == Some(&Some(*production_idx))
                        }
                    };
                    if state == initial_stack.top_state()
                        && word.get(offset).copied().unwrap_or(TerminalSymbol::Eof) == lookahead
                        && matches(&paths[0], &action1)
                        && matches(&paths[1], &action2)
                    {
                        *replay = Some(Box::new(ReplayCandidate {
                            input: word,
                            paths,
                            state,
                        }));
                    }
                },
            ) {
                return false;
            }
            // The display sample can omit a proven pair or deduplicate examples
            // on different terminals. Keep the exact actions at the replay site.
            if let Some(tracking) = &mut search.tracking {
                use ConflictAction::{Reduce, Shift};
                let mut record_shift = |stack, rules: &[usize], reduce| {
                    if pending.is_empty() {
                        pending.extend_from_slice(rules);
                    }
                    if let Some(shift) =
                        shifted_production(stack, initial_stack.frames.len() - 1, rules)
                        && pending.contains(&shift)
                    {
                        tracking.pairs.push(ConfirmedAmbiguity::ShiftReduce {
                            lookahead,
                            shift,
                            reduce,
                        });
                        pending.retain(|&id| id != shift);
                    }
                };
                match (&action1, &action2) {
                    (Shift { shift_rules }, Reduce { production_idx }) => {
                        record_shift(&a.stack, shift_rules, *production_idx)
                    }
                    (Reduce { production_idx }, Shift { shift_rules }) => {
                        record_shift(&b.stack, shift_rules, *production_idx)
                    }
                    (Reduce { production_idx: x }, Reduce { production_idx: y }) => {
                        tracking.pairs.push(ConfirmedAmbiguity::ReduceReduce {
                            lookahead,
                            reductions: [*x, *y],
                        });
                    }
                    (Shift { .. }, Shift { .. }) => unreachable!(),
                }
            }
            true
        };
    // Step 0: Apply the initial diverging action on each branch.
    let (stack1, consumed1) = match &action1 {
        ConflictAction::Shift { .. } => (apply_shift_term(view, initial_stack, lookahead)?, true),
        ConflictAction::Reduce { production_idx } => (
            apply_reduce(
                grammar,
                view,
                augmented_name,
                initial_stack,
                *production_idx,
            )?,
            false,
        ),
    };
    let (stack2, consumed2) = match &action2 {
        ConflictAction::Shift { .. } => (apply_shift_term(view, initial_stack, lookahead)?, true),
        ConflictAction::Reduce { production_idx } => (
            apply_reduce(
                grammar,
                view,
                augmented_name,
                initial_stack,
                *production_idx,
            )?,
            false,
        ),
    };

    // Step 1: Synchronize both branches on `lookahead`.
    // For Reduce/Reduce, first check whether reductions on `lookahead` already merge at 0 tokens!
    let mut initial_pairs: Vec<(
        SimStack<TerminalSymbol<Term>, NonTerm>,
        SimStack<TerminalSymbol<Term>, NonTerm>,
    )> = Vec::new();

    if !consumed1 && !consumed2 {
        let c1 = reduce_closure(grammar, view, augmented_name, &stack1, Some(lookahead));
        let c2 = reduce_closure(grammar, view, augmented_name, &stack2, Some(lookahead));

        for a in &c1 {
            for b in &c2 {
                if confirmed(a, b, &mut pending, &mut replay) {
                    return Some(build_ambiguous_counterexample(
                        &a.stack, &b.stack, action1, action2, true, replay,
                    ));
                }
            }
        }

        if lookahead == TerminalSymbol::Eof {
            return None;
        }

        let shifted1: Vec<_> = c1
            .iter()
            .filter_map(|v| apply_shift_term(view, &v.stack, lookahead))
            .collect();
        let shifted2: Vec<_> = c2
            .iter()
            .filter_map(|v| apply_shift_term(view, &v.stack, lookahead))
            .collect();
        for s1 in &shifted1 {
            for s2 in &shifted2 {
                initial_pairs.push((s1.clone(), s2.clone()));
            }
        }
    } else if !consumed1 && consumed2 {
        let c1 = reduce_closure(grammar, view, augmented_name, &stack1, Some(lookahead));
        for v in &c1 {
            if let Some(s1) = apply_shift_term(view, &v.stack, lookahead) {
                initial_pairs.push((s1, stack2.clone()));
            }
        }
    } else if consumed1 && !consumed2 {
        let c2 = reduce_closure(grammar, view, augmented_name, &stack2, Some(lookahead));
        for v in &c2 {
            if let Some(s2) = apply_shift_term(view, &v.stack, lookahead) {
                initial_pairs.push((stack1.clone(), s2));
            }
        }
    } else {
        initial_pairs.push((stack1, stack2));
    }

    if initial_pairs.is_empty() && resolved {
        return None;
    }

    let initial_s1s: Vec<_> = initial_pairs.iter().map(|(s1, _)| s1.clone()).collect();
    let initial_s2s: Vec<_> = initial_pairs.iter().map(|(_, s2)| s2.clone()).collect();

    // Step 2: Bounded Product BFS over shared subsequent symbols.
    let mut queue: VecDeque<(
        SimStack<TerminalSymbol<Term>, NonTerm>,
        SimStack<TerminalSymbol<Term>, NonTerm>,
        usize,
    )> = VecDeque::new();
    let mut visited: HashSet<(Vec<usize>, Vec<usize>)> = HashSet::default();

    for (s1, s2) in initial_pairs {
        let key = (s1.state_key(), s2.state_key());
        if visited.insert(key) {
            queue.push_back((s1, s2, 0));
        }
    }

    while let Some((s1, s2, depth)) = queue.pop_front() {
        let r1 = reduce_closure(grammar, view, augmented_name, &s1, None);
        let r2 = reduce_closure(grammar, view, augmented_name, &s2, None);

        // Check merge or dual acceptance.
        for a in &r1 {
            for b in &r2 {
                if confirmed(a, b, &mut pending, &mut replay) {
                    // Preserve the original report. Only a shared shift may
                    // need more witnesses from the same bounded BFS.
                    if pending.is_empty() {
                        return Some(first.unwrap_or_else(|| {
                            build_ambiguous_counterexample(
                                &a.stack, &b.stack, action1, action2, false, replay,
                            )
                        }));
                    }
                    first.get_or_insert_with(|| {
                        build_ambiguous_counterexample(
                            &a.stack,
                            &b.stack,
                            action1.clone(),
                            action2.clone(),
                            false,
                            replay.take(),
                        )
                    });
                }
            }
        }

        // FIFO order makes every pair discovered after the expansion
        // limit unreachable by this search. Avoid allocating their trees.
        if depth >= MAX_SEARCH_DEPTH || visited.len() >= MAX_EXPANDED_PAIRS {
            continue;
        }

        // Advance both branches together on shared NonTerminals first (concise examples),
        // then on shared Terminals (complete coverage when non-terminals overlap with terminals).
        'advance: for a in &r1 {
            if a.stack.is_accepted() {
                continue;
            }
            let a_nts = view.goto_nonterms(a.stack.top_state());
            let a_terms = view.shift_terms(a.stack.top_state());

            for b in &r2 {
                if b.stack.is_accepted() {
                    continue;
                }
                let b_top = b.stack.top_state();

                for &nt in &a_nts {
                    if !lookahead_allows_nonterm(grammar, &a.allowed_lookaheads, nt)
                        || !lookahead_allows_nonterm(grammar, &b.allowed_lookaheads, nt)
                    {
                        continue;
                    }
                    if let (Some(ns1), Some(ns2)) = (
                        apply_shift_nonterm(view, &a.stack, nt),
                        apply_shift_nonterm(view, &b.stack, nt),
                    ) {
                        let key = (ns1.state_key(), ns2.state_key());
                        if visited.insert(key) {
                            queue.push_back((ns1, ns2, depth + 1));
                            if visited.len() >= MAX_EXPANDED_PAIRS {
                                break 'advance;
                            }
                        }
                    }
                }

                for &t in &a_terms {
                    if matches!(t, TerminalSymbol::Eof | TerminalSymbol::VirtualStart(_)) {
                        continue;
                    }
                    if !lookahead_allows_term(&a.allowed_lookaheads, t)
                        || !lookahead_allows_term(&b.allowed_lookaheads, t)
                    {
                        continue;
                    }
                    if view.shift_term(b_top, t).is_some() {
                        if let (Some(ns1), Some(ns2)) = (
                            apply_shift_term(view, &a.stack, t),
                            apply_shift_term(view, &b.stack, t),
                        ) {
                            let key = (ns1.state_key(), ns2.state_key());
                            if visited.insert(key) {
                                queue.push_back((ns1, ns2, depth + 1));
                                if visited.len() >= MAX_EXPANDED_PAIRS {
                                    break 'advance;
                                }
                            }
                        }
                    }
                }
            }
        }
    }

    if first.is_some() {
        return first;
    }
    if let Some(analysis) = analysis {
        let analysis = &mut analysis.primary;
        let state = initial_stack.top_state();
        let (bound, witness, unknown) =
            match analysis.diagnose(state, lookahead, [&action1, &action2], augmented_name) {
                Diagnosis::Bounded(tokens) => (Some(LookaheadBound { state, tokens }), None, None),
                Diagnosis::Unbounded(proof) => (None, Some(Box::new(proof)), None),
                Diagnosis::Unknown(reason) => (None, None, Some((state, reason))),
            };
        let mut prefix = Vec::new();
        for tree in initial_stack.visible_trees() {
            tree.collect_leaves(&mut prefix);
        }
        // Illustrate a longer common run of direct shifts on the representative
        // stack. This path is only for display and never feeds into the proof.
        let mut continuation = Vec::new();
        let mut left = &initial_s1s[..];
        let mut right = &initial_s2s[..];
        let example;
        if let Some(k) = bound.as_ref().filter(|k| k.tokens > 2 && !left.is_empty()) {
            let mut a = left[0].clone();
            let mut b = right[0].clone();
            for _ in 2..k.tokens {
                let Some(t) = view
                    .shift_terms(a.top_state())
                    .into_iter()
                    .find(|&t| t.is_term() && view.shift_term(b.top_state(), t).is_some())
                else {
                    break;
                };
                let (Some(next_a), Some(next_b)) =
                    (apply_shift_term(view, &a, t), apply_shift_term(view, &b, t))
                else {
                    break;
                };
                continuation.push(t);
                a = next_a;
                b = next_b;
            }
            if !continuation.is_empty() {
                example = [a, b];
                (left, right) = example.split_at(1);
            }
        }
        let mut branch1_next = collect_expected_terms(grammar, view, augmented_name, left);
        let mut branch2_next = collect_expected_terms(grammar, view, augmented_name, right);
        // At the distinguishing position, overlapping immediate shifts may
        // include dead ends removed by the accepting-continuation proof.
        if bound
            .as_ref()
            .is_some_and(|k| k.tokens == continuation.len() + 2)
            && branch1_next.iter().any(|t| branch2_next.contains(t))
        {
            analysis.productive_terms(
                &mut branch1_next,
                &left.iter().map(SimStack::state_key).collect::<Vec<_>>(),
            );
            analysis.productive_terms(
                &mut branch2_next,
                &right.iter().map(SimStack::state_key).collect::<Vec<_>>(),
            );
        }
        if witness.is_some()
            || bound.is_some()
            || !branch1_next.is_empty()
            || !branch2_next.is_empty()
        {
            return Some(ConflictCounterexample::LookaheadConflict {
                prefix,
                lookahead,
                branch1_action: action1,
                branch2_action: action2,
                continuation,
                branch1_next,
                branch2_next,
                bound,
                witness,
                unknown,
            });
        }
    }

    None
}

/// Try action pairs independently of the display limit. A late pair may
/// demonstrate ambiguity even if all earlier pairs have finite bounds.
#[allow(clippy::too_many_arguments)]
pub(crate) fn analyze_unresolved<Term, NonTerm>(
    analysis: &mut ConflictAnalysis<Term, NonTerm>,
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    states: &[State<TerminalSymbol<Term>, NonTerm>],
    prefixes: &StatePrefixes<TerminalSymbol<Term>, NonTerm>,
    augmented_name: NonTerm,
    state_id: usize,
    term: TerminalSymbol<Term>,
    shift: Option<(&[usize], ShiftReduceOrder)>,
    reductions: &[usize],
    coverage: &mut super::ConflictCoverage,
) -> Vec<ConflictCounterexample<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord + Hash,
    NonTerm: Copy + Ord + Hash,
{
    if coverage.attempts >= MAX_ACTION_PAIRS {
        coverage.incomplete = true;
        return Vec::new();
    }
    let Some(stack) = prefixes.stack_for(state_id) else {
        coverage.incomplete = true;
        return Vec::new();
    };
    let mut view = Lr1View { states };
    let reduce = |production_idx| ConflictAction::Reduce { production_idx };
    let sr = shift.into_iter().flat_map(|(rules, order)| {
        reductions.iter().map(move |&r| {
            let shift = ConflictAction::Shift {
                shift_rules: rules.to_vec(),
            };
            match order {
                ShiftReduceOrder::ReduceFirst => (reduce(r), shift),
                ShiftReduceOrder::ShiftFirst => (shift, reduce(r)),
            }
        })
    });
    let rr = reductions.iter().enumerate().flat_map(|(i, &a)| {
        reductions[i + 1..]
            .iter()
            .map(move |&b| (reduce(a), reduce(b)))
    });
    let mut results = Vec::new();
    for (a, b) in sr.chain(rr) {
        if coverage.attempts >= MAX_ACTION_PAIRS {
            coverage.incomplete = true;
            break;
        }
        coverage.attempts += 1;
        if let Some(ce) = search_pair(
            grammar,
            &mut view,
            augmented_name,
            &stack,
            term,
            a,
            b,
            Some(analysis),
        ) {
            // Use the pair actually reported, even when suffix search failed.
            #[cfg(feature = "verification-tests")]
            if let Some(out) = &mut analysis.evidence
                && let ConflictCounterexample::Ambiguous {
                    branch1_action,
                    branch2_action,
                    ..
                } = &ce
            {
                let actions = [branch1_action, branch2_action].map(|action| match action {
                    ConflictAction::Shift { .. } => None,
                    ConflictAction::Reduce { production_idx } => Some(*production_idx),
                });
                out.sites.push((state_id, term, actions));
            }
            results.push(ce);
        } else {
            coverage.incomplete = true;
        }
    }
    results
}

/// Analyze a resolved Shift/Reduce conflict using the unpruned LR(0) fallback automaton so that
/// the removed shift or reduce branch can still be simulated to produce a concrete parse comparison.
#[allow(clippy::too_many_arguments)]
pub(crate) fn analyze_resolved_shift_reduce<Term, NonTerm>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    lr0: &mut Lr0Fallback<'_, Term, NonTerm>,
    prefixes: &StatePrefixes<TerminalSymbol<Term>, NonTerm>,
    augmented_name: NonTerm,
    state_id: usize,
    term: TerminalSymbol<Term>,
    shift_rule_indices: &[usize],
    reduce_rule_indices: &[usize],
    shift_won: bool,
) -> Vec<ConflictCounterexample<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord + Hash,
    NonTerm: Copy + Ord + Hash,
{
    let Some((_, prefix_syms)) = prefixes.prefix_for(state_id) else {
        return Vec::new();
    };
    let Some(initial_stack) = lr0.stack_from_prefix(&prefix_syms) else {
        return Vec::new();
    };
    let shift_action = ConflictAction::Shift {
        shift_rules: shift_rule_indices.to_vec(),
    };

    let mut results = Vec::new();
    for &reduce_rule in reduce_rule_indices {
        if results.len() >= MAX_COUNTEREXAMPLES_PER_CONFLICT {
            break;
        }
        let reduce_action = ConflictAction::Reduce {
            production_idx: reduce_rule,
        };
        let (action1, action2) = if shift_won {
            (shift_action.clone(), reduce_action)
        } else {
            (reduce_action, shift_action.clone())
        };
        if let Some(ce) = search_pair(
            grammar,
            lr0,
            augmented_name,
            &initial_stack,
            term,
            action1,
            action2,
            None,
        ) {
            if !results.iter().any(|other| ce.same_example(other)) {
                results.push(ce);
            }
        }
    }
    results
}

/// Analyze a resolved Reduce/Reduce conflict (`%dprec`) using the unpruned LR(0) fallback automaton.
#[allow(clippy::too_many_arguments)]
pub(crate) fn analyze_resolved_reduce_reduce<Term, NonTerm>(
    grammar: &Grammar<TerminalSymbol<Term>, NonTerm>,
    lr0: &mut Lr0Fallback<'_, Term, NonTerm>,
    prefixes: &StatePrefixes<TerminalSymbol<Term>, NonTerm>,
    augmented_name: NonTerm,
    state_id: usize,
    term: TerminalSymbol<Term>,
    kept_rules: &[usize],
    deleted_rules: &[usize],
) -> Vec<ConflictCounterexample<TerminalSymbol<Term>, NonTerm>>
where
    Term: Copy + Ord + Hash,
    NonTerm: Copy + Ord + Hash,
{
    let Some((_, prefix_syms)) = prefixes.prefix_for(state_id) else {
        return Vec::new();
    };
    let Some(initial_stack) = lr0.stack_from_prefix(&prefix_syms) else {
        return Vec::new();
    };

    let mut results = Vec::new();
    for &kept in kept_rules {
        for &deleted in deleted_rules {
            if results.len() >= MAX_COUNTEREXAMPLES_PER_CONFLICT {
                return results;
            }
            let action1 = ConflictAction::Reduce {
                production_idx: kept,
            };
            let action2 = ConflictAction::Reduce {
                production_idx: deleted,
            };
            if let Some(ce) = search_pair(
                grammar,
                lr0,
                augmented_name,
                &initial_stack,
                term,
                action1,
                action2,
                None,
            ) {
                if !results.iter().any(|other| ce.same_example(other)) {
                    results.push(ce);
                }
            }
        }
    }
    results
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::builder::DiagnosticCollector;
    use crate::production::{Associativity, Precedence};

    fn fmt_term(t: TerminalSymbol<&'static str>) -> Option<String> {
        match t {
            TerminalSymbol::Terminal(s) => Some(s.to_string()),
            TerminalSymbol::Eof => Some("eof".to_string()),
            TerminalSymbol::Error => Some("error".to_string()),
            TerminalSymbol::VirtualStart(_) => None,
        }
    }

    fn fmt_nonterm(nt: &'static str) -> String {
        nt.to_string()
    }

    #[test]
    fn unresolved_expression_ambiguity_produces_grouping_comparison() {
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "E",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
                Symbol::NonTerminal("E"),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "E",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Terminal("*")),
                Symbol::NonTerminal("E"),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "E",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();

        let star_ces = diags
            .shift_reduce_counterexamples
            .iter()
            .find(|((term, _), _)| *term == TerminalSymbol::Terminal("*"))
            .map(|(_, v)| v)
            .expect("expected counterexample for '*' shift/reduce conflict");

        let rendered: Vec<(String, String)> = star_ces
            .iter()
            .filter_map(|ce| match ce {
                ConflictCounterexample::Ambiguous {
                    branch1_tree,
                    branch2_tree,
                    zero_token_merge,
                    ..
                } => {
                    assert!(!zero_token_merge);
                    Some(format_derivation_pair(
                        branch1_tree,
                        branch2_tree,
                        fmt_term,
                        fmt_nonterm,
                    ))
                }
                _ => None,
            })
            .collect();

        assert!(
            rendered.contains(&("(E + E) * E".to_string(), "E + (E * E)".to_string(),)),
            "expected `(E + E) * E` vs `E + (E * E)`, got: {rendered:?}"
        );
    }

    #[test]
    fn resolved_precedence_produces_parsed_as_vs_instead_of() {
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_precedence(TerminalSymbol::Terminal("+"), 0);
        g.add_precedence(TerminalSymbol::Terminal("*"), 1);
        g.set_precedence_types(vec![Some(Associativity::Left), Some(Associativity::Left)]);

        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "E",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
                Symbol::NonTerminal("E"),
            ],
            Precedence::Fixed(0),
            0,
        );
        g.add_rule(
            "E",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Terminal("*")),
                Symbol::NonTerminal("E"),
            ],
            Precedence::Fixed(1),
            0,
        );
        g.add_rule(
            "E",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();
        assert!(diags.shift_reduce_conflicts.is_empty());

        // Shift wins on `*` over `+`: `E + (E * E)` chosen over `(E + E) * E`.
        let shift_won_star = diags
            .shift_reduce_resolved_shift_counterexamples
            .iter()
            .find(|((term, _), _)| *term == TerminalSymbol::Terminal("*"))
            .map(|(_, v)| v)
            .expect("expected resolved-shift counterexample on '*'");
        let pair_star = match &shift_won_star[0] {
            ConflictCounterexample::Ambiguous {
                branch1_tree,
                branch2_tree,
                ..
            } => format_derivation_pair(branch1_tree, branch2_tree, fmt_term, fmt_nonterm),
            other => panic!("expected Ambiguous, got {other:?}"),
        };
        assert_eq!(
            pair_star,
            ("E + (E * E)".to_string(), "(E + E) * E".to_string())
        );

        // Reduce wins on `+` over `+` (%left): `(E + E) + E` chosen over `E + (E + E)`.
        let reduce_won_plus = diags
            .shift_reduce_resolved_reduce_counterexamples
            .iter()
            .find(|((term, _), _)| *term == TerminalSymbol::Terminal("+"))
            .map(|(_, v)| v)
            .expect("expected resolved-reduce counterexample on '+'");
        let rendered_plus: Vec<(String, String)> = reduce_won_plus
            .iter()
            .filter_map(|ce| match ce {
                ConflictCounterexample::Ambiguous {
                    branch1_tree,
                    branch2_tree,
                    ..
                } => Some(format_derivation_pair(
                    branch1_tree,
                    branch2_tree,
                    fmt_term,
                    fmt_nonterm,
                )),
                _ => None,
            })
            .collect();
        assert!(
            rendered_plus.contains(&("(E + E) + E".to_string(), "E + (E + E)".to_string(),)),
            "expected `(E + E) + E` vs `E + (E + E)`, got: {rendered_plus:?}"
        );
    }

    #[test]
    fn dangling_else_produces_clear_nested_if_trees() {
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("S"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::Terminal(TerminalSymbol::Terminal("if")),
                Symbol::Terminal(TerminalSymbol::Terminal("then")),
                Symbol::NonTerminal("S"),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::Terminal(TerminalSymbol::Terminal("if")),
                Symbol::Terminal(TerminalSymbol::Terminal("then")),
                Symbol::NonTerminal("S"),
                Symbol::Terminal(TerminalSymbol::Terminal("else")),
                Symbol::NonTerminal("S"),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("stmt"))],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();

        let else_ces = diags
            .shift_reduce_counterexamples
            .iter()
            .find(|((term, _), _)| *term == TerminalSymbol::Terminal("else"))
            .map(|(_, v)| v)
            .expect("expected counterexample for dangling else");
        let pair = match &else_ces[0] {
            ConflictCounterexample::Ambiguous {
                branch1_tree,
                branch2_tree,
                ..
            } => format_derivation_pair(branch1_tree, branch2_tree, fmt_term, fmt_nonterm),
            other => panic!("expected Ambiguous, got {other:?}"),
        };
        assert_eq!(
            pair,
            (
                "if then (if then S) else S".to_string(),
                "if then (if then S else S)".to_string(),
            )
        );
    }

    #[test]
    fn reduce_reduce_ambiguity_and_dprec_resolution() {
        // Unresolved R/R: S -> A | B; A -> num; B -> num;
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("S"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule("S", vec![Symbol::NonTerminal("A")], Precedence::None, 0);
        g.add_rule("S", vec![Symbol::NonTerminal("B")], Precedence::None, 0);
        g.add_rule(
            "A",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            0,
        );
        g.add_rule(
            "B",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();
        let rr_ces = diags
            .reduce_reduce_counterexamples
            .values()
            .next()
            .expect("expected R/R counterexample");
        match &rr_ces[0] {
            ConflictCounterexample::Ambiguous {
                branch1_tree,
                branch2_tree,
                zero_token_merge,
                ..
            } => {
                assert!(*zero_token_merge);
                let pair =
                    format_derivation_pair(branch1_tree, branch2_tree, fmt_term, fmt_nonterm);
                assert_eq!(pair, ("A(num)".to_string(), "B(num)".to_string()));
            }
            other => panic!("expected Ambiguous, got {other:?}"),
        }

        // Resolved R/R with %dprec: B has higher priority than A.
        let mut g2: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g2.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("S"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g2.add_rule("S", vec![Symbol::NonTerminal("A")], Precedence::None, 0);
        g2.add_rule("S", vec![Symbol::NonTerminal("B")], Precedence::None, 0);
        g2.add_rule(
            "A",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            1,
        );
        g2.add_rule(
            "B",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            2,
        );
        let mut diags2 = DiagnosticCollector::new(true);
        g2.build("S'", &mut diags2).unwrap();
        let rr_res = diags2
            .reduce_reduce_resolved_counterexamples
            .values()
            .next()
            .expect("expected resolved R/R counterexample");
        match &rr_res[0] {
            ConflictCounterexample::Ambiguous {
                branch1_tree,
                branch2_tree,
                ..
            } => {
                let pair =
                    format_derivation_pair(branch1_tree, branch2_tree, fmt_term, fmt_nonterm);
                assert_eq!(pair, ("B(num)".to_string(), "A(num)".to_string()));
            }
            other => panic!("expected Ambiguous, got {other:?}"),
        }
    }

    #[test]
    fn unambiguous_lr2_conflict_classified_as_lookahead_conflict() {
        // S -> A ',' ';' | B ',' '.'; A -> id; B -> id;
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("S"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::NonTerminal("A"),
                Symbol::Terminal(TerminalSymbol::Terminal(",")),
                Symbol::Terminal(TerminalSymbol::Terminal(";")),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::NonTerminal("B"),
                Symbol::Terminal(TerminalSymbol::Terminal(",")),
                Symbol::Terminal(TerminalSymbol::Terminal(".")),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "A",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("id"))],
            Precedence::None,
            0,
        );
        g.add_rule(
            "B",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("id"))],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();

        let rr_ces = diags
            .reduce_reduce_counterexamples
            .values()
            .next()
            .expect("expected lookahead conflict report");
        match &rr_ces[0] {
            ConflictCounterexample::LookaheadConflict {
                bound: Some(LookaheadBound { tokens: 2, .. }),
                lookahead,
                branch1_next,
                branch2_next,
                ..
            } => {
                assert_eq!(*lookahead, TerminalSymbol::Terminal(","));
                assert_eq!(branch1_next, &vec![TerminalSymbol::Terminal(";")]);
                assert_eq!(branch2_next, &vec![TerminalSymbol::Terminal(".")]);
            }
            other => panic!("expected LookaheadConflict, got {other:?}"),
        }
    }

    #[test]
    fn shift_first_order_puts_shift_branch_first() {
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule_with_shift_reduce_order(
            "E",
            vec![
                Symbol::NonTerminal("E"),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
                Symbol::NonTerminal("E"),
            ],
            Precedence::None,
            0,
            Some(ShiftReduceOrder::ShiftFirst),
        );
        g.add_rule(
            "E",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("num"))],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();
        let ces = diags.shift_reduce_counterexamples.values().next().unwrap();
        match &ces[0] {
            ConflictCounterexample::Ambiguous {
                branch1_action,
                branch2_action,
                branch1_tree,
                branch2_tree,
                ..
            } => {
                assert!(matches!(branch1_action, ConflictAction::Shift { .. }));
                assert!(matches!(branch2_action, ConflictAction::Reduce { .. }));
                let pair =
                    format_derivation_pair(branch1_tree, branch2_tree, fmt_term, fmt_nonterm);
                assert_eq!(pair, ("E + (E + E)".to_string(), "(E + E) + E".to_string()));
            }
            other => panic!("expected Ambiguous, got {other:?}"),
        }
    }

    #[test]
    fn multiple_reduces_and_shifts_in_one_conflict_are_all_analyzed() {
        // N = 2 reduces (A -> id, B -> id) and M = 2 shift items (C -> id • '+', D -> id • '+' 'x')
        // on lookahead '+':
        // S -> A '+' 'a' | B '+' 'a' | C 'a' | D
        let mut g: Grammar<TerminalSymbol<&'static str>, &'static str> = Grammar::new();
        g.add_rule(
            "S'",
            vec![
                Symbol::NonTerminal("S"),
                Symbol::Terminal(TerminalSymbol::Eof),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::NonTerminal("A"),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
                Symbol::Terminal(TerminalSymbol::Terminal("a")),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::NonTerminal("B"),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
                Symbol::Terminal(TerminalSymbol::Terminal("a")),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "S",
            vec![
                Symbol::NonTerminal("C"),
                Symbol::Terminal(TerminalSymbol::Terminal("a")),
            ],
            Precedence::None,
            0,
        );
        g.add_rule("S", vec![Symbol::NonTerminal("D")], Precedence::None, 0);
        g.add_rule(
            "A",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("id"))],
            Precedence::None,
            0,
        );
        g.add_rule(
            "B",
            vec![Symbol::Terminal(TerminalSymbol::Terminal("id"))],
            Precedence::None,
            0,
        );
        g.add_rule(
            "C",
            vec![
                Symbol::Terminal(TerminalSymbol::Terminal("id")),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
            ],
            Precedence::None,
            0,
        );
        g.add_rule(
            "D",
            vec![
                Symbol::Terminal(TerminalSymbol::Terminal("id")),
                Symbol::Terminal(TerminalSymbol::Terminal("+")),
                Symbol::Terminal(TerminalSymbol::Terminal("x")),
            ],
            Precedence::None,
            0,
        );

        let mut diags = DiagnosticCollector::new(true);
        g.build("S'", &mut diags).unwrap();

        let ces = diags
            .shift_reduce_counterexamples
            .values()
            .next()
            .expect("expected counterexamples for N-reduce/M-shift conflict");
        // Should find ambiguities for both A vs Shift and B vs Shift (at least 2 examples).
        let ambiguous_count = ces
            .iter()
            .filter(|ce| matches!(ce, ConflictCounterexample::Ambiguous { .. }))
            .count();
        assert!(
            ambiguous_count >= 2,
            "expected at least 2 distinct ambiguities for N=2 reduces vs M=2 shifts, got: {ces:?}"
        );
    }
}
