//! Runtime parser table layouts and access traits.
//!
//! This module is the public home for parser table layouts used by generated parsers.

use crate::parser::nonterminal::NonTerminal;
use crate::parser::state::IntermediateChain;
use crate::parser::state::IntermediateState;
use crate::parser::terminalclass::TerminalClass;
use crate::production::ShiftReduceOrder;

/// For state, terminal and class indices, we use the most compact integer type that can hold the maximum value.
/// This trait defines the conversion between {u8, u16, u32, usize} <-> usize.
pub trait Index: Copy {
    fn into_usize(self) -> usize;
    fn from_usize_unchecked(value: usize) -> Self;
}

impl Index for usize {
    fn into_usize(self) -> usize {
        self
    }
    fn from_usize_unchecked(value: usize) -> Self {
        value
    }
}

impl Index for u8 {
    fn into_usize(self) -> usize {
        self as usize
    }
    fn from_usize_unchecked(value: usize) -> Self {
        debug_assert!(
            value <= u8::MAX as usize,
            "value {} out of bounds for u8",
            value
        );
        value as u8
    }
}

impl Index for u16 {
    fn into_usize(self) -> usize {
        self as usize
    }
    fn from_usize_unchecked(value: usize) -> Self {
        debug_assert!(
            value <= u16::MAX as usize,
            "value {} out of bounds for u16",
            value
        );
        value as u16
    }
}

impl Index for u32 {
    fn into_usize(self) -> usize {
        self as usize
    }
    fn from_usize_unchecked(value: usize) -> Self {
        debug_assert!(
            value <= u32::MAX as usize,
            "value {} out of bounds for u32",
            value
        );
        value as u32
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ShiftTarget<StateIndex> {
    pub state: StateIndex,
    /// true if the data should be pushed, false if data should not be pushed (so `Empty` tag will be pushed)
    pub push: bool,
}

/// Result of stepping a compressed linear terminal-shift chain at `(state, offset)`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct ChainStep<TermClass, StateIndex> {
    /// Expected terminal class at this chain offset.
    pub expected: TermClass,
    /// Shift target (the chain state itself for intermediate steps, or `target_state` on exit).
    pub target: ShiftTarget<StateIndex>,
    /// Next `sub_offset` to store after shifting (`offset + 1` for intermediate steps, or `0` on exit).
    pub next_offset: u16,
}

#[derive(Debug, Clone, Copy)]
struct ChainEntry<StateIndex> {
    start: u32,
    len: u16,
    target: StateIndex,
}

#[derive(Debug, Clone)]
struct ChainTable<TermClass, StateIndex> {
    /// Maps each LR state index to `Some(chain_idx)` or `None`.
    /// Left completely empty when no chains exist so non-chain grammars pay zero memory overhead.
    state_to_chain: Vec<Option<u32>>,
    /// Per-chain metadata (`start` into `steps`, `len`, and `target` exit state).
    chains: Vec<ChainEntry<StateIndex>>,
    /// Flattened `(expected_term_class, push_data)` steps for all chains.
    steps: Vec<(TermClass, bool)>,
}

impl<TermClass, StateIndex> ChainTable<TermClass, StateIndex> {
    fn build(
        state_count: usize,
        chains_by_state: Vec<(usize, IntermediateChain<TermClass>)>,
    ) -> Self
    where
        TermClass: TerminalClass,
        StateIndex: Index,
    {
        if chains_by_state.is_empty() {
            return ChainTable {
                state_to_chain: Vec::new(),
                chains: Vec::new(),
                steps: Vec::new(),
            };
        }

        let mut state_to_chain = vec![None; state_count];
        let mut chains = Vec::with_capacity(chains_by_state.len());
        let total_steps: usize = chains_by_state.iter().map(|(_, c)| c.steps.len()).sum();
        let mut steps = Vec::with_capacity(total_steps);

        for (state_idx, chain) in chains_by_state {
            debug_assert!(chain.steps.len() >= 2 && chain.steps.len() <= u16::MAX as usize);
            // Chain states only match regular terminals (never `ERROR` or `EOF`) and have no
            // reductions, so panic-mode unwinding (`ERROR`) can never stop inside a chain state.
            debug_assert!(
                chain.steps.iter().all(|(term, _)| {
                    term.to_usize() != TermClass::ERROR.to_usize()
                        && term.to_usize() != TermClass::EOF.to_usize()
                }),
                "chain state {} must not match ERROR or EOF",
                state_idx
            );
            let chain_idx = u32::try_from(chains.len()).expect("chain count exceeds u32::MAX");
            let start = u32::try_from(steps.len()).expect("chain step count exceeds u32::MAX");
            let len = chain.steps.len() as u16;
            state_to_chain[state_idx] = Some(chain_idx);
            chains.push(ChainEntry {
                start,
                len,
                target: StateIndex::from_usize_unchecked(chain.target),
            });
            steps.extend(chain.steps);
        }

        ChainTable {
            state_to_chain,
            chains,
            steps,
        }
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.state_to_chain.get(state).is_some_and(Option::is_some)
    }

    #[inline]
    fn chain_step(&self, state: usize, offset: usize) -> Option<ChainStep<TermClass, StateIndex>>
    where
        TermClass: Copy,
        StateIndex: Index,
    {
        let chain_idx = (*self.state_to_chain.get(state)?)?;
        let entry = self.chains[chain_idx as usize];
        debug_assert!(
            offset < entry.len as usize,
            "chain offset {} out of bounds for chain state {} (len {})",
            offset,
            state,
            entry.len
        );
        let (expected, push) = self.steps[entry.start as usize + offset];
        let is_last = offset + 1 == entry.len as usize;
        let (target_state, next_offset) = if is_last {
            (entry.target, 0)
        } else {
            (StateIndex::from_usize_unchecked(state), (offset + 1) as u16)
        };
        Some(ChainStep {
            expected,
            target: ShiftTarget::new(target_state, push),
            next_offset,
        })
    }
}

impl<StateIndex> ShiftTarget<StateIndex> {
    #[inline]
    pub fn new(state: StateIndex, push: bool) -> Self {
        ShiftTarget { state, push }
    }
}

impl ShiftTarget<usize> {
    #[inline]
    fn compact<StateIndex: Index>(self) -> ShiftTarget<StateIndex> {
        ShiftTarget {
            state: StateIndex::from_usize_unchecked(self.state),
            push: self.push,
        }
    }
}

/// Hot-path information for a production rule.
///
/// The full production token list is useful for diagnostics and debug output, but parsing only
/// needs the left-hand side and right-hand-side length.
#[derive(Debug, Clone, Copy)]
pub struct RuleInfo<NonTerm> {
    pub lhs: NonTerm,
    pub len: usize,
}

/// Intermediate flat parser table data used by generated code before converting to a concrete
/// dense or sparse runtime layout.
pub struct IntermediateTables<TermClass, NonTerm> {
    /// One decoded transition/action row per LR state.
    pub state_rows: Vec<IntermediateState<TermClass, NonTerm>>,
    pub rules: Vec<RuleInfo<NonTerm>>,
}

/// Since non-deterministic parsers can have multiple reduce rules for a single terminal,
/// we need to handle the set of reduce rules efficiently, usually 2~3 items.
/// this trait implements the stack-allocated vector for this purpose.
pub trait ReduceRules {
    const CAP: usize;
    type RuleIndex: Index;

    fn to_iter(&self) -> impl ExactSizeIterator<Item = Self::RuleIndex> + Clone;
    fn from_set<RuleIndexFrom: TryInto<Self::RuleIndex>>(set: Vec<RuleIndexFrom>) -> Self;
}

/// Terminal action stored in the runtime action table.
///
/// Shift and reduce entries are merged into one lookup key because the parser hot path always asks
/// the same `(state, terminal_class)` question before deciding whether to reduce or shift. Keeping
/// both actions together avoids probing two independent maps for the common LR step.
#[derive(Debug, Clone)]
pub enum TermAction<RuleContainer, StateIndex> {
    /// Shift the lookahead terminal into the target state.
    Shift(ShiftTarget<StateIndex>),
    /// Reduce by one or more production rules.
    Reduce(RuleContainer),
    /// A shift/reduce conflict remaining in GLR mode; DFS explores reductions before shifting.
    ReduceThenShift(ShiftTarget<StateIndex>, RuleContainer),
    /// A shift/reduce conflict remaining in GLR mode; DFS explores shifting before reductions.
    ShiftThenReduce(ShiftTarget<StateIndex>, RuleContainer),
}

/// Borrowed view of a terminal action.
///
/// The action table owns reduce-rule containers, but parsing only needs to inspect them while the
/// table is borrowed. This lightweight view lets the context obtain both shift and reduce sides
/// from a single table lookup without cloning the reduce container.
#[derive(Debug)]
pub enum TermActionRef<'a, RuleContainer, StateIndex> {
    Shift(ShiftTarget<StateIndex>),
    Reduce(&'a RuleContainer),
    ReduceThenShift(ShiftTarget<StateIndex>, &'a RuleContainer),
    ShiftThenReduce(ShiftTarget<StateIndex>, &'a RuleContainer),
}

impl<'a, RuleContainer, StateIndex: Copy> Copy for TermActionRef<'a, RuleContainer, StateIndex> {}

impl<'a, RuleContainer, StateIndex: Copy> Clone for TermActionRef<'a, RuleContainer, StateIndex> {
    fn clone(&self) -> Self {
        *self
    }
}

impl<'a, RuleContainer, StateIndex: Copy> TermActionRef<'a, RuleContainer, StateIndex> {
    #[inline]
    pub fn shift(self) -> Option<ShiftTarget<StateIndex>> {
        match self {
            TermActionRef::Shift(shift)
            | TermActionRef::ReduceThenShift(shift, _)
            | TermActionRef::ShiftThenReduce(shift, _) => Some(shift),
            TermActionRef::Reduce(_) => None,
        }
    }

    #[inline]
    pub fn reduce(self) -> Option<&'a RuleContainer> {
        match self {
            TermActionRef::Reduce(reduce)
            | TermActionRef::ReduceThenShift(_, reduce)
            | TermActionRef::ShiftThenReduce(_, reduce) => Some(reduce),
            TermActionRef::Shift(_) => None,
        }
    }

    #[inline]
    pub fn shift_reduce_order(self) -> ShiftReduceOrder {
        match self {
            TermActionRef::ShiftThenReduce(_, _) => ShiftReduceOrder::ShiftFirst,
            TermActionRef::Shift(_)
            | TermActionRef::Reduce(_)
            | TermActionRef::ReduceThenShift(_, _) => ShiftReduceOrder::ReduceFirst,
        }
    }
}

impl<RuleContainer, StateIndex: Copy> TermAction<RuleContainer, StateIndex> {
    #[inline]
    fn as_ref(&self) -> TermActionRef<'_, RuleContainer, StateIndex> {
        match self {
            TermAction::Shift(shift) => TermActionRef::Shift(*shift),
            TermAction::Reduce(reduce) => TermActionRef::Reduce(reduce),
            TermAction::ReduceThenShift(shift, reduce) => {
                TermActionRef::ReduceThenShift(*shift, reduce)
            }
            TermAction::ShiftThenReduce(shift, reduce) => {
                TermActionRef::ShiftThenReduce(*shift, reduce)
            }
        }
    }
}

/// A trait representing the whole parser table.
///
/// Contexts keep a `&'static ParserTables` reference initialized in `Context::new`, so feeding
/// tokens does not repeatedly pass through `Parser::get_tables()` or `OnceLock`. Implementations are
/// free to choose dense or sparse storage while presenting the same action/goto/rule accessors.
pub trait ParserTables {
    type TermClass: TerminalClass;
    type NonTerm: NonTerminal;
    type ReduceRules: ReduceRules;
    type StateIndex: Index;

    /// Returns the merged terminal action for `(state, terminal_class)`.
    ///
    /// This is the primary hot-path accessor. Callers that need both shift and reduce information
    /// should use this once instead of calling `shift_goto_class` and `reduce` separately.
    fn term_action(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>>;

    fn shift_goto_class(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<ShiftTarget<Self::StateIndex>> {
        self.term_action(state, class)
            .and_then(TermActionRef::shift)
    }

    /// Returns the goto transition after reducing to `nonterm`.
    fn shift_goto_nonterm(
        &self,
        state: usize,
        nonterm: Self::NonTerm,
    ) -> Option<ShiftTarget<Self::StateIndex>>;

    fn reduce(&self, state: usize, class: Self::TermClass) -> Option<&Self::ReduceRules> {
        self.term_action(state, class)
            .and_then(TermActionRef::reduce)
    }

    fn is_accept(&self, state: usize) -> bool;

    /// If `state` is a compressed linear terminal-shift chain state, returns the step at `offset`.
    /// Returns `None` if `state` is not a chain state.
    fn chain_step(
        &self,
        _state: usize,
        _offset: usize,
    ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
        None
    }

    /// Returns `true` if `state` is a compressed linear terminal-shift chain state.
    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.chain_step(state, 0).is_some()
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_;

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_;

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_;

    /// Returns compact rule metadata used while reducing.
    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm>;

    fn state_count(&self) -> usize;

    fn rule_count(&self) -> usize;
}

/// For deterministic parser behavior
impl<Integral: Index + Copy> ReduceRules for Integral {
    const CAP: usize = 1;
    type RuleIndex = Integral;

    fn to_iter(&self) -> impl ExactSizeIterator<Item = Self::RuleIndex> + Clone {
        std::iter::once(*self)
    }
    fn from_set<RuleIndexFrom: TryInto<Self::RuleIndex>>(set: Vec<RuleIndexFrom>) -> Self {
        debug_assert!(set.len() == 1, "Expected a single element set");
        set.into_iter().next().unwrap().try_into().ok().unwrap()
    }
}

pub use arrayvec::ArrayVec;
impl<T: Index, const CAP: usize> ReduceRules for ArrayVec<T, CAP> {
    const CAP: usize = CAP;
    type RuleIndex = T;

    fn to_iter(&self) -> impl ExactSizeIterator<Item = Self::RuleIndex> + Clone {
        self.iter().copied()
    }
    fn from_set<RuleIndexFrom: TryInto<Self::RuleIndex>>(set: Vec<RuleIndexFrom>) -> Self {
        set.into_iter()
            .map(|value| value.try_into().ok().unwrap())
            .collect()
    }
}

#[derive(Debug, Clone)]
pub struct SparseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex> {
    /// Row boundaries into `term_actions`; row `s` is `term_offsets[s]..term_offsets[s + 1]`.
    term_offsets: Vec<usize>,
    /// Sorted `(terminal_class, action)` pairs for all states concatenated together.
    ///
    /// Sparse rows avoid allocating empty slots for terminal classes that never appear in a state.
    /// Small rows use linear search because LR rows are often tiny; larger rows use binary search.
    term_actions: Vec<(TermClass, TermAction<RuleContainer, StateIndex>)>,
    /// Row boundaries into `nonterm_goto`.
    nonterm_offsets: Vec<usize>,
    /// Sorted `(nonterminal, goto)` pairs for all states concatenated together.
    nonterm_goto: Vec<(NonTerm, ShiftTarget<StateIndex>)>,
    /// Compact rule metadata indexed by reduce rule id.
    rules: Vec<RuleInfo<NonTerm>>,
    /// Compressed linear terminal-shift chain storage.
    chains: ChainTable<TermClass, StateIndex>,
}

impl<TermClass, NonTerm, RuleContainer, StateIndex> From<IntermediateTables<TermClass, NonTerm>>
    for SparseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex>
where
    TermClass: TerminalClass + Ord,
    NonTerm: NonTerminal + Ord,
    StateIndex: Index,
    RuleContainer: ReduceRules,
    RuleContainer::RuleIndex: TryFrom<usize>,
{
    fn from(intermediate: IntermediateTables<TermClass, NonTerm>) -> Self {
        let state_count = intermediate.state_rows.len();
        let mut term_offsets = Vec::with_capacity(state_count + 1);
        let mut term_actions = Vec::new();
        let mut nonterm_offsets = Vec::with_capacity(state_count + 1);
        let mut nonterm_goto = Vec::new();
        let mut chains_by_state = Vec::new();

        term_offsets.push(0);
        nonterm_offsets.push(0);

        for (state_idx, state) in intermediate.state_rows.into_iter().enumerate() {
            if let Some(chain) = state.chain {
                debug_assert!(state.shift_goto_map_term.is_empty());
                debug_assert!(state.shift_goto_map_nonterm.is_empty());
                debug_assert!(state.reduce_map.is_empty());
                chains_by_state.push((state_idx, chain));
            }
            // Merge the separately serialized shift and reduce maps into one sorted action row.
            // The generated source stays compact, while the runtime table answers the hot-path
            // terminal lookup with a single probe.
            let mut shifts = state.shift_goto_map_term.into_iter().peekable();
            let mut reduces = state.reduce_map.into_iter().peekable();
            let mut shift_firsts = state.shift_first_terms.into_iter().peekable();

            while shifts.peek().is_some() || reduces.peek().is_some() {
                match (shifts.peek(), reduces.peek()) {
                    (Some((shift_term, _)), Some((reduce_term, _))) => {
                        use std::cmp::Ordering;
                        match shift_term.cmp(reduce_term) {
                            Ordering::Less => {
                                let (term, shift) = shifts.next().unwrap();
                                term_actions.push((term, TermAction::Shift(shift.compact())));
                            }
                            Ordering::Equal => {
                                let (term, shift) = shifts.next().unwrap();
                                let (_, rules) = reduces.next().unwrap();
                                while shift_firsts.peek().is_some_and(|t| t < &term) {
                                    shift_firsts.next();
                                }
                                let action = if shift_firsts.peek() == Some(&term) {
                                    shift_firsts.next();
                                    TermAction::ShiftThenReduce(
                                        shift.compact(),
                                        RuleContainer::from_set(rules),
                                    )
                                } else {
                                    TermAction::ReduceThenShift(
                                        shift.compact(),
                                        RuleContainer::from_set(rules),
                                    )
                                };
                                term_actions.push((term, action));
                            }
                            Ordering::Greater => {
                                let (term, rules) = reduces.next().unwrap();
                                term_actions.push((
                                    term,
                                    TermAction::Reduce(RuleContainer::from_set(rules)),
                                ));
                            }
                        }
                    }
                    (Some(_), None) => {
                        let (term, shift) = shifts.next().unwrap();
                        term_actions.push((term, TermAction::Shift(shift.compact())));
                    }
                    (None, Some(_)) => {
                        let (term, rules) = reduces.next().unwrap();
                        term_actions
                            .push((term, TermAction::Reduce(RuleContainer::from_set(rules))));
                    }
                    (None, None) => unreachable!(),
                }
            }
            term_offsets.push(term_actions.len());

            nonterm_goto.extend(
                state
                    .shift_goto_map_nonterm
                    .into_iter()
                    .map(|(nonterm, target)| (nonterm, target.compact())),
            );
            nonterm_offsets.push(nonterm_goto.len());
        }

        SparseFlatTables {
            term_offsets,
            term_actions,
            nonterm_offsets,
            nonterm_goto,
            rules: intermediate.rules,
            chains: ChainTable::build(state_count, chains_by_state),
        }
    }
}

impl<TermClass, NonTerm, RuleContainer, StateIndex> ParserTables
    for SparseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex>
where
    TermClass: TerminalClass + Ord,
    NonTerm: NonTerminal + Ord,
    RuleContainer: ReduceRules,
    StateIndex: Index,
{
    type TermClass = TermClass;
    type NonTerm = NonTerm;
    type ReduceRules = RuleContainer;
    type StateIndex = StateIndex;

    fn term_action(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
        let row = &self.term_actions[self.term_offsets[state]..self.term_offsets[state + 1]];
        if row.len() <= 8 {
            row.iter()
                .find(|(term, _)| *term == class)
                .map(|(_, action)| action.as_ref())
        } else {
            row.binary_search_by_key(&class, |(term, _)| *term)
                .ok()
                .map(|idx| row[idx].1.as_ref())
        }
    }

    fn shift_goto_nonterm(
        &self,
        state: usize,
        nonterm: Self::NonTerm,
    ) -> Option<ShiftTarget<Self::StateIndex>> {
        let row = &self.nonterm_goto[self.nonterm_offsets[state]..self.nonterm_offsets[state + 1]];
        if row.len() <= 8 {
            row.iter()
                .find(|(key, _)| *key == nonterm)
                .map(|(_, target)| *target)
        } else {
            row.binary_search_by_key(&nonterm, |(key, _)| *key)
                .ok()
                .map(|idx| row[idx].1)
        }
    }

    fn is_accept(&self, state: usize) -> bool {
        self.term_offsets[state] == self.term_offsets[state + 1]
            && self.nonterm_offsets[state] == self.nonterm_offsets[state + 1]
            && !self.chains.is_chain_state(state)
    }

    #[inline]
    fn chain_step(
        &self,
        state: usize,
        offset: usize,
    ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
        self.chains.chain_step(state, offset)
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.chains.is_chain_state(state)
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        self.term_actions[self.term_offsets[state]..self.term_offsets[state + 1]]
            .iter()
            .filter_map(|(term, action)| match action {
                TermAction::Shift(_)
                | TermAction::ReduceThenShift(_, _)
                | TermAction::ShiftThenReduce(_, _) => Some(*term),
                TermAction::Reduce(_) => None,
            })
    }

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_ {
        self.nonterm_goto[self.nonterm_offsets[state]..self.nonterm_offsets[state + 1]]
            .iter()
            .map(|(nonterm, _)| *nonterm)
    }

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        self.term_actions[self.term_offsets[state]..self.term_offsets[state + 1]]
            .iter()
            .filter_map(|(_, action)| match action {
                TermAction::Reduce(rules)
                | TermAction::ReduceThenShift(_, rules)
                | TermAction::ShiftThenReduce(_, rules) => Some(rules),
                TermAction::Shift(_) => None,
            })
            .flat_map(RuleContainer::to_iter)
    }

    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm> {
        &self.rules[rule]
    }

    fn state_count(&self) -> usize {
        self.term_offsets.len() - 1
    }

    fn rule_count(&self) -> usize {
        self.rules.len()
    }
}

#[derive(Debug, Clone)]
pub struct DenseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex> {
    /// Row boundaries into `term_actions`.
    term_offsets: Vec<usize>,
    /// Minimum terminal-class index represented by each dense terminal row.
    term_mins: Vec<usize>,
    /// Dense terminal action slots for all rows concatenated together.
    ///
    /// Each row only spans its own `min..=max` terminal range, preserving the existing auto-layout
    /// memory heuristic while still avoiding one allocation per state.
    term_actions: Vec<Option<TermAction<RuleContainer, StateIndex>>>,
    /// Row boundaries into `term_keys`, used for diagnostics and expected-token reporting.
    term_keys_offsets: Vec<usize>,
    /// Terminal classes that have a shift side in each row.
    term_keys: Vec<TermClass>,
    /// Row boundaries into `nonterm_goto`.
    nonterm_offsets: Vec<usize>,
    /// Minimum nonterminal index represented by each dense goto row.
    nonterm_mins: Vec<usize>,
    /// Dense nonterminal goto slots for all rows concatenated together.
    nonterm_goto: Vec<Option<ShiftTarget<StateIndex>>>,
    /// Row boundaries into `nonterm_keys`.
    nonterm_keys_offsets: Vec<usize>,
    /// Nonterminal keys present in each goto row.
    nonterm_keys: Vec<NonTerm>,
    /// Compact rule metadata indexed by reduce rule id.
    rules: Vec<RuleInfo<NonTerm>>,
    /// Compressed linear terminal-shift chain storage.
    chains: ChainTable<TermClass, StateIndex>,
}

impl<TermClass, NonTerm, RuleContainer, StateIndex> From<IntermediateTables<TermClass, NonTerm>>
    for DenseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex>
where
    TermClass: TerminalClass + Ord,
    NonTerm: NonTerminal + Ord,
    StateIndex: Index,
    RuleContainer: Clone + ReduceRules,
    RuleContainer::RuleIndex: TryFrom<usize>,
{
    fn from(intermediate: IntermediateTables<TermClass, NonTerm>) -> Self {
        let state_count = intermediate.state_rows.len();
        let mut term_offsets = Vec::with_capacity(state_count + 1);
        let mut term_mins = Vec::with_capacity(state_count);
        let mut term_actions = Vec::new();
        let mut term_keys_offsets = Vec::with_capacity(state_count + 1);
        let mut term_keys = Vec::new();

        let mut nonterm_offsets = Vec::with_capacity(state_count + 1);
        let mut nonterm_mins = Vec::with_capacity(state_count);
        let mut nonterm_goto = Vec::new();
        let mut nonterm_keys_offsets = Vec::with_capacity(state_count + 1);
        let mut nonterm_keys = Vec::new();
        let mut chains_by_state = Vec::new();

        term_offsets.push(0);
        term_keys_offsets.push(0);
        nonterm_offsets.push(0);
        nonterm_keys_offsets.push(0);

        for (state_idx, state) in intermediate.state_rows.into_iter().enumerate() {
            if let Some(chain) = state.chain {
                debug_assert!(state.shift_goto_map_term.is_empty());
                debug_assert!(state.shift_goto_map_nonterm.is_empty());
                debug_assert!(state.reduce_map.is_empty());
                chains_by_state.push((state_idx, chain));
            }
            // Build a per-row dense terminal span, then append it to the shared backing vector.
            // This keeps direct indexing inside a row without paying for a full
            // `states * terminal_classes` matrix.
            let term_min = state
                .shift_goto_map_term
                .first()
                .map(|(term, _)| term.to_usize())
                .into_iter()
                .chain(state.reduce_map.first().map(|(term, _)| term.to_usize()))
                .min();
            let term_max = state
                .shift_goto_map_term
                .last()
                .map(|(term, _)| term.to_usize())
                .into_iter()
                .chain(state.reduce_map.last().map(|(term, _)| term.to_usize()))
                .max();
            let term_min = term_min.unwrap_or(0);
            let term_len = term_max.map(|max| max - term_min + 1).unwrap_or(0);
            let term_base = term_actions.len();
            term_mins.push(term_min);
            term_actions.resize_with(term_base + term_len, || None);

            let mut shifts = state.shift_goto_map_term.into_iter().peekable();
            let mut reduces = state.reduce_map.into_iter().peekable();
            let mut shift_firsts = state.shift_first_terms.into_iter().peekable();
            while shifts.peek().is_some() || reduces.peek().is_some() {
                match (shifts.peek(), reduces.peek()) {
                    (Some((shift_term, _)), Some((reduce_term, _))) => {
                        use std::cmp::Ordering;
                        match shift_term.cmp(reduce_term) {
                            Ordering::Less => {
                                let (term, shift) = shifts.next().unwrap();
                                let idx = term_base + term.to_usize() - term_min;
                                term_actions[idx] = Some(TermAction::Shift(shift.compact()));
                                term_keys.push(term);
                            }
                            Ordering::Equal => {
                                let (term, shift) = shifts.next().unwrap();
                                let (_, rules) = reduces.next().unwrap();
                                let idx = term_base + term.to_usize() - term_min;
                                while shift_firsts.peek().is_some_and(|t| t < &term) {
                                    shift_firsts.next();
                                }
                                let action = if shift_firsts.peek() == Some(&term) {
                                    shift_firsts.next();
                                    TermAction::ShiftThenReduce(
                                        shift.compact(),
                                        RuleContainer::from_set(rules),
                                    )
                                } else {
                                    TermAction::ReduceThenShift(
                                        shift.compact(),
                                        RuleContainer::from_set(rules),
                                    )
                                };
                                term_actions[idx] = Some(action);
                                term_keys.push(term);
                            }
                            Ordering::Greater => {
                                let (term, rules) = reduces.next().unwrap();
                                let idx = term_base + term.to_usize() - term_min;
                                term_actions[idx] =
                                    Some(TermAction::Reduce(RuleContainer::from_set(rules)));
                            }
                        }
                    }
                    (Some(_), None) => {
                        let (term, shift) = shifts.next().unwrap();
                        let idx = term_base + term.to_usize() - term_min;
                        term_actions[idx] = Some(TermAction::Shift(shift.compact()));
                        term_keys.push(term);
                    }
                    (None, Some(_)) => {
                        let (term, rules) = reduces.next().unwrap();
                        let idx = term_base + term.to_usize() - term_min;
                        term_actions[idx] =
                            Some(TermAction::Reduce(RuleContainer::from_set(rules)));
                    }
                    (None, None) => unreachable!(),
                }
            }
            term_offsets.push(term_actions.len());
            term_keys_offsets.push(term_keys.len());

            let nonterm_min = state
                .shift_goto_map_nonterm
                .first()
                .map(|(nonterm, _)| nonterm.to_usize())
                .unwrap_or(0);
            let nonterm_len = state
                .shift_goto_map_nonterm
                .last()
                .map(|(nonterm, _)| nonterm.to_usize() - nonterm_min + 1)
                .unwrap_or(0);
            let nonterm_base = nonterm_goto.len();
            nonterm_mins.push(nonterm_min);
            nonterm_goto.resize_with(nonterm_base + nonterm_len, || None);
            for (nonterm, target) in state.shift_goto_map_nonterm {
                let idx = nonterm_base + nonterm.to_usize() - nonterm_min;
                nonterm_goto[idx] = Some(target.compact());
                nonterm_keys.push(nonterm);
            }
            nonterm_offsets.push(nonterm_goto.len());
            nonterm_keys_offsets.push(nonterm_keys.len());
        }

        DenseFlatTables {
            term_offsets,
            term_mins,
            term_actions,
            term_keys_offsets,
            term_keys,
            nonterm_offsets,
            nonterm_mins,
            nonterm_goto,
            nonterm_keys_offsets,
            nonterm_keys,
            rules: intermediate.rules,
            chains: ChainTable::build(state_count, chains_by_state),
        }
    }
}

impl<TermClass, NonTerm, RuleContainer, StateIndex> ParserTables
    for DenseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex>
where
    TermClass: TerminalClass + Ord,
    NonTerm: NonTerminal + Ord,
    RuleContainer: ReduceRules,
    StateIndex: Index,
{
    type TermClass = TermClass;
    type NonTerm = NonTerm;
    type ReduceRules = RuleContainer;
    type StateIndex = StateIndex;

    fn term_action(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
        let idx = class.to_usize().wrapping_sub(self.term_mins[state]);
        let row_len = self.term_offsets[state + 1] - self.term_offsets[state];
        if idx >= row_len {
            return None;
        }
        self.term_actions[self.term_offsets[state] + idx]
            .as_ref()
            .map(TermAction::as_ref)
    }

    fn shift_goto_nonterm(
        &self,
        state: usize,
        nonterm: Self::NonTerm,
    ) -> Option<ShiftTarget<Self::StateIndex>> {
        let idx = nonterm.to_usize().wrapping_sub(self.nonterm_mins[state]);
        let row_len = self.nonterm_offsets[state + 1] - self.nonterm_offsets[state];
        if idx >= row_len {
            return None;
        }
        self.nonterm_goto[self.nonterm_offsets[state] + idx]
    }

    fn is_accept(&self, state: usize) -> bool {
        self.term_offsets[state] == self.term_offsets[state + 1]
            && self.nonterm_offsets[state] == self.nonterm_offsets[state + 1]
            && !self.chains.is_chain_state(state)
    }

    #[inline]
    fn chain_step(
        &self,
        state: usize,
        offset: usize,
    ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
        self.chains.chain_step(state, offset)
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.chains.is_chain_state(state)
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        self.term_keys[self.term_keys_offsets[state]..self.term_keys_offsets[state + 1]]
            .iter()
            .copied()
    }

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_ {
        self.nonterm_keys[self.nonterm_keys_offsets[state]..self.nonterm_keys_offsets[state + 1]]
            .iter()
            .copied()
    }

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        self.term_actions[self.term_offsets[state]..self.term_offsets[state + 1]]
            .iter()
            .filter_map(|action| match action.as_ref()? {
                TermAction::Reduce(rules)
                | TermAction::ReduceThenShift(_, rules)
                | TermAction::ShiftThenReduce(_, rules) => Some(rules),
                TermAction::Shift(_) => None,
            })
            .flat_map(RuleContainer::to_iter)
    }

    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm> {
        &self.rules[rule]
    }

    fn state_count(&self) -> usize {
        self.term_offsets.len() - 1
    }

    fn rule_count(&self) -> usize {
        self.rules.len()
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::nonterminal::NonTerminalType;
    use crate::parser::state::IntermediateChain;

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
    enum T {
        A,
        B,
        C,
        Error,
        Eof,
        Start,
    }

    impl TerminalClass for T {
        type Term = char;
        const ERROR: Self = T::Error;
        const EOF: Self = T::Eof;
        fn as_str(&self) -> &'static str {
            match self {
                T::A => "a",
                T::B => "b",
                T::C => "c",
                T::Error => "error",
                T::Eof => "eof",
                T::Start => "start",
            }
        }
        fn to_usize(&self) -> usize {
            *self as usize
        }
        fn from_term(term: &Self::Term) -> Self {
            match term {
                'a' => T::A,
                'b' => T::B,
                'c' => T::C,
                _ => T::Error,
            }
        }
        fn from_virtual_start(_: u32) -> Self {
            T::Start
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
    enum NT {
        S,
    }

    impl NonTerminal for NT {
        fn nonterm_type(&self) -> Option<NonTerminalType> {
            None
        }
        fn as_str(&self) -> &'static str {
            "S"
        }
        fn to_usize(&self) -> usize {
            0
        }
    }

    #[test]
    fn sparse_and_dense_tables_share_identical_chain_and_accept_semantics() {
        let make_intermediate = || IntermediateTables {
            state_rows: vec![
                // State 0: VirtualStart -> State 1
                IntermediateState {
                    shift_goto_map_term: vec![(T::Start, ShiftTarget::new(1, false))],
                    shift_goto_map_nonterm: vec![],
                    reduce_map: vec![],
                    shift_first_terms: vec![],
                    chain: None,
                    ruleset: vec![],
                },
                // State 1: chain A(push=true) -> B(push=false) -> C(push=true) => State 2
                IntermediateState {
                    shift_goto_map_term: vec![],
                    shift_goto_map_nonterm: vec![],
                    reduce_map: vec![],
                    shift_first_terms: vec![],
                    chain: Some(IntermediateChain {
                        steps: vec![(T::A, true), (T::B, false), (T::C, true)],
                        target: 2,
                    }),
                    ruleset: vec![],
                },
                // State 2: accept state (empty rows, no chain)
                IntermediateState {
                    shift_goto_map_term: vec![],
                    shift_goto_map_nonterm: vec![],
                    reduce_map: vec![],
                    shift_first_terms: vec![],
                    chain: None,
                    ruleset: vec![],
                },
            ],
            rules: vec![RuleInfo { lhs: NT::S, len: 3 }],
        };

        let sparse: SparseFlatTables<T, NT, u8, u8> = make_intermediate().into();
        let dense: DenseFlatTables<T, NT, u8, u8> = make_intermediate().into();

        fn verify<P: ParserTables<TermClass = T, NonTerm = NT, StateIndex = u8>>(t: &P) {
            assert!(!t.is_chain_state(0));
            assert!(!t.is_accept(0));
            assert!(t.chain_step(0, 0).is_none());

            // Chain state must never report is_accept == true despite empty action/goto rows.
            assert!(t.is_chain_state(1));
            assert!(!t.is_accept(1));
            assert_eq!(
                t.chain_step(1, 0),
                Some(ChainStep {
                    expected: T::A,
                    target: ShiftTarget::new(1, true),
                    next_offset: 1,
                })
            );
            assert_eq!(
                t.chain_step(1, 1),
                Some(ChainStep {
                    expected: T::B,
                    target: ShiftTarget::new(1, false),
                    next_offset: 2,
                })
            );
            assert_eq!(
                t.chain_step(1, 2),
                Some(ChainStep {
                    expected: T::C,
                    target: ShiftTarget::new(2, true),
                    next_offset: 0,
                })
            );

            assert!(!t.is_chain_state(2));
            assert!(t.is_accept(2));
            assert!(t.chain_step(2, 0).is_none());
        }

        verify(&sparse);
        verify(&dense);
    }

    #[test]
    fn deterministic_dfs_and_bfs_contexts_run_chains_on_both_sparse_and_dense_tables() {
        use std::sync::OnceLock;

        use crate::DefaultLocation;
        use crate::TerminalSymbol;
        use crate::parser::Parser;
        use crate::parser::deterministic::Context as DetContext;
        use crate::parser::nondeterministic::BfsContext;
        use crate::parser::nondeterministic::DfsContext;
        use crate::parser::semantic_value::SemanticValue;
        use crate::parser::semantic_value::StartExtractor;

        #[derive(Debug, Clone, PartialEq, Eq)]
        enum TestData {
            Empty,
            Terminal(char),
            Str(String),
        }

        impl SemanticValue for TestData {
            type Term = char;
            type NonTerm = NT;
            type ReduceActionError = ();
            type UserData = ();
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
                _push_data: bool,
                rule_index: usize,
                _shift: &mut bool,
                _lookahead: &TerminalSymbol<Self::Term>,
                _userdata: &mut Self::UserData,
                _location0: &mut Self::Location,
            ) -> Result<(), Self::ReduceActionError> {
                assert_eq!(rule_index, 0);
                let c = data_stack.pop().unwrap();
                let b = data_stack.pop().unwrap();
                let a = data_stack.pop().unwrap();
                location_stack.truncate(location_stack.len() - 3);
                assert_eq!(a, TestData::Terminal('a'));
                assert_eq!(b, TestData::Empty);
                assert_eq!(c, TestData::Terminal('c'));
                data_stack.push(TestData::Str("a_c".to_string()));
                Ok(())
            }
        }

        struct StartS;
        impl StartExtractor<TestData> for StartS {
            type StartType = String;
            const BRANCH_INDEX: u32 = 0;
            fn extract(value: TestData) -> Option<Self::StartType> {
                match value {
                    TestData::Str(s) => Some(s),
                    _ => None,
                }
            }
        }

        // Grammar: Start -> S Eof, S -> 'a'(push) 'b'(nopush) 'c'(push)
        // State 0: Start -> 1
        // State 1: 'a' -> 2 (chain 'b'->'c' => 3), S -> 4
        // State 2: chain [(B, false), (C, true)] => 3
        // State 3: Eof -> reduce rule 0 (S, len 3)
        // State 4: Eof -> 5
        // State 5: accept
        fn make_tables() -> IntermediateTables<T, NT> {
            IntermediateTables {
                state_rows: vec![
                    IntermediateState {
                        shift_goto_map_term: vec![(T::Start, ShiftTarget::new(1, false))],
                        shift_goto_map_nonterm: vec![],
                        reduce_map: vec![],
                        shift_first_terms: vec![],
                        chain: None,
                        ruleset: vec![],
                    },
                    IntermediateState {
                        shift_goto_map_term: vec![(T::A, ShiftTarget::new(2, true))],
                        shift_goto_map_nonterm: vec![(NT::S, ShiftTarget::new(4, true))],
                        reduce_map: vec![],
                        shift_first_terms: vec![],
                        chain: None,
                        ruleset: vec![],
                    },
                    IntermediateState {
                        shift_goto_map_term: vec![],
                        shift_goto_map_nonterm: vec![],
                        reduce_map: vec![],
                        shift_first_terms: vec![],
                        chain: Some(IntermediateChain {
                            steps: vec![(T::B, false), (T::C, true)],
                            target: 3,
                        }),
                        ruleset: vec![],
                    },
                    IntermediateState {
                        shift_goto_map_term: vec![],
                        shift_goto_map_nonterm: vec![],
                        reduce_map: vec![(T::Eof, vec![0])],
                        shift_first_terms: vec![],
                        chain: None,
                        ruleset: vec![],
                    },
                    IntermediateState {
                        shift_goto_map_term: vec![(T::Eof, ShiftTarget::new(5, false))],
                        shift_goto_map_nonterm: vec![],
                        reduce_map: vec![],
                        shift_first_terms: vec![],
                        chain: None,
                        ruleset: vec![],
                    },
                    IntermediateState {
                        shift_goto_map_term: vec![],
                        shift_goto_map_nonterm: vec![],
                        reduce_map: vec![],
                        shift_first_terms: vec![],
                        chain: None,
                        ruleset: vec![],
                    },
                ],
                rules: vec![RuleInfo { lhs: NT::S, len: 3 }],
            }
        }

        struct SparseParser;
        impl Parser for SparseParser {
            type Term = char;
            type TermClass = T;
            type NonTerm = NT;
            type StateIndex = u8;
            type ReduceRules = u8;
            type Tables = SparseFlatTables<T, NT, u8, u8>;
            const ERROR_USED: bool = false;
            fn get_tables() -> &'static Self::Tables {
                static TABLES: OnceLock<SparseFlatTables<T, NT, u8, u8>> = OnceLock::new();
                TABLES.get_or_init(|| make_tables().into())
            }
            fn __rusty_lr_parser_version() -> (usize, usize, usize) {
                crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
            }
        }

        struct DenseParser;
        impl Parser for DenseParser {
            type Term = char;
            type TermClass = T;
            type NonTerm = NT;
            type StateIndex = u8;
            type ReduceRules = u8;
            type Tables = DenseFlatTables<T, NT, u8, u8>;
            const ERROR_USED: bool = false;
            fn get_tables() -> &'static Self::Tables {
                static TABLES: OnceLock<DenseFlatTables<T, NT, u8, u8>> = OnceLock::new();
                TABLES.get_or_init(|| make_tables().into())
            }
            fn __rusty_lr_parser_version() -> (usize, usize, usize) {
                crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
            }
        }

        macro_rules! check_parser {
            ($P:ty) => {{
                let mut det = DetContext::<$P, TestData, StartS, u8>::new(());
                let mut dfs = DfsContext::<$P, TestData, StartS, u8, 1>::new(());
                let mut bfs = BfsContext::<$P, TestData, StartS, u8, 1>::new(());

                det.feed('a').unwrap();
                dfs.feed('a').unwrap();
                bfs.feed('a').unwrap();

                // At chain offset 0: expects 'b'.
                assert!(det.can_feed(&'b') && !det.can_feed(&'c') && !det.can_accept());
                assert!(dfs.can_feed(&'b') && !dfs.can_feed(&'c') && !dfs.can_accept());
                assert!(bfs.can_feed(&'b') && !bfs.can_feed(&'c') && !bfs.can_accept());
                assert_eq!(
                    det.expected_token().0.into_iter().collect::<Vec<_>>(),
                    vec![T::B]
                );
                assert_eq!(
                    dfs.expected_token().0.into_iter().collect::<Vec<_>>(),
                    vec![T::B]
                );
                assert_eq!(
                    bfs.expected_token().0.into_iter().collect::<Vec<_>>(),
                    vec![T::B]
                );

                // Invalid mid-chain token leaves contexts reusable.
                assert!(det.feed('c').is_err());
                assert!(dfs.feed('c').is_err());
                assert!(bfs.feed('c').is_err());

                det.feed('b').unwrap();
                dfs.feed('b').unwrap();
                bfs.feed('b').unwrap();

                // At chain offset 1: expects 'c'.
                assert!(det.can_feed(&'c') && !det.can_feed(&'b') && !det.can_accept());
                assert!(dfs.can_feed(&'c') && !dfs.can_feed(&'b') && !dfs.can_accept());
                assert!(bfs.can_feed(&'c') && !bfs.can_feed(&'b') && !bfs.can_accept());

                let mut det_c = det.clone();
                let mut dfs_c = dfs.clone();
                let mut bfs_c = bfs.clone();

                for (d, f, b) in [
                    (&mut det, &mut dfs, &mut bfs),
                    (&mut det_c, &mut dfs_c, &mut bfs_c),
                ] {
                    d.feed('c').unwrap();
                    f.feed('c').unwrap();
                    b.feed('c').unwrap();
                    assert!(d.can_accept() && f.can_accept() && b.can_accept());
                    assert_eq!(d.accept().unwrap().0, "a_c");
                    assert_eq!(f.accept().unwrap().0, "a_c");
                    assert_eq!(b.accept().unwrap().0, "a_c");
                }
            }};
        }

        check_parser!(SparseParser);
        check_parser!(DenseParser);
    }
}
