//! Runtime parser table layouts and access traits.
//!
//! This module is the public home for parser table layouts used by generated parsers.

mod static_tables;

use alloc::vec;
use alloc::vec::Vec;

#[cfg(not(feature = "std"))]
use crate::hash::HashMap;
#[cfg(feature = "std")]
use std::collections::HashMap;

use crate::parser::nonterminal::NonTerminal;
use crate::parser::state::IntermediateChain;
use crate::parser::state::IntermediateState;
use crate::parser::terminalclass::TerminalClass;
use crate::production::ShiftReduceOrder;

#[doc(hidden)]
pub use static_tables::{
    FlatActions, PackedActions, StaticRows, StaticRules, StaticState, StaticTables,
};

/// Serialized rows used to build the deterministic interpreter at compile time.
#[doc(hidden)]
pub type SerializedRows = BorrowedRows<'static>;

/// The generator can run the very same packing code on its borrowed rows
/// to export the words for certification without leaking the buffers.
#[doc(hidden)]
pub struct BorrowedRows<'a> {
    pub rule_names: &'a [u32],
    pub rule_lengths: &'a [u32],
    pub shift_term_data: &'a [u32],
    pub shift_term_offsets: &'a [u32],
    pub shift_term_folds: &'a [u32],
    pub shift_nonterm_data: &'a [u32],
    pub shift_nonterm_offsets: &'a [u32],
    pub reduce_data: &'a [u32],
    pub reduce_offsets: &'a [u32],
}

/// Dense views of the forced actions of bounded grammars. The generator checks
/// field widths before asking the const evaluator to materialize these.
#[doc(hidden)]
#[derive(Debug, Clone, Copy)]
pub struct DirectTables {
    pub width: usize,
    pub goto_width: usize,
    pub actions: &'static [u32],
    pub gotos: &'static [u16],
    pub folds: &'static [u32],
}

impl DirectTables {
    /// At compile time, replace each (LHS, terminal) by a displacement.
    /// Preserve shifts, folded shifts, chain entries and misses verbatim.
    pub const fn class_actions<const N: usize, const K: usize>(
        &self,
        recipe: &[(usize, u32)],
    ) -> [u32; N] {
        assert!(N == self.actions.len() && K == self.goto_width * self.width);
        let mut offsets = [u32::MAX; K];
        let mut j = 0;
        while j < recipe.len() {
            let (key, d) = recipe[j];
            assert!(offsets[key] == u32::MAX && d < 1 << 17);
            offsets[key] = d;
            j += 1;
        }
        let mut out = [0; N];
        let mut i = 0;
        while i < N {
            let raw = self.actions[i];
            out[i] = if raw >> 31 == 0 {
                raw
            } else {
                let lhs = (raw >> 12 & 0x3ff) as usize;
                let d = offsets[lhs * self.width + i % self.width];
                let rule = raw & 0xfff;
                let len = raw >> 22 & 0x1ff;
                assert!(rule < 256 && len < 64 && d < 1 << 17);
                (1 << 31) | (len << 25) | (d << 8) | rule
            };
            i += 1;
        }
        out
    }

    /// Derive every pair from the actual emitted tables. Collect possible
    /// bases once per LHS and recheck aliases with the final fold tags.
    pub const fn class_pairs<const N: usize>(
        &self,
        recipe: &[(usize, u32)],
        batch: &[u32],
    ) -> [u64; N] {
        assert!(batch.len() == self.actions.len() && self.gotos.len() % self.goto_width == 0);
        let mut out = [0; N];
        let mut bases = [0; 1024];
        let mut n = 0;
        let mut previous = usize::MAX;
        let mut i = 0;
        while i < recipe.len() {
            let (key, d) = recipe[i];
            let lhs = key / self.width;
            if lhs != previous {
                previous = lhs;
                let mut b = 0;
                n = 0;
                while b * self.goto_width < self.gotos.len() {
                    if self.gotos[b * self.goto_width + lhs] != 0 {
                        bases[n] = b;
                        n += 1;
                    }
                    b += 1;
                }
                assert!(n != 0);
            }
            let mut j = 0;
            while j < n {
                let base = bases[j];
                let target = self.gotos[base * self.goto_width + lhs];
                let next = batch[(target as usize & 0x7fff) * self.width + key % self.width];
                let pair = (next as u64) << 16 | target as u64;
                let slot = base + d as usize;
                assert!(out[slot] == 0 || out[slot] == pair);
                out[slot] = pair;
                j += 1;
            }
            i += 1;
        }
        out
    }
}

impl BorrowedRows<'_> {
    // The low 15 bits hold the destination and bit 15 requests its value.
    const fn target(raw: u32) -> u16 {
        ((raw >> 15) & 0x7fff | (raw >> 31) << 15) as u16
    }

    pub const fn actions<const N: usize>(&self, width: usize) -> [u32; N] {
        let mut result = [0; N];
        self.write_actions(width, &mut result);
        result
    }

    /// Write into a zeroed buffer with one row of `width` words per state.
    pub const fn write_actions(&self, width: usize, result: &mut [u32]) {
        let mut state = 0;
        let mut fold = 0;
        while state + 1 < self.shift_term_offsets.len() {
            let mut i = self.shift_term_offsets[state] as usize;
            while i < self.shift_term_offsets[state + 1] as usize {
                let raw = self.shift_term_data[i];
                // Zero is a miss, one a plain shift. Larger tags point to
                // the packed fold in the original (index, fold) pairs.
                let mut tag = 1;
                if fold < self.shift_term_folds.len() && self.shift_term_folds[fold] as usize == i {
                    fold += 2;
                    tag = fold as u32;
                }
                result[state * width + (raw & 0x7fff) as usize] =
                    (tag << 16) | Self::target(raw) as u32;
                i += 1;
            }
            i = self.reduce_offsets[state] as usize;
            while i < self.reduce_offsets[state + 1] as usize {
                // Leave conflicts to DFS, including shifts competing with
                // reductions. Zero means that no action is known to be forced.
                let class = (self.reduce_data[i] & 0x7fff) as usize;
                let count = self.reduce_data[i + 1] as usize;
                if count != 1 || result[state * width + class] != 0 {
                    result[state * width + class] = 0;
                    i += 2 + count;
                    continue;
                }
                let rule = self.reduce_data[i + 2] as usize;
                result[state * width + class] = (1 << 31)
                    | (self.rule_lengths[rule] << 22)
                    | (self.rule_names[rule] << 12)
                    | rule as u32;
                i += 3;
            }
            state += 1;
        }
    }

    pub const fn gotos<const N: usize>(&self, width: usize) -> [u16; N] {
        let mut result = [0; N];
        self.write_gotos(width, &mut result);
        result
    }

    /// Write into a zeroed buffer with one row of `width` words per state.
    pub const fn write_gotos(&self, width: usize, result: &mut [u16]) {
        let mut state = 0;
        while state + 1 < self.shift_nonterm_offsets.len() {
            let mut i = self.shift_nonterm_offsets[state] as usize;
            while i < self.shift_nonterm_offsets[state + 1] as usize {
                let raw = self.shift_nonterm_data[i];
                result[state * width + (raw & 0x7fff) as usize] = Self::target(raw);
                i += 1;
            }
            state += 1;
        }
    }
}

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

/// Pure reduction attached to a terminal shift or selected from a validated DFS plan.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum FoldAction {
    None,
    /// Length-1 pure pattern fold (`VecInit`, `OptionSome`):
    /// Push `target.state`, transform incoming data via `Data::fold_init`, merge 1 location,
    /// and wrap 1 tree node.
    Init {
        rule: u16,
    },
    /// Length-1 valueless pure pattern fold (`None` action with `ruletype == None`):
    /// Push `target.state`, keep `Empty` on `data_stack` (`push == false`), merge 1 location,
    /// and wrap 1 tree node.
    InitEmpty {
        rule: u16,
    },
    /// Left-recursive valued loop (`VecPush`):
    /// Pop `pop_extra` states/data/locs/trees, keep top state as `target.state` (0 state push),
    /// append incoming data in-place into top `Vec` via `Data::fold_append`, merge `2 + pop_extra`
    /// locations, and wrap `2 + pop_extra` tree nodes.
    AppendLoop {
        rule: u16,
        pop_extra: u8,
    },
    /// Left-recursive valueless loop (`None` action with `ruletype == None`):
    /// Pop `pop_extra` states/data/locs/trees, keep top state as `target.state`,
    /// keep top `Empty` on `data_stack`, merge `2 + pop_extra` locations, and wrap `2 + pop_extra`
    /// tree nodes.
    AppendEmptyLoop {
        rule: u16,
        pop_extra: u8,
    },
}

impl FoldAction {
    /// Returns the rule index carried by this fold action, if any.
    #[inline]
    pub const fn rule(self) -> Option<u16> {
        match self {
            FoldAction::None => None,
            FoldAction::Init { rule }
            | FoldAction::InitEmpty { rule }
            | FoldAction::AppendLoop { rule, .. }
            | FoldAction::AppendEmptyLoop { rule, .. } => Some(rule),
        }
    }

    /// Encodes this fold action into a compact `u32` for serialized parser tables.
    #[inline]
    pub const fn to_packed(self) -> u32 {
        match self {
            FoldAction::None => 0,
            FoldAction::Init { rule } => (1 << 24) | (rule as u32),
            FoldAction::AppendLoop { rule, pop_extra } => {
                (2 << 24) | ((pop_extra as u32) << 16) | (rule as u32)
            }
            FoldAction::AppendEmptyLoop { rule, pop_extra } => {
                (3 << 24) | ((pop_extra as u32) << 16) | (rule as u32)
            }
            FoldAction::InitEmpty { rule } => (4 << 24) | (rule as u32),
        }
    }

    /// Decodes a `u32` produced by [`FoldAction::to_packed`].
    #[inline]
    pub const fn from_packed(packed: u32) -> Self {
        let kind = packed >> 24;
        let pop_extra = ((packed >> 16) & 0xff) as u8;
        let rule = (packed & 0xffff) as u16;
        match kind {
            0 => FoldAction::None,
            1 => FoldAction::Init { rule },
            2 => FoldAction::AppendLoop { rule, pop_extra },
            3 => FoldAction::AppendEmptyLoop { rule, pop_extra },
            4 => FoldAction::InitEmpty { rule },
            _ => panic!("invalid packed FoldAction tag"),
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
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

#[derive(Debug, Clone)]
struct ChainTable<TermClass, StateIndex> {
    // Each tagged row points directly to its first step. Precomputing the
    // exit and cursor removes a dependent metadata load on every shift.
    steps: Vec<ChainStep<TermClass, StateIndex>>,
}

impl<TermClass, StateIndex> ChainTable<TermClass, StateIndex> {
    fn new() -> Self {
        ChainTable { steps: Vec::new() }
    }

    fn push_chain(&mut self, state_idx: usize, chain: IntermediateChain<TermClass>) -> u32
    where
        TermClass: TerminalClass,
        StateIndex: Index,
    {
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
        let start = u32::try_from(self.steps.len()).expect("chain step count exceeds u32::MAX");
        let len = u16::try_from(chain.steps.len()).expect("chain length exceeds u16::MAX");
        let state = StateIndex::from_usize_unchecked(state_idx);
        let exit = StateIndex::from_usize_unchecked(chain.target);
        self.steps.extend(
            chain
                .steps
                .into_iter()
                .enumerate()
                .map(|(i, (expected, push))| {
                    let next = i as u16 + 1;
                    let last = next == len;
                    ChainStep {
                        expected,
                        target: ShiftTarget::new(if last { exit } else { state }, push),
                        next_offset: if last { 0 } else { next },
                    }
                }),
        );
        start
    }

    #[inline]
    fn step(&self, state: usize, start: usize, offset: usize) -> ChainStep<TermClass, StateIndex>
    where
        TermClass: Copy,
        StateIndex: Index,
    {
        debug_assert!(
            offset == 0 || self.steps[start + offset - 1].next_offset as usize == offset,
            "invalid chain offset {offset} in state {state}"
        );
        self.steps[start + offset]
    }
}

/// Packed 8-byte per-state sparse row metadata.
///
/// Storing `offset` and `len` in a single 8-byte aligned struct replaces two separate `usize`
/// loads (`offsets[state]` and `offsets[state + 1]`) with one aligned 8-byte load.
///
/// For terminal rows (`term_rows`), `Self::CHAIN_BIT` (`1 << 31`) in `len` marks a compressed
/// linear terminal-shift chain state and stores `chain_start` directly in `offset`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(C, align(8))]
struct SparseRowMeta {
    offset: u32,
    len: u32,
}

impl SparseRowMeta {
    /// High bit of `len` marking a compressed linear terminal-shift chain state in `term_rows`.
    const CHAIN_BIT: u32 = 1 << 31;

    #[inline]
    fn row(offset: usize, len: usize) -> Self {
        let offset = u32::try_from(offset).expect("sparse table offset exceeds u32::MAX");
        let len = u32::try_from(len).expect("sparse row length exceeds u32::MAX");
        assert!(
            (len & Self::CHAIN_BIT) == 0,
            "sparse row length {} collides with CHAIN_BIT",
            len
        );
        SparseRowMeta { offset, len }
    }

    #[inline]
    const fn chain(chain_start: u32) -> Self {
        SparseRowMeta {
            offset: chain_start,
            len: Self::CHAIN_BIT,
        }
    }

    #[inline]
    const fn is_chain(self) -> bool {
        (self.len & Self::CHAIN_BIT) != 0
    }
}

/// Packed 8-byte per-state dense row metadata.
///
/// Storing `offset`, `min`, and `len` in a single 8-byte aligned struct lets hot-path lookups
/// load all row bounds in one aligned 8-byte memory access.
///
/// For terminal rows (`term_rows`), `len == Self::CHAIN_TAG` (`u16::MAX`) marks a compressed
/// linear terminal-shift chain state and stores `chain_start` directly in `offset`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(C, align(8))]
struct DenseRowMeta {
    offset: u32,
    min: u16,
    len: u16,
}

impl DenseRowMeta {
    /// Sentinel `len` marking a compressed linear terminal-shift chain state in `term_rows`.
    ///
    /// Normal dense rows always satisfy `len < u16::MAX` (emitted symbol indices are 15-bit
    /// `< 32768`, so `max - min + 1 <= 32768 < u16::MAX`).
    const CHAIN_TAG: u16 = u16::MAX;

    #[inline]
    fn row(offset: usize, min: usize, len: usize) -> Self {
        let offset = u32::try_from(offset).expect("dense table offset exceeds u32::MAX");
        let min = u16::try_from(min).expect("dense row min symbol index exceeds u16::MAX");
        let len = u16::try_from(len).expect("dense row length exceeds u16::MAX");
        assert!(
            len < Self::CHAIN_TAG,
            "dense row length {} collides with CHAIN_TAG ({})",
            len,
            Self::CHAIN_TAG
        );
        DenseRowMeta { offset, min, len }
    }

    #[inline]
    const fn chain(chain_start: u32) -> Self {
        DenseRowMeta {
            offset: chain_start,
            min: 0,
            len: Self::CHAIN_TAG,
        }
    }

    #[inline]
    const fn is_chain(self) -> bool {
        self.len == Self::CHAIN_TAG
    }
}

impl<StateIndex> ShiftTarget<StateIndex> {
    #[inline]
    pub const fn new(state: StateIndex, push: bool) -> Self {
        ShiftTarget { state, push }
    }
}

/// Intermediate shift/goto target used during grammar building and table construction before
/// compacting into runtime tables.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct IntermediateShift<StateIndex = usize> {
    pub state: StateIndex,
    /// true if the data should be pushed, false if data should not be pushed (so `Empty` tag will be pushed)
    pub push: bool,
    /// Optional folded reduce action for pure auto-generated pattern reduce-only states.
    pub fold: FoldAction,
}

impl<StateIndex> IntermediateShift<StateIndex> {
    #[inline]
    pub const fn new(state: StateIndex, push: bool) -> Self {
        IntermediateShift {
            state,
            push,
            fold: FoldAction::None,
        }
    }

    #[inline]
    pub const fn with_fold(state: StateIndex, push: bool, fold: FoldAction) -> Self {
        IntermediateShift { state, push, fold }
    }
}

impl IntermediateShift<usize> {
    #[inline]
    fn compact_target<StateIndex: Index>(self) -> ShiftTarget<StateIndex> {
        ShiftTarget {
            state: StateIndex::from_usize_unchecked(self.state),
            push: self.push,
        }
    }
}

// Only terminal shifts carry folds in the tables. Planned list folds run
// after simulation, so every goto keeps its original state and push flag.
fn encode_nonterm_goto<StateIndex: Index>(
    target: IntermediateShift<usize>,
) -> ShiftTarget<StateIndex> {
    assert_eq!(
        target.fold,
        FoldAction::None,
        "nonterminal gotos cannot fold reductions"
    );
    target.compact_target()
}

fn intern_term_fold<StateIndex: Index>(
    target: IntermediateShift<usize>,
    pool: &mut Vec<(ShiftTarget<StateIndex>, FoldAction)>,
    map: &mut HashMap<(usize, bool, FoldAction), u16>,
) -> [u8; 2] {
    let key = (target.state, target.push, target.fold);
    let idx = *map.entry(key).or_insert_with(|| {
        let idx = u16::try_from(pool.len())
            .expect("folded terminal shift pool exceeds u16::MAX distinct entries");
        pool.push((target.compact_target(), target.fold));
        idx
    });
    idx.to_le_bytes()
}

fn encode_term_shift<RuleContainer, StateIndex: Index>(
    shift: IntermediateShift<usize>,
    term_fold_targets: &mut Vec<(ShiftTarget<StateIndex>, FoldAction)>,
    term_fold_map: &mut HashMap<(usize, bool, FoldAction), u16>,
) -> TermAction<RuleContainer, StateIndex> {
    if shift.fold == FoldAction::None {
        TermAction::Shift(shift.compact_target())
    } else {
        TermAction::ShiftFold(intern_term_fold(shift, term_fold_targets, term_fold_map))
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

/// Input for building owned dense or sparse tables at runtime.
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
    /// Shift the lookahead terminal with a folded pure pattern reduction.
    ///
    /// Stores a little-endian `u16` index into the table's deduplicated `term_fold_targets` pool
    /// (`[u8; 2]` keeps alignment 1 so `TermAction<u8, u8>` and `Option<TermAction<u8, u8>>`
    /// remain 4 bytes).
    ShiftFold([u8; 2]),
    /// Reduce by one or more production rules.
    Reduce(RuleContainer),
    /// A shift/reduce conflict in which DFS explores reductions before shifting.
    ReduceThenShift(ShiftTarget<StateIndex>, RuleContainer),
    /// A shift/reduce conflict in which DFS explores shifting before reductions.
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
    ShiftFold(ShiftTarget<StateIndex>, FoldAction),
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
            | TermActionRef::ShiftFold(shift, _)
            | TermActionRef::ReduceThenShift(shift, _)
            | TermActionRef::ShiftThenReduce(shift, _) => Some(shift),
            TermActionRef::Reduce(_) => None,
        }
    }

    #[inline]
    pub fn shift_with_fold(self) -> Option<(ShiftTarget<StateIndex>, FoldAction)> {
        match self {
            TermActionRef::Shift(shift)
            | TermActionRef::ReduceThenShift(shift, _)
            | TermActionRef::ShiftThenReduce(shift, _) => Some((shift, FoldAction::None)),
            TermActionRef::ShiftFold(shift, fold) => Some((shift, fold)),
            TermActionRef::Reduce(_) => None,
        }
    }

    #[inline]
    pub fn reduce(self) -> Option<&'a RuleContainer> {
        match self {
            TermActionRef::Reduce(reduce)
            | TermActionRef::ReduceThenShift(_, reduce)
            | TermActionRef::ShiftThenReduce(_, reduce) => Some(reduce),
            TermActionRef::Shift(_) | TermActionRef::ShiftFold(_, _) => None,
        }
    }

    #[inline]
    pub fn shift_reduce_order(self) -> ShiftReduceOrder {
        match self {
            TermActionRef::ShiftThenReduce(_, _) => ShiftReduceOrder::ShiftFirst,
            TermActionRef::Shift(_)
            | TermActionRef::ShiftFold(_, _)
            | TermActionRef::Reduce(_)
            | TermActionRef::ReduceThenShift(_, _) => ShiftReduceOrder::ReduceFirst,
        }
    }
}

impl<RuleContainer, StateIndex: Copy> TermAction<RuleContainer, StateIndex> {
    #[inline]
    fn as_ref<'a>(
        &'a self,
        term_fold_targets: &[(ShiftTarget<StateIndex>, FoldAction)],
    ) -> TermActionRef<'a, RuleContainer, StateIndex> {
        match self {
            TermAction::Shift(shift) => TermActionRef::Shift(*shift),
            TermAction::ShiftFold(bytes) => {
                let (target, fold) = term_fold_targets[u16::from_le_bytes(*bytes) as usize];
                TermActionRef::ShiftFold(target, fold)
            }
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
/// tokens does not repeatedly pass through `Parser::get_tables()`. Implementations are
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

    /// Candidate lookaheads for this row, including reduce-only cells.
    /// A reduction still has to lead to a shift on the same lookahead.
    /// Compressed chains are queried separately at the actual cursor offset.
    ///
    /// The default supports older table implementations by considering every
    /// possible final shift. Row-based implementations can return the keys
    /// directly. Callers must tolerate duplicates.
    fn action_terminals(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        (0..self.state_count())
            .flat_map(|s| {
                self.expected_shift_term(s)
                    .chain(self.chain_step(s, 0).map(|step| step.expected))
            })
            .filter(move |&class| self.term_action(state, class).is_some())
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_;

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_;

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_;

    /// Returns compact rule metadata used while reducing.
    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm>;

    fn state_count(&self) -> usize;

    fn rule_count(&self) -> usize;
}

/// Compact representation when every cell has at most one reduction.
impl<Integral: Index + Copy> ReduceRules for Integral {
    const CAP: usize = 1;
    type RuleIndex = Integral;

    fn to_iter(&self) -> impl ExactSizeIterator<Item = Self::RuleIndex> + Clone {
        core::iter::once(*self)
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
    /// Per-state row metadata into `term_actions` (or chain tag + `chain_start` for chain states).
    term_rows: Vec<SparseRowMeta>,
    /// Sorted `(terminal_class, action)` pairs for all states concatenated together.
    ///
    /// Sparse rows avoid allocating empty slots for terminal classes that never appear in a state.
    /// Small rows use linear search because LR rows are often tiny; larger rows use binary search.
    term_actions: Vec<(TermClass, TermAction<RuleContainer, StateIndex>)>,
    /// Deduplicated `(target, fold)` pairs referenced by [`TermAction::ShiftFold`].
    term_fold_targets: Vec<(ShiftTarget<StateIndex>, FoldAction)>,
    /// Generated rows with the same sorted terminal keys share a rank map.
    /// The actions themselves remain local to each state.
    term_ranks: Option<(&'static [u16], &'static [u8])>,
    /// Per-state row metadata into `nonterm_goto`.
    nonterm_rows: Vec<SparseRowMeta>,
    /// Sorted `(nonterminal, shift_target)` pairs for all states concatenated together.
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
        let mut term_rows = Vec::with_capacity(state_count);
        let mut term_actions = Vec::new();
        let mut term_fold_targets = Vec::new();
        let mut term_fold_map = HashMap::default();
        let mut nonterm_rows = Vec::with_capacity(state_count);
        let mut nonterm_goto = Vec::new();
        let mut chains = ChainTable::new();

        for (state_idx, state) in intermediate.state_rows.into_iter().enumerate() {
            if let Some(chain) = state.chain {
                assert!(
                    state.shift_goto_map_term.is_empty()
                        && state.shift_goto_map_nonterm.is_empty()
                        && state.reduce_map.is_empty(),
                    "chain state {} must have empty terminal/nonterminal actions",
                    state_idx
                );
                let chain_start = chains.push_chain(state_idx, chain);
                term_rows.push(SparseRowMeta::chain(chain_start));
            } else {
                // Merge the separately serialized shift and reduce maps into one sorted action row.
                // The generated source stays compact, while the runtime table answers the hot-path
                // terminal lookup with a single probe.
                let term_base = term_actions.len();
                let mut shifts = state.shift_goto_map_term.into_iter().peekable();
                let mut reduces = state.reduce_map.into_iter().peekable();
                let mut shift_firsts = state.shift_first_terms.into_iter().peekable();

                while shifts.peek().is_some() || reduces.peek().is_some() {
                    match (shifts.peek(), reduces.peek()) {
                        (Some((shift_term, _)), Some((reduce_term, _))) => {
                            use core::cmp::Ordering;
                            match shift_term.cmp(reduce_term) {
                                Ordering::Less => {
                                    let (term, shift) = shifts.next().unwrap();
                                    let action = encode_term_shift(
                                        shift,
                                        &mut term_fold_targets,
                                        &mut term_fold_map,
                                    );
                                    term_actions.push((term, action));
                                }
                                Ordering::Equal => {
                                    let (term, shift) = shifts.next().unwrap();
                                    assert_eq!(
                                        shift.fold,
                                        FoldAction::None,
                                        "folded shift cannot be combined with a reduce conflict"
                                    );
                                    let (_, rules) = reduces.next().unwrap();
                                    while shift_firsts.peek().is_some_and(|t| t < &term) {
                                        shift_firsts.next();
                                    }
                                    let action = if shift_firsts.peek() == Some(&term) {
                                        shift_firsts.next();
                                        TermAction::ShiftThenReduce(
                                            shift.compact_target(),
                                            RuleContainer::from_set(rules),
                                        )
                                    } else {
                                        TermAction::ReduceThenShift(
                                            shift.compact_target(),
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
                            let action = encode_term_shift(
                                shift,
                                &mut term_fold_targets,
                                &mut term_fold_map,
                            );
                            term_actions.push((term, action));
                        }
                        (None, Some(_)) => {
                            let (term, rules) = reduces.next().unwrap();
                            term_actions
                                .push((term, TermAction::Reduce(RuleContainer::from_set(rules))));
                        }
                        (None, None) => unreachable!(),
                    }
                }
                term_rows.push(SparseRowMeta::row(
                    term_base,
                    term_actions.len() - term_base,
                ));
            }

            let nonterm_base = nonterm_goto.len();
            nonterm_goto.extend(
                state
                    .shift_goto_map_nonterm
                    .into_iter()
                    .map(|(nonterm, target)| (nonterm, encode_nonterm_goto(target))),
            );
            nonterm_rows.push(SparseRowMeta::row(
                nonterm_base,
                nonterm_goto.len() - nonterm_base,
            ));
        }

        SparseFlatTables {
            term_ranks: None,
            term_rows,
            term_actions,
            term_fold_targets,
            nonterm_rows,
            nonterm_goto,
            rules: intermediate.rules,
            chains,
        }
    }
}

impl<TermClass, NonTerm, RuleContainer, StateIndex>
    SparseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex>
{
    /// Attach the generated index for these exact action rows. Each offset
    /// selects a map from terminal class to row position, with 255 for misses.
    #[doc(hidden)]
    pub fn with_terminal_ranks(mut self, offsets: &'static [u16], ranks: &'static [u8]) -> Self {
        assert_eq!(offsets.len(), self.term_rows.len());
        self.term_ranks = Some((offsets, ranks));
        self
    }

    // Generated rank maps bypass both searches. Keep the fallback out of
    // line so each parser loop can inline the indexed lookup on its own.
    #[inline(never)]
    fn find_unranked(
        &self,
        meta: SparseRowMeta,
        class: TermClass,
    ) -> Option<TermActionRef<'_, RuleContainer, StateIndex>>
    where
        TermClass: TerminalClass + Ord,
        StateIndex: Copy,
    {
        let start = meta.offset as usize;
        let row = &self.term_actions[start..start + meta.len as usize];
        if row.len() <= 8 {
            row.iter()
                .find(|(term, _)| *term == class)
                .map(|(_, action)| action.as_ref(&self.term_fold_targets))
        } else {
            row.binary_search_by_key(&class, |(term, _)| *term)
                .ok()
                .map(|idx| row[idx].1.as_ref(&self.term_fold_targets))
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

    #[inline(always)]
    fn term_action(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
        let meta = self.term_rows[state];
        if meta.is_chain() {
            return None;
        }
        let start = meta.offset as usize;
        if let Some((offsets, ranks)) = self.term_ranks {
            let rank = ranks[offsets[state] as usize + class.to_usize()];
            if rank == u8::MAX {
                return None;
            }
            debug_assert!((rank as usize) < meta.len as usize);
            let (key, action) = &self.term_actions[start + rank as usize];
            debug_assert_eq!(key.to_usize(), class.to_usize());
            return Some(action.as_ref(&self.term_fold_targets));
        }
        self.find_unranked(meta, class)
    }

    #[inline]
    fn shift_goto_nonterm(
        &self,
        state: usize,
        nonterm: Self::NonTerm,
    ) -> Option<ShiftTarget<Self::StateIndex>> {
        let meta = self.nonterm_rows[state];
        let start = meta.offset as usize;
        let row = &self.nonterm_goto[start..start + meta.len as usize];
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

    #[inline]
    fn is_accept(&self, state: usize) -> bool {
        // Chain states encode `len == SparseRowMeta::CHAIN_BIT != 0`, so they are never accept states.
        self.term_rows[state].len == 0 && self.nonterm_rows[state].len == 0
    }

    #[inline]
    fn chain_step(
        &self,
        state: usize,
        offset: usize,
    ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
        let meta = self.term_rows[state];
        if !meta.is_chain() {
            return None;
        }
        Some(self.chains.step(state, meta.offset as usize, offset))
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.term_rows[state].is_chain()
    }

    fn action_terminals(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        let meta = self.term_rows[state];
        let row = if meta.is_chain() {
            &[]
        } else {
            let start = meta.offset as usize;
            &self.term_actions[start..start + meta.len as usize]
        };
        row.iter().map(|&(term, _)| term)
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        let meta = self.term_rows[state];
        let row = if meta.is_chain() {
            &[]
        } else {
            let start = meta.offset as usize;
            &self.term_actions[start..start + meta.len as usize]
        };
        row.iter().filter_map(|(term, action)| match action {
            TermAction::Shift(_)
            | TermAction::ShiftFold(_)
            | TermAction::ReduceThenShift(_, _)
            | TermAction::ShiftThenReduce(_, _) => Some(*term),
            TermAction::Reduce(_) => None,
        })
    }

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_ {
        let meta = self.nonterm_rows[state];
        let start = meta.offset as usize;
        self.nonterm_goto[start..start + meta.len as usize]
            .iter()
            .map(|(nonterm, _)| *nonterm)
    }

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        let meta = self.term_rows[state];
        let row = if meta.is_chain() {
            &[]
        } else {
            let start = meta.offset as usize;
            &self.term_actions[start..start + meta.len as usize]
        };
        row.iter()
            .filter_map(|(_, action)| match action {
                TermAction::Reduce(rules)
                | TermAction::ReduceThenShift(_, rules)
                | TermAction::ShiftThenReduce(_, rules) => Some(rules),
                TermAction::Shift(_) | TermAction::ShiftFold(_) => None,
            })
            .flat_map(RuleContainer::to_iter)
    }

    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm> {
        &self.rules[rule]
    }

    fn state_count(&self) -> usize {
        self.term_rows.len()
    }

    fn rule_count(&self) -> usize {
        self.rules.len()
    }
}

#[derive(Debug, Clone)]
pub struct DenseFlatTables<TermClass, NonTerm, RuleContainer, StateIndex> {
    /// Per-state dense terminal row metadata (`offset`, `min`, `len`), or chain tag + `chain_start`.
    term_rows: Vec<DenseRowMeta>,
    /// Dense terminal action slots for all rows concatenated together.
    ///
    /// Each row only spans its own `min..=max` terminal range, preserving the existing auto-layout
    /// memory heuristic while still avoiding one allocation per state.
    term_actions: Vec<Option<TermAction<RuleContainer, StateIndex>>>,
    /// Deduplicated `(target, fold)` pairs referenced by [`TermAction::ShiftFold`].
    term_fold_targets: Vec<(ShiftTarget<StateIndex>, FoldAction)>,
    /// Row boundaries into `term_keys`, used for diagnostics and expected-token reporting.
    term_keys_offsets: Vec<usize>,
    /// Terminal classes with an action in each row, including reduce-only cells.
    term_keys: Vec<TermClass>,
    /// Per-state dense nonterminal goto row metadata (`offset`, `min`, `len`).
    nonterm_rows: Vec<DenseRowMeta>,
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
        let mut term_rows = Vec::with_capacity(state_count);
        let mut term_actions = Vec::new();
        let mut term_fold_targets = Vec::new();
        let mut term_fold_map = HashMap::default();
        let mut term_keys_offsets = Vec::with_capacity(state_count + 1);
        let mut term_keys = Vec::new();

        let mut nonterm_rows = Vec::with_capacity(state_count);
        let mut nonterm_goto = Vec::new();
        let mut nonterm_keys_offsets = Vec::with_capacity(state_count + 1);
        let mut nonterm_keys = Vec::new();
        let mut chains = ChainTable::new();

        term_keys_offsets.push(0);
        nonterm_keys_offsets.push(0);

        for (state_idx, state) in intermediate.state_rows.into_iter().enumerate() {
            if let Some(chain) = state.chain {
                assert!(
                    state.shift_goto_map_term.is_empty()
                        && state.shift_goto_map_nonterm.is_empty()
                        && state.reduce_map.is_empty(),
                    "chain state {} must have empty terminal/nonterminal actions",
                    state_idx
                );
                let chain_start = chains.push_chain(state_idx, chain);
                term_rows.push(DenseRowMeta::chain(chain_start));
                term_keys_offsets.push(term_keys.len());
            } else {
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
                term_rows.push(DenseRowMeta::row(term_base, term_min, term_len));
                term_actions.resize_with(term_base + term_len, || None);

                let mut shifts = state.shift_goto_map_term.into_iter().peekable();
                let mut reduces = state.reduce_map.into_iter().peekable();
                let mut shift_firsts = state.shift_first_terms.into_iter().peekable();
                while shifts.peek().is_some() || reduces.peek().is_some() {
                    match (shifts.peek(), reduces.peek()) {
                        (Some((shift_term, _)), Some((reduce_term, _))) => {
                            use core::cmp::Ordering;
                            match shift_term.cmp(reduce_term) {
                                Ordering::Less => {
                                    let (term, shift) = shifts.next().unwrap();
                                    let idx = term_base + term.to_usize() - term_min;
                                    term_actions[idx] = Some(encode_term_shift(
                                        shift,
                                        &mut term_fold_targets,
                                        &mut term_fold_map,
                                    ));
                                    term_keys.push(term);
                                }
                                Ordering::Equal => {
                                    let (term, shift) = shifts.next().unwrap();
                                    assert_eq!(
                                        shift.fold,
                                        FoldAction::None,
                                        "folded shift cannot be combined with a reduce conflict"
                                    );
                                    let (_, rules) = reduces.next().unwrap();
                                    let idx = term_base + term.to_usize() - term_min;
                                    while shift_firsts.peek().is_some_and(|t| t < &term) {
                                        shift_firsts.next();
                                    }
                                    let action = if shift_firsts.peek() == Some(&term) {
                                        shift_firsts.next();
                                        TermAction::ShiftThenReduce(
                                            shift.compact_target(),
                                            RuleContainer::from_set(rules),
                                        )
                                    } else {
                                        TermAction::ReduceThenShift(
                                            shift.compact_target(),
                                            RuleContainer::from_set(rules),
                                        )
                                    };
                                    term_actions[idx] = Some(action);
                                    term_keys.push(term);
                                }
                                Ordering::Greater => {
                                    let (term, rules) = reduces.next().unwrap();
                                    term_keys.push(term);
                                    let idx = term_base + term.to_usize() - term_min;
                                    term_actions[idx] =
                                        Some(TermAction::Reduce(RuleContainer::from_set(rules)));
                                }
                            }
                        }
                        (Some(_), None) => {
                            let (term, shift) = shifts.next().unwrap();
                            let idx = term_base + term.to_usize() - term_min;
                            term_actions[idx] = Some(encode_term_shift(
                                shift,
                                &mut term_fold_targets,
                                &mut term_fold_map,
                            ));
                            term_keys.push(term);
                        }
                        (None, Some(_)) => {
                            let (term, rules) = reduces.next().unwrap();
                            term_keys.push(term);
                            let idx = term_base + term.to_usize() - term_min;
                            term_actions[idx] =
                                Some(TermAction::Reduce(RuleContainer::from_set(rules)));
                        }
                        (None, None) => unreachable!(),
                    }
                }
                term_keys_offsets.push(term_keys.len());
            }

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
            nonterm_rows.push(DenseRowMeta::row(nonterm_base, nonterm_min, nonterm_len));
            nonterm_goto.resize_with(nonterm_base + nonterm_len, || None);
            for (nonterm, target) in state.shift_goto_map_nonterm {
                let idx = nonterm_base + nonterm.to_usize() - nonterm_min;
                nonterm_goto[idx] = Some(encode_nonterm_goto(target));
                nonterm_keys.push(nonterm);
            }
            nonterm_keys_offsets.push(nonterm_keys.len());
        }

        DenseFlatTables {
            term_rows,
            term_actions,
            term_fold_targets,
            term_keys_offsets,
            term_keys,
            nonterm_rows,
            nonterm_goto,
            nonterm_keys_offsets,
            nonterm_keys,
            rules: intermediate.rules,
            chains,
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

    #[inline]
    fn term_action(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
        let meta = self.term_rows[state];
        if meta.is_chain() {
            return None;
        }
        let idx = class.to_usize().wrapping_sub(meta.min as usize);
        if idx >= meta.len as usize {
            return None;
        }
        self.term_actions[meta.offset as usize + idx]
            .as_ref()
            .map(|action| action.as_ref(&self.term_fold_targets))
    }

    #[inline]
    fn shift_goto_nonterm(
        &self,
        state: usize,
        nonterm: Self::NonTerm,
    ) -> Option<ShiftTarget<Self::StateIndex>> {
        let meta = self.nonterm_rows[state];
        let idx = nonterm.to_usize().wrapping_sub(meta.min as usize);
        if idx >= meta.len as usize {
            return None;
        }
        self.nonterm_goto[meta.offset as usize + idx]
    }

    #[inline]
    fn is_accept(&self, state: usize) -> bool {
        // Chain states encode `len == DenseRowMeta::CHAIN_TAG != 0`, so they are never accept states.
        self.term_rows[state].len == 0 && self.nonterm_rows[state].len == 0
    }

    #[inline]
    fn chain_step(
        &self,
        state: usize,
        offset: usize,
    ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
        let meta = self.term_rows[state];
        if !meta.is_chain() {
            return None;
        }
        Some(self.chains.step(state, meta.offset as usize, offset))
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.term_rows[state].is_chain()
    }

    fn action_terminals(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        self.term_keys[self.term_keys_offsets[state]..self.term_keys_offsets[state + 1]]
            .iter()
            .copied()
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        self.action_terminals(state)
            .filter(move |&class| self.shift_goto_class(state, class).is_some())
    }

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_ {
        self.nonterm_keys[self.nonterm_keys_offsets[state]..self.nonterm_keys_offsets[state + 1]]
            .iter()
            .copied()
    }

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        let meta = self.term_rows[state];
        let row = if meta.is_chain() {
            &[]
        } else {
            let start = meta.offset as usize;
            &self.term_actions[start..start + meta.len as usize]
        };
        row.iter()
            .filter_map(|action| match action.as_ref()? {
                TermAction::Reduce(rules)
                | TermAction::ReduceThenShift(_, rules)
                | TermAction::ShiftThenReduce(_, rules) => Some(rules),
                TermAction::Shift(_) | TermAction::ShiftFold(_) => None,
            })
            .flat_map(RuleContainer::to_iter)
    }

    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm> {
        &self.rules[rule]
    }

    fn state_count(&self) -> usize {
        self.term_rows.len()
    }

    fn rule_count(&self) -> usize {
        self.rules.len()
    }
}

/// Direct 2D flat parser tables indexed by `state * TERM_STRIDE + class` and
/// `state * NONTERM_STRIDE + nonterm` with compile-time constant strides.
///
/// Eliminates the per-state `DenseRowMeta` load, `min` subtraction, `is_chain` branch,
/// and span bounds check from both `term_action` and `shift_goto_nonterm`.
pub struct DirectDenseTables<
    TermClass,
    NonTerm,
    RuleContainer,
    StateIndex,
    const TERM_STRIDE: usize,
    const NONTERM_STRIDE: usize,
> {
    term_actions: Vec<Option<TermAction<RuleContainer, StateIndex>>>,
    nonterm_goto: Vec<Option<ShiftTarget<StateIndex>>>,
    state_count: usize,
    accept_states: Vec<bool>,
    state_to_chain: Vec<Option<u32>>,
    chains: ChainTable<TermClass, StateIndex>,
    term_fold_targets: Vec<(ShiftTarget<StateIndex>, FoldAction)>,
    term_keys: Vec<TermClass>,
    term_keys_offsets: Vec<usize>,
    nonterm_keys: Vec<NonTerm>,
    nonterm_keys_offsets: Vec<usize>,
    rules: Vec<RuleInfo<NonTerm>>,
}

impl<
    TermClass,
    NonTerm,
    RuleContainer,
    StateIndex,
    const TERM_STRIDE: usize,
    const NONTERM_STRIDE: usize,
> From<IntermediateTables<TermClass, NonTerm>>
    for DirectDenseTables<
        TermClass,
        NonTerm,
        RuleContainer,
        StateIndex,
        TERM_STRIDE,
        NONTERM_STRIDE,
    >
where
    TermClass: TerminalClass + Ord,
    NonTerm: NonTerminal + Ord,
    RuleContainer: ReduceRules,
    StateIndex: Index,
{
    fn from(intermediate: IntermediateTables<TermClass, NonTerm>) -> Self {
        let state_count = intermediate.state_rows.len();
        let term_table_len = state_count
            .checked_mul(TERM_STRIDE)
            .expect("DirectDenseTables terminal table length overflow");
        let nonterm_table_len = state_count
            .checked_mul(NONTERM_STRIDE)
            .expect("DirectDenseTables nonterminal table length overflow");
        let mut term_actions: Vec<Option<TermAction<RuleContainer, StateIndex>>> =
            (0..term_table_len).map(|_| None).collect();
        let mut nonterm_goto: Vec<Option<ShiftTarget<StateIndex>>> = vec![None; nonterm_table_len];
        let mut accept_states = vec![false; state_count];
        let mut state_to_chain = vec![None; state_count];
        let mut chains = ChainTable::new();
        let mut term_fold_targets = Vec::new();
        let mut term_fold_map = HashMap::default();

        let mut term_keys = Vec::new();
        let mut term_keys_offsets = Vec::with_capacity(state_count + 1);
        term_keys_offsets.push(0);

        let mut nonterm_keys = Vec::new();
        let mut nonterm_keys_offsets = Vec::with_capacity(state_count + 1);
        nonterm_keys_offsets.push(0);

        for (state_idx, state) in intermediate.state_rows.into_iter().enumerate() {
            if let Some(chain) = state.chain {
                assert!(
                    state.shift_goto_map_term.is_empty()
                        && state.shift_goto_map_nonterm.is_empty()
                        && state.reduce_map.is_empty(),
                    "chain state {} must have empty terminal/nonterminal actions",
                    state_idx
                );
                let chain_start = chains.push_chain(state_idx, chain);
                state_to_chain[state_idx] = Some(chain_start);
                term_keys_offsets.push(term_keys.len());
                nonterm_keys_offsets.push(nonterm_keys.len());
                continue;
            }

            let is_term_empty = state.shift_goto_map_term.is_empty() && state.reduce_map.is_empty();
            let is_nonterm_empty = state.shift_goto_map_nonterm.is_empty();
            accept_states[state_idx] = is_term_empty && is_nonterm_empty;

            let term_base = state_idx * TERM_STRIDE;
            let shift_first_terms = state.shift_first_terms;
            let mut shifts = state.shift_goto_map_term.into_iter().peekable();
            let mut reduces = state.reduce_map.into_iter().peekable();
            while shifts.peek().is_some() || reduces.peek().is_some() {
                let (term, action) = match (shifts.peek(), reduces.peek()) {
                    (Some((st, _)), Some((rt, _))) if st == rt => {
                        let (term, shift) = shifts.next().unwrap();
                        let (_, reduce) = reduces.next().unwrap();
                        debug_assert_eq!(
                            shift.fold,
                            FoldAction::None,
                            "shift/reduce conflict must never carry a FoldAction"
                        );
                        let rules = RuleContainer::from_set(
                            reduce
                                .into_iter()
                                .map(RuleContainer::RuleIndex::from_usize_unchecked)
                                .collect(),
                        );
                        let compact = shift.compact_target();
                        let action = if shift_first_terms.binary_search(&term).is_ok() {
                            TermAction::ShiftThenReduce(compact, rules)
                        } else {
                            TermAction::ReduceThenShift(compact, rules)
                        };
                        (term, action)
                    }
                    (Some((st, _)), Some((rt, _))) if st < rt => {
                        let (term, shift) = shifts.next().unwrap();
                        let action = if shift.fold == FoldAction::None {
                            TermAction::Shift(shift.compact_target())
                        } else {
                            TermAction::ShiftFold(intern_term_fold(
                                shift,
                                &mut term_fold_targets,
                                &mut term_fold_map,
                            ))
                        };
                        (term, action)
                    }
                    (Some(_), Some(_)) => {
                        let (term, reduce) = reduces.next().unwrap();
                        let rules = RuleContainer::from_set(
                            reduce
                                .into_iter()
                                .map(RuleContainer::RuleIndex::from_usize_unchecked)
                                .collect(),
                        );
                        (term, TermAction::Reduce(rules))
                    }
                    (Some(_), None) => {
                        let (term, shift) = shifts.next().unwrap();
                        let action = if shift.fold == FoldAction::None {
                            TermAction::Shift(shift.compact_target())
                        } else {
                            TermAction::ShiftFold(intern_term_fold(
                                shift,
                                &mut term_fold_targets,
                                &mut term_fold_map,
                            ))
                        };
                        (term, action)
                    }
                    (None, Some(_)) => {
                        let (term, reduce) = reduces.next().unwrap();
                        let rules = RuleContainer::from_set(
                            reduce
                                .into_iter()
                                .map(RuleContainer::RuleIndex::from_usize_unchecked)
                                .collect(),
                        );
                        (term, TermAction::Reduce(rules))
                    }
                    (None, None) => unreachable!(),
                };
                term_keys.push(term);
                let term_idx = term.to_usize();
                assert!(
                    term_idx < TERM_STRIDE,
                    "DirectDenseTables terminal index {} exceeds TERM_STRIDE {}",
                    term_idx,
                    TERM_STRIDE
                );
                term_actions[term_base + term_idx] = Some(action);
            }
            term_keys_offsets.push(term_keys.len());

            let nonterm_base = state_idx * NONTERM_STRIDE;
            for (nonterm, shift) in state.shift_goto_map_nonterm {
                nonterm_keys.push(nonterm);
                let encoded = encode_nonterm_goto(shift);
                let nonterm_idx = nonterm.to_usize();
                assert!(
                    nonterm_idx < NONTERM_STRIDE,
                    "DirectDenseTables nonterminal index {} exceeds NONTERM_STRIDE {}",
                    nonterm_idx,
                    NONTERM_STRIDE
                );
                nonterm_goto[nonterm_base + nonterm_idx] = Some(encoded);
            }
            nonterm_keys_offsets.push(nonterm_keys.len());
        }

        if chains.steps.is_empty() {
            state_to_chain.clear();
            state_to_chain.shrink_to_fit();
        }

        DirectDenseTables {
            term_actions,
            nonterm_goto,
            state_count,
            accept_states,
            state_to_chain,
            chains,
            term_fold_targets,
            term_keys,
            term_keys_offsets,
            nonterm_keys,
            nonterm_keys_offsets,
            rules: intermediate.rules,
        }
    }
}

impl<
    TermClass,
    NonTerm,
    RuleContainer,
    StateIndex,
    const TERM_STRIDE: usize,
    const NONTERM_STRIDE: usize,
> ParserTables
    for DirectDenseTables<
        TermClass,
        NonTerm,
        RuleContainer,
        StateIndex,
        TERM_STRIDE,
        NONTERM_STRIDE,
    >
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

    #[inline]
    fn term_action(
        &self,
        state: usize,
        class: Self::TermClass,
    ) -> Option<TermActionRef<'_, Self::ReduceRules, Self::StateIndex>> {
        let class_idx = class.to_usize();
        if class_idx >= TERM_STRIDE {
            return None;
        }
        self.term_actions
            .get(state * TERM_STRIDE + class_idx)?
            .as_ref()
            .map(|action| action.as_ref(&self.term_fold_targets))
    }

    #[inline]
    fn shift_goto_nonterm(
        &self,
        state: usize,
        nonterm: Self::NonTerm,
    ) -> Option<ShiftTarget<Self::StateIndex>> {
        let nonterm_idx = nonterm.to_usize();
        if nonterm_idx >= NONTERM_STRIDE {
            return None;
        }
        *self
            .nonterm_goto
            .get(state * NONTERM_STRIDE + nonterm_idx)?
    }

    #[inline]
    fn is_accept(&self, state: usize) -> bool {
        self.accept_states[state]
    }

    #[inline]
    fn chain_step(
        &self,
        state: usize,
        offset: usize,
    ) -> Option<ChainStep<Self::TermClass, Self::StateIndex>> {
        let chain_start = (*self.state_to_chain.get(state)?)?;
        Some(self.chains.step(state, chain_start as usize, offset))
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        self.state_to_chain
            .get(state)
            .is_some_and(|slot| slot.is_some())
    }

    fn action_terminals(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        self.term_keys[self.term_keys_offsets[state]..self.term_keys_offsets[state + 1]]
            .iter()
            .copied()
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = Self::TermClass> + '_ {
        self.action_terminals(state)
            .filter(move |&class| self.shift_goto_class(state, class).is_some())
    }

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = Self::NonTerm> + '_ {
        self.nonterm_keys[self.nonterm_keys_offsets[state]..self.nonterm_keys_offsets[state + 1]]
            .iter()
            .copied()
    }

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        let start = state * TERM_STRIDE;
        let row = &self.term_actions[start..start + TERM_STRIDE];
        row.iter()
            .filter_map(|action| match action.as_ref()? {
                TermAction::Reduce(rules)
                | TermAction::ReduceThenShift(_, rules)
                | TermAction::ShiftThenReduce(_, rules) => Some(rules),
                TermAction::Shift(_) | TermAction::ShiftFold(_) => None,
            })
            .flat_map(RuleContainer::to_iter)
    }

    fn rule(&self, rule: usize) -> &RuleInfo<Self::NonTerm> {
        &self.rules[rule]
    }

    fn state_count(&self) -> usize {
        self.state_count
    }

    fn rule_count(&self) -> usize {
        self.rules.len()
    }
}

impl DirectTables {
    // Only the deterministic batch path can execute a counted shift.
    // Tree construction uses the original table and individual shifts.
    #[doc(hidden)]
    pub const COUNTED_BATCH: bool = !cfg!(feature = "tree");
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::parser::nonterminal::NonTerminalType;
    use crate::parser::state::IntermediateChain;

    #[test]
    fn class_reduction_boundaries_preserve_epsilon_and_pending_gotos() {
        const DIRECT: DirectTables = DirectTables {
            width: 3,
            goto_width: 1,
            actions: &[
                1 << 31,
                (1 << 31) | (1 << 22) | 1,
                (1 << 31) | (63 << 22) | 255,
                0,
                (1 << 16) | 1,
                (2 << 16) | 1,
            ],
            gotos: &[0x8001],
            folds: &[0, 1],
        };
        const RECIPE: &[(usize, u32)] = &[(0, 0), (1, 1), (2, 131071)];
        const BATCH: [u32; 6] = DIRECT.class_actions::<6, 3>(RECIPE);
        assert_eq!(
            BATCH,
            [
                1 << 31,
                (1 << 31) | (1 << 25) | 257,
                u32::MAX,
                0,
                (1 << 16) | 1,
                (2 << 16) | 1
            ]
        );
        let pairs = DIRECT.class_pairs::<3>(&[(0, 0), (1, 1), (2, 2)], &BATCH);
        for k in 0..3 {
            assert_eq!(pairs[k] as u16, 0x8001);
            assert_eq!(pairs[k] >> 16, u64::from(BATCH[k + 3]));
        }
    }

    #[test]
    #[should_panic]
    fn incompatible_class_gotos_cannot_share_a_slot() {
        let direct = DirectTables {
            width: 1,
            goto_width: 2,
            actions: &[0, 0],
            gotos: &[1, 0x8001],
            folds: &[],
        };
        direct.class_pairs::<1>(&[(0, 0), (1, 0)], direct.actions);
    }

    #[test]
    fn dense_actions_leave_all_competing_rules_to_the_planner() {
        let rows = SerializedRows {
            rule_names: &[0, 1],
            rule_lengths: &[1, 2],
            shift_term_data: &[1 | (2 << 15), 3 | (4 << 15)],
            shift_term_offsets: &[0, 2],
            shift_term_folds: &[],
            shift_nonterm_data: &[],
            shift_nonterm_offsets: &[0, 0],
            reduce_data: &[0, 2, 0, 1, 1, 1, 0, 2, 1, 1],
            reduce_offsets: &[0, 10],
        };
        let actions = rows.actions::<4>(4);
        assert_eq!(actions[0], 0); // reduce/reduce
        assert_eq!(actions[1], 0); // shift/reduce
        assert_eq!(actions[2], (1 << 31) | (2 << 22) | (1 << 12) | 1);
        assert_eq!(actions[3], (1 << 16) | 4);
    }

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

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
    struct TestTerm(usize);

    impl TerminalClass for TestTerm {
        type Term = usize;
        const ERROR: Self = TestTerm(250);
        const EOF: Self = TestTerm(251);

        fn from_term(term: &Self::Term) -> Self {
            TestTerm(*term)
        }

        fn from_virtual_start(idx: u32) -> Self {
            TestTerm(252 + idx as usize)
        }

        fn to_usize(&self) -> usize {
            self.0
        }

        fn as_str(&self) -> &'static str {
            "t"
        }
    }

    #[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
    struct TestNonTerm(usize);

    impl NonTerminal for TestNonTerm {
        fn to_usize(&self) -> usize {
            self.0
        }

        fn as_str(&self) -> &'static str {
            "nt"
        }

        fn nonterm_type(&self) -> Option<NonTerminalType> {
            None
        }
    }

    #[test]
    fn compact_table_entry_sizes() {
        assert_eq!(core::mem::size_of::<ShiftTarget<u8>>(), 2);
        assert_eq!(core::mem::size_of::<Option<ShiftTarget<u8>>>(), 2);
        assert_eq!(core::mem::size_of::<TermAction<u8, u8>>(), 4);
        assert_eq!(core::mem::size_of::<Option<TermAction<u8, u8>>>(), 4);
        assert_eq!(core::mem::size_of::<Option<TermAction<u16, u16>>>(), 8);
        assert_eq!(
            core::mem::size_of::<Option<TermAction<ArrayVec<u8, 2>, u8>>>(),
            12
        );
        assert_eq!(core::mem::size_of::<DenseRowMeta>(), 8);
        assert_eq!(core::mem::align_of::<DenseRowMeta>(), 8);
        assert_eq!(core::mem::size_of::<SparseRowMeta>(), 8);
        assert_eq!(core::mem::align_of::<SparseRowMeta>(), 8);
    }

    #[test]
    fn row_meta_bounds_and_chain_tagging() {
        let dense_max_15bit = DenseRowMeta::row(1234, 0, 32768);
        assert!(!dense_max_15bit.is_chain());
        assert_eq!(dense_max_15bit.offset, 1234);
        assert_eq!(dense_max_15bit.min, 0);
        assert_eq!(dense_max_15bit.len, 32768);

        let dense_chain = DenseRowMeta::chain(42);
        assert!(dense_chain.is_chain());
        assert_eq!(dense_chain.offset, 42);
        assert_ne!(dense_chain.len, 0);

        let sparse_row = SparseRowMeta::row(99, 512);
        assert!(!sparse_row.is_chain());
        assert_eq!(sparse_row.offset, 99);
        assert_eq!(sparse_row.len, 512);

        let sparse_chain = SparseRowMeta::chain(7);
        assert!(sparse_chain.is_chain());
        assert_eq!(sparse_chain.offset, 7);
        assert_ne!(sparse_chain.len, 0);
    }

    #[test]
    #[should_panic(expected = "CHAIN_TAG")]
    fn dense_row_meta_rejects_chain_tag_len() {
        let _ = DenseRowMeta::row(0, 0, DenseRowMeta::CHAIN_TAG as usize);
    }

    #[test]
    #[should_panic(expected = "CHAIN_BIT")]
    fn sparse_row_meta_rejects_chain_bit_len() {
        let _ = SparseRowMeta::row(0, SparseRowMeta::CHAIN_BIT as usize);
    }

    #[test]
    fn fold_action_packed_roundtrip() {
        let cases = [
            FoldAction::None,
            FoldAction::Init { rule: 0 },
            FoldAction::Init { rule: u16::MAX },
            FoldAction::InitEmpty { rule: 0 },
            FoldAction::InitEmpty { rule: u16::MAX },
            FoldAction::AppendLoop {
                rule: 42,
                pop_extra: 0,
            },
            FoldAction::AppendLoop {
                rule: u16::MAX,
                pop_extra: u8::MAX,
            },
            FoldAction::AppendEmptyLoop {
                rule: 7,
                pop_extra: 1,
            },
            FoldAction::AppendEmptyLoop {
                rule: u16::MAX,
                pop_extra: u8::MAX,
            },
        ];
        for action in cases {
            assert_eq!(FoldAction::from_packed(action.to_packed()), action);
        }
    }

    #[test]
    fn adjacent_chains_keep_independent_cursors_and_exit_targets() {
        let mut table = ChainTable::<T, u8>::new();
        let first = table.push_chain(
            1,
            IntermediateChain {
                steps: vec![(T::A, false), (T::B, true)],
                target: 2,
            },
        ) as usize;
        let second = table.push_chain(
            2,
            IntermediateChain {
                steps: vec![(T::C, true); u16::MAX as usize],
                target: 3,
            },
        ) as usize;
        assert_eq!(
            table.step(1, first, 1),
            ChainStep {
                expected: T::B,
                target: ShiftTarget::new(2, true),
                next_offset: 0,
            }
        );
        assert_eq!(table.step(2, second, 0).next_offset, 1);
        let last = u16::MAX as usize - 1;
        assert_eq!(
            table.step(2, second, last - 1),
            ChainStep {
                expected: T::C,
                target: ShiftTarget::new(2, true),
                next_offset: u16::MAX - 1,
            }
        );
        assert_eq!(
            table.step(2, second, last),
            ChainStep {
                expected: T::C,
                target: ShiftTarget::new(3, true),
                next_offset: 0,
            }
        );
    }

    #[test]
    fn unranked_sparse_rows_search_both_sides_of_the_cutoff() {
        // Exercise linear and binary search with gaps between keys and
        // a nonzero starting offset for the second row.
        let row = |len| IntermediateState {
            shift_goto_map_term: (0..len)
                .map(|i| (TestTerm(2 * i), IntermediateShift::new(1, true)))
                .collect(),
            shift_goto_map_nonterm: vec![],
            reduce_map: vec![],
            shift_first_terms: vec![],
            chain: None,
            ruleset: vec![],
        };
        let tables: SparseFlatTables<TestTerm, TestNonTerm, u8, u8> = IntermediateTables {
            state_rows: vec![row(8), row(9)],
            rules: vec![],
        }
        .into();
        for (state, len) in [(0, 8), (1, 9)] {
            for key in 0..=18 {
                assert_eq!(
                    tables.shift_goto_class(state, TestTerm(key)),
                    (key % 2 == 0 && key / 2 < len).then_some(ShiftTarget::new(1, true))
                );
            }
        }
    }

    #[test]
    fn ranked_sparse_rows_preserve_local_actions_and_misses() {
        let row = |target, rule| IntermediateState {
            shift_goto_map_term: vec![
                (T::A, IntermediateShift::new(target, true)),
                (T::C, IntermediateShift::new(target, false)),
            ],
            shift_goto_map_nonterm: vec![],
            reduce_map: vec![(T::C, vec![rule]), (T::Eof, vec![rule])],
            shift_first_terms: vec![T::C],
            chain: None,
            ruleset: vec![],
        };
        let plain: SparseFlatTables<T, NT, u8, u8> = IntermediateTables {
            state_rows: vec![row(1, 0), row(0, 1)],
            rules: vec![RuleInfo { lhs: NT::S, len: 1 }; 2],
        }
        .into();
        let ranked = plain
            .clone()
            .with_terminal_ranks(&[0, 0], &[0, 255, 1, 255, 2, 255]);
        for state in 0..2 {
            for term in [T::A, T::B, T::C, T::Error, T::Eof, T::Start] {
                assert_eq!(
                    ranked.shift_goto_class(state, term),
                    plain.shift_goto_class(state, term)
                );
                assert_eq!(ranked.reduce(state, term), plain.reduce(state, term));
                assert_eq!(
                    ranked
                        .term_action(state, term)
                        .map(TermActionRef::shift_reduce_order),
                    plain
                        .term_action(state, term)
                        .map(TermActionRef::shift_reduce_order)
                );
            }
        }
    }

    #[test]
    fn sparse_and_dense_tables_share_identical_chain_and_accept_semantics() {
        let make_intermediate = || IntermediateTables {
            state_rows: vec![
                // State 0: VirtualStart -> State 1
                IntermediateState {
                    shift_goto_map_term: vec![(T::Start, IntermediateShift::new(1, false))],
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
        let direct: DirectDenseTables<T, NT, u8, u8, 6, 1> = make_intermediate().into();

        fn verify<P: ParserTables<TermClass = T, NonTerm = NT, StateIndex = u8>>(t: &P) {
            assert!(!t.is_chain_state(0));
            assert!(!t.is_accept(0));
            assert!(t.chain_step(0, 0).is_none());

            // Chain state must never report is_accept == true despite empty action/goto rows,
            // and direct terminal/expected queries must safely report empty rather than misread
            // the chain tag as a row slice length.
            assert!(t.is_chain_state(1));
            assert!(!t.is_accept(1));
            assert!(t.term_action(1, T::A).is_none());
            assert!(t.term_action(1, T::B).is_none());
            assert!(t.shift_goto_class(1, T::A).is_none());
            assert!(t.reduce(1, T::A).is_none());
            assert_eq!(t.expected_shift_term(1).count(), 0);
            assert_eq!(t.expected_shift_nonterm(1).count(), 0);
            assert_eq!(t.expected_reduce_rule(1).count(), 0);
            assert_eq!(t.state_count(), 3);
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
        verify(&sparse.with_terminal_ranks(
            &[0, 6, 6],
            &[255, 255, 255, 255, 255, 0, 255, 255, 255, 255, 255, 255],
        ));
        verify(&dense);
        verify(&direct);
    }

    #[test]
    fn dfs_contexts_run_chains_on_both_sparse_and_dense_tables() {
        use alloc::string::{String, ToString};
        use std::sync::OnceLock;

        use crate::DefaultLocation;
        use crate::parser::Parser;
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
            type Allocator = alloc::alloc::Global;
            type Term = char;
            type NonTerm = NT;
            type ReduceActionError = ();
            type Location = DefaultLocation;

            fn new_empty() -> Self {
                TestData::Empty
            }
            fn new_terminal(
                term: Self::Term,
                _: Self::Allocator,
            ) -> crate::parser::allocation::AllocResult<Self> {
                Ok(TestData::Terminal(term))
            }
            fn reduce_action(
                data_stack: &mut Vec<Self>,
                location_stack: &mut Vec<Self::Location>,
                _push_data: bool,
                rule_index: usize,
                _location0: &Self::Location,
            ) -> Result<(), crate::parser::Failure<Self::ReduceActionError>> {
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
                        shift_goto_map_term: vec![(T::Start, IntermediateShift::new(1, false))],
                        shift_goto_map_nonterm: vec![],
                        reduce_map: vec![],
                        shift_first_terms: vec![],
                        chain: None,
                        ruleset: vec![],
                    },
                    IntermediateState {
                        shift_goto_map_term: vec![(T::A, IntermediateShift::new(2, true))],
                        shift_goto_map_nonterm: vec![(NT::S, IntermediateShift::new(4, true))],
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
                        shift_goto_map_term: vec![(T::Eof, IntermediateShift::new(5, false))],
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

        struct DirectDenseParser;
        impl Parser for DirectDenseParser {
            type Term = char;
            type TermClass = T;
            type NonTerm = NT;
            type StateIndex = u8;
            type ReduceRules = u8;
            type Tables = DirectDenseTables<T, NT, u8, u8, 6, 1>;
            const ERROR_USED: bool = false;
            fn get_tables() -> &'static Self::Tables {
                static TABLES: OnceLock<DirectDenseTables<T, NT, u8, u8, 6, 1>> = OnceLock::new();
                TABLES.get_or_init(|| make_tables().into())
            }
            fn __rusty_lr_parser_version() -> (usize, usize, usize) {
                crate::versions::EXPECTED_RUSTY_LR_PARSER_VERSION
            }
        }

        macro_rules! check_parser {
            ($P:ty) => {{
                let mut dfs = DfsContext::<$P, TestData, StartS, u8, 1>::new();

                dfs.feed('a').unwrap();

                // At chain offset 0: expects 'b'.
                assert!(dfs.can_feed(&'b') && !dfs.can_feed(&'c') && !dfs.can_accept());
                assert_eq!(
                    dfs.expected_token().0.into_iter().collect::<Vec<_>>(),
                    vec![T::B]
                );

                // Probe an invalid mid-chain token on a copy.
                assert!(dfs.clone().feed('c').is_err());

                dfs.feed('b').unwrap();

                // At chain offset 1: expects 'c'.
                assert!(dfs.can_feed(&'c') && !dfs.can_feed(&'b') && !dfs.can_accept());

                let mut dfs_c = dfs.clone();

                for f in [&mut dfs, &mut dfs_c] {
                    f.feed('c').unwrap();
                    assert!(f.can_accept());
                    assert_eq!(f.accept().unwrap(), "a_c");
                }
            }};
        }

        check_parser!(SparseParser);
        check_parser!(DenseParser);
        check_parser!(DirectDenseParser);
    }

    #[test]
    fn term_shift_fold_dedup_and_lookup() {
        let fold_init = FoldAction::Init { rule: 1 };
        let fold_append = FoldAction::AppendLoop {
            rule: 2,
            pop_extra: 1,
        };
        let make_intermediate = || IntermediateTables {
            state_rows: vec![
                IntermediateState {
                    shift_goto_map_term: vec![
                        (TestTerm(0), IntermediateShift::new(1, false)),
                        (
                            TestTerm(1),
                            IntermediateShift::with_fold(2, true, fold_init),
                        ),
                        (
                            TestTerm(2),
                            IntermediateShift::with_fold(2, true, fold_init),
                        ),
                        (
                            TestTerm(3),
                            IntermediateShift::with_fold(1, true, fold_append),
                        ),
                    ],
                    shift_goto_map_nonterm: vec![
                        (TestNonTerm(0), IntermediateShift::new(1, false)),
                        (TestNonTerm(1), IntermediateShift::new(2, true)),
                    ],
                    reduce_map: vec![(TestTerm(4), vec![0])],
                    shift_first_terms: vec![],
                    chain: None,
                    ruleset: vec![],
                },
                IntermediateState {
                    shift_goto_map_term: vec![(
                        TestTerm(0),
                        IntermediateShift::with_fold(2, true, fold_init),
                    )],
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
            rules: vec![RuleInfo {
                lhs: TestNonTerm(0),
                len: 1,
            }],
        };

        let sparse: SparseFlatTables<TestTerm, TestNonTerm, u8, u8> = make_intermediate().into();
        let dense: DenseFlatTables<TestTerm, TestNonTerm, u8, u8> = make_intermediate().into();

        let direct: DirectDenseTables<TestTerm, TestNonTerm, u8, u8, 5, 2> =
            make_intermediate().into();

        // Identical `(ShiftTarget, FoldAction)` entries are deduplicated across states.
        assert_eq!(sparse.term_fold_targets.len(), 2);
        assert_eq!(dense.term_fold_targets.len(), 2);

        fn verify<T: ParserTables<TermClass = TestTerm, NonTerm = TestNonTerm, StateIndex = u8>>(
            tables: &T,
            fold_init: FoldAction,
            fold_append: FoldAction,
        ) {
            assert_eq!(
                tables.shift_goto_nonterm(0, TestNonTerm(0)),
                Some(ShiftTarget::new(1, false))
            );
            assert_eq!(
                tables.shift_goto_nonterm(0, TestNonTerm(1)),
                Some(ShiftTarget::new(2, true))
            );
            assert_eq!(tables.shift_goto_nonterm(0, TestNonTerm(999)), None);
            let a0 = tables.term_action(0, TestTerm(0)).unwrap();
            assert!(matches!(
                a0,
                TermActionRef::Shift(ShiftTarget {
                    state: 1,
                    push: false
                })
            ));
            assert_eq!(a0.shift(), Some(ShiftTarget::new(1, false)));
            assert_eq!(
                a0.shift_with_fold(),
                Some((ShiftTarget::new(1, false), FoldAction::None))
            );
            assert!(a0.reduce().is_none());

            for t in [TestTerm(1), TestTerm(2)] {
                let a = tables.term_action(0, t).unwrap();
                assert!(matches!(
                    a,
                    TermActionRef::ShiftFold(ShiftTarget { state: 2, push: true }, f) if f == fold_init
                ));
                assert_eq!(a.shift(), Some(ShiftTarget::new(2, true)));
                assert_eq!(
                    a.shift_with_fold(),
                    Some((ShiftTarget::new(2, true), fold_init))
                );
                assert!(a.reduce().is_none());
            }

            let a3 = tables.term_action(0, TestTerm(3)).unwrap();
            assert_eq!(
                a3.shift_with_fold(),
                Some((ShiftTarget::new(1, true), fold_append))
            );

            let a4 = tables.term_action(0, TestTerm(4)).unwrap();
            assert!(matches!(a4, TermActionRef::Reduce(_)));
            assert!(a4.shift().is_none());
            assert!(a4.shift_with_fold().is_none());

            assert_eq!(
                tables.action_terminals(0).collect::<Vec<_>>(),
                vec![
                    TestTerm(0),
                    TestTerm(1),
                    TestTerm(2),
                    TestTerm(3),
                    TestTerm(4)
                ]
            );
            let expected_shifts: Vec<_> = tables.expected_shift_term(0).collect();
            assert_eq!(
                expected_shifts,
                vec![TestTerm(0), TestTerm(1), TestTerm(2), TestTerm(3)]
            );
            let expected_reduces: Vec<usize> = tables
                .expected_reduce_rule(0)
                .map(|r| crate::parser::table::Index::into_usize(r))
                .collect();
            assert_eq!(expected_reduces, vec![0]);

            let s1_a0 = tables.term_action(1, TestTerm(0)).unwrap();
            assert_eq!(
                s1_a0.shift_with_fold(),
                Some((ShiftTarget::new(2, true), fold_init))
            );
        }

        verify(&sparse, fold_init, fold_append);
        let ranked = sparse.with_terminal_ranks(
            &[0, 5, 10],
            &[
                0, 1, 2, 3, 4, 0, 255, 255, 255, 255, 255, 255, 255, 255, 255,
            ],
        );
        verify(&ranked, fold_init, fold_append);
        verify(&dense, fold_init, fold_append);
        verify(&direct, fold_init, fold_append);
    }
}
