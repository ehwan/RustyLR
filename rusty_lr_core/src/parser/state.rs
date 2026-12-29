use alloc::vec::Vec;

use crate::parser::table::IntermediateShift;

/// A compressed linear terminal-shift chain (`s_1 --c1--> s_2 --c2--> ... --ck--> target`)
/// collapsed into a single LR state `s_1` stepped via a runtime `sub_offset: u16` cursor.
#[derive(Debug, Clone)]
pub struct IntermediateChain<TermClass> {
    /// Expected `(terminal_class, push_data)` for each step `0..steps.len()`.
    pub steps: Vec<(TermClass, bool)>,
    /// Target state reached after consuming the final step (`steps.len() - 1`).
    pub target: usize,
}

/// One decoded parser-table row used by generated code and the grammar builder before converting
/// to a concrete runtime table layout.
#[derive(Clone)]
pub struct IntermediateState<TermClass, NonTerm> {
    pub shift_goto_map_term: Vec<(TermClass, IntermediateShift<usize>)>, // must be sorted
    pub shift_goto_map_nonterm: Vec<(NonTerm, IntermediateShift<usize>)>, // must be sorted
    pub reduce_map: Vec<(TermClass, Vec<usize>)>,                        // must be sorted
    /// Terminals whose unresolved shift/reduce conflict in this state prefers shifting first.
    pub shift_first_terms: Vec<TermClass>, // must be sorted
    /// Optional compressed linear terminal-shift chain owned by this state.
    /// When `Some`, `shift_goto_map_term`, `shift_goto_map_nonterm`, and `reduce_map` are empty.
    pub chain: Option<IntermediateChain<TermClass>>,
    pub ruleset: Vec<crate::production::LR0ItemRef>,
}
