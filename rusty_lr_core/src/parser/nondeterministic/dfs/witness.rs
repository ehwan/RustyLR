//! Record only the choices made on the current branch. Parser tables and
//! input are independent arguments to the Lean checker.
use super::*;
use alloc::alloc::{Allocator, Global};
use core::fmt;

/// Unchecked syntax evidence for one accepting occurrence.
///
/// `Display` writes the version 1 JSON consumed by `rustylr-check --check-path`.
/// The input, expected start and generator certificate must be supplied
/// independently. This evidence does not verify a Rust action or its result.
#[derive(Debug, Clone)]
pub struct ParseWitness<A: Allocator = Global> {
    /// Zero-based declaration index of the start symbol.
    pub start: u32,
    /// Zero-based choices in full cell order, before lookahead pruning.
    /// Forced actions are omitted.
    pub slots: Vec<usize, A>,
}

impl<A: Allocator> fmt::Display for ParseWitness<A> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, r#"{{"version":1,"start":{},"slots":["#, self.start)?;
        for (index, slot) in self.slots.iter().enumerate() {
            if index != 0 {
                f.write_str(",")?;
            }
            write!(f, "{slot}")?;
        }
        f.write_str("]}")
    }
}

/// A normal Rust value alongside evidence for the syntax path that produced it.
#[derive(Debug, Clone)]
pub struct Witnessed<T, A: Allocator = Global> {
    pub value: T,
    pub witness: ParseWitness<A>,
}

/// Requests outside the single-path profile fail before reading new input.
#[derive(Debug)]
pub enum WitnessError<E> {
    /// This grammar can shift the synthetic `error` token.
    Recovery,
    /// A merge can combine values from multiple paths.
    Merge,
    /// Recording must start before the first token.
    MissingPrefix,
    /// The underlying parser failed, including allocation of path evidence.
    Parse(E),
}

impl<E: fmt::Display> fmt::Display for WitnessError<E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Recovery => {
                f.write_str("use begin_strict_witness to parse without error recovery")
            }
            Self::Merge => f.write_str("syntax witnesses exclude semantic merges"),
            Self::MissingPrefix => f.write_str("begin recording before the first token"),
            Self::Parse(e) => e.fmt(f),
        }
    }
}

impl<E: core::error::Error + 'static> core::error::Error for WitnessError<E> {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        match self {
            // The wrapper forwards Display, so expose the underlying cause
            // without printing the parser failure twice in an error chain.
            Self::Parse(e) => e.source(),
            _ => None,
        }
    }
}

// DFS resumes the innermost fork first. Every live checkpoint therefore
// owns a prefix of this one vector, even when the pool recycles its node.
#[derive(Clone)]
pub(super) struct Recording<A: Allocator> {
    slots: Vec<usize, A>,
    first_untried: usize,
}

impl<A: Allocator + Copy> Recording<A> {
    pub(super) fn try_copy(&self) -> AllocResult<Self> {
        Ok(Self {
            slots: copy_vec(&self.slots)?,
            first_untried: self.first_untried,
        })
    }

    pub(super) fn resume(&mut self, prefix: usize) {
        // Different slots can carry the same rule. Resume strictly after
        // the previous one even when that action rejected its branch.
        self.first_untried = self.slots[prefix] + 1;
        self.slots.truncate(prefix);
    }
}

type Answer<D, S> = Witnessed<<S as StartExtractor<D>>::StartType, <D as SemanticValue>::Allocator>;
type Error<P, D> = WitnessError<
    Failure<
        ParseError<
            <D as SemanticValue>::Term,
            <D as SemanticValue>::Location,
            <D as SemanticValue>::ReduceActionError,
            <P as Parser>::TermClass,
            <D as SemanticValue>::Allocator,
        >,
    >,
>;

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
    pub(super) fn choice_prefix(&self) -> usize {
        self.recording.as_ref().map_or(0, |r| r.slots.len())
    }

    // Consult the original cell on commitment. The planner can remove
    // entire subtrees and relink siblings, so the plan's remaining length
    // cannot supply a slot number. Equal moves have identical CFG previews.
    pub(super) fn record_choice(
        &mut self,
        node: NodeId,
        class: P::TermClass,
        reduction: Option<usize>,
    ) -> AllocResult<()> {
        let Some(recording) = &mut self.recording else {
            return Ok(());
        };
        let Some(action) = self.tables.term_action(self.pool.state(node), class) else {
            return Ok(()); // compressed chain
        };
        let Some(rules) = action.reduce() else {
            return Ok(());
        };
        let ids = rules.to_iter();
        if ids.len() + usize::from(action.shift().is_some()) < 2 {
            return Ok(());
        }
        let shift_first = matches!(action.shift_reduce_order(), ShiftReduceOrder::ShiftFirst);
        let start = core::mem::take(&mut recording.first_untried);
        let slot = match reduction {
            Some(rule) => {
                ids.enumerate()
                    .map(|(i, id)| (i + usize::from(shift_first), id))
                    .find(|(i, id)| *i >= start && id.into_usize() == rule)
                    .expect("planned reduction belongs to the untried cell suffix")
                    .0
            }
            None if shift_first => 0,
            None => ids.len(),
        };
        debug_assert!(slot >= start);
        recording.slots.push_checked(slot)
    }

    /// Enable incremental choice recording before the first `feed` or
    /// `feed_many`. Repeated calls keep the existing prefix. A reset clears
    /// the recording. A cloned context has an independent copy.
    ///
    /// Returns [`WitnessError`] if the grammar uses merges, if recording
    /// starts late, or if recovery is enabled without an explicit call to
    /// [`Self::begin_strict_witness`].
    pub fn begin_witness(&mut self) -> Result<(), Error<P, Data>> {
        self.start_recording(false)
    }

    /// Record ordinary paths even for a grammar with `error` productions.
    ///
    /// Call before the first token. Until reset, a syntax error fails the
    /// feed instead of attempting panic recovery. This makes each reported
    /// witness replayable on the original input. Normal backtracking and
    /// semantic rejection still apply. Merges remain unsupported.
    pub fn begin_strict_witness(&mut self) -> Result<(), Error<P, Data>> {
        self.start_recording(true)
    }

    fn start_recording(&mut self, strict: bool) -> Result<(), Error<P, Data>> {
        if Data::HAS_MERGES {
            return Err(WitnessError::Merge);
        }
        if self.recording.is_none() {
            if self.next_input_index != 0 {
                return Err(WitnessError::MissingPrefix);
            }
            if P::ERROR_USED && !strict {
                return Err(WitnessError::Recovery);
            }
            self.recording = Some(Recording {
                slots: Vec::new_in(self.allocator),
                first_untried: 0,
            });
        }
        Ok(())
    }

    fn capture(&mut self, value: Start::StartType) -> AllocResult<Answer<Data, Start>> {
        let slots = if self.checkpoints.is_empty() {
            self.recording.take().unwrap().slots
        } else {
            copy_vec(&self.recording.as_ref().unwrap().slots)?
        };
        Ok(Witnessed {
            value,
            witness: ParseWitness {
                start: Start::BRANCH_INDEX,
                slots,
            },
        })
    }
}

impl<
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm, StateIndex = StateIndex>,
    Data: SemanticValue + Clone,
    Start: StartExtractor<Data>,
    StateIndex: Index,
    const MAX_REDUCE_RULES: usize,
    const LIST_FOLD_SLOTS: usize,
    Store: StreamStorage<Data>,
> Context<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>
where
    P::Term: Clone,
    P::NonTerm: fmt::Debug,
{
    /// Like [`Self::parse`], with an unchecked witness for the first success.
    /// See [`Self::begin_witness`] for unsupported grammars and incremental use.
    pub fn parse_with_witness<K, I: FeedInput<P::Term, K>>(
        &mut self,
        input: I,
    ) -> Result<Answer<Data, Start>, Error<P, Data>>
    where
        Data::Location: Default,
    {
        self.begin_witness()?;
        self.feed_many(input).map_err(WitnessError::Parse)?;
        self.accept_with_witness()
    }

    /// Like [`Self::parse_all`], with one unchecked witness per result.
    /// Recording does not rerun actions. Equal values retain separate paths.
    /// Allocation failure while saving the first answer fails the call.
    /// A later allocation failure ends the iterator after one error item.
    pub fn parse_all_with_witness<K, I: FeedInput<P::Term, K>>(
        &mut self,
        input: I,
    ) -> Result<
        impl Iterator<Item = AllocResult<Answer<Data, Start>>>
        + use<P, Data, Start, StateIndex, K, I, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Error<P, Data>,
    >
    where
        Data::Location: Default,
    {
        self.begin_witness()?;
        self.feed_many(input).map_err(WitnessError::Parse)?;
        self.accept_all_with_witness()
    }

    /// Finish a recording started by [`Self::begin_witness`] with implicit EOF.
    pub fn accept_with_witness(&mut self) -> Result<Answer<Data, Start>, Error<P, Data>> {
        self.accept_witness_at(None)
    }

    /// Like [`Self::accept_with_witness`] with an explicit EOF location.
    pub fn accept_location_with_witness(
        &mut self,
        location: Data::Location,
    ) -> Result<Answer<Data, Start>, Error<P, Data>> {
        self.accept_witness_at(Some(location))
    }

    fn accept_witness_at(
        &mut self,
        eof: Option<Data::Location>,
    ) -> Result<Answer<Data, Start>, Error<P, Data>> {
        self.begin_witness()?;
        let value = self.accept_with_eof(eof).map_err(WitnessError::Parse)?;
        self.capture(value)
            .map_err(|e| WitnessError::Parse(Failure::Allocation(e)))
    }

    /// Finish incremental input and lazily yield the remaining alternatives.
    /// See [`Self::parse_all_with_witness`] for allocation and ordering semantics.
    pub fn accept_all_with_witness(
        &mut self,
    ) -> Result<
        impl Iterator<Item = AllocResult<Answer<Data, Start>>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Error<P, Data>,
    > {
        self.accept_all_witness_at(None)
    }

    /// Like [`Self::accept_all_with_witness`] with an explicit EOF location.
    pub fn accept_all_location_with_witness(
        &mut self,
        location: Data::Location,
    ) -> Result<
        impl Iterator<Item = AllocResult<Answer<Data, Start>>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Error<P, Data>,
    > {
        self.accept_all_witness_at(Some(location))
    }

    fn accept_all_witness_at(
        &mut self,
        eof: Option<Data::Location>,
    ) -> Result<
        impl Iterator<Item = AllocResult<Answer<Data, Start>>>
        + use<P, Data, Start, StateIndex, MAX_REDUCE_RULES, LIST_FOLD_SLOTS, Store>,
        Error<P, Data>,
    > {
        self.begin_witness()?;
        let result = self.accept_all_with_eof_inner(eof, Self::capture);
        if matches!(result, Err(Failure::Allocation(_))) {
            self.abandon();
        }
        result.map_err(WitnessError::Parse)
    }
}
