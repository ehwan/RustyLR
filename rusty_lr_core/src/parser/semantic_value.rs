use alloc::boxed::Box;
use alloc::vec::Vec;

/// A trait for semantic values stored on the parser data stack.
///
/// Generated parsers implement this trait for the enum that represents terminal,
/// non-terminal, and empty semantic values. Parser contexts store these values
/// directly in `Vec<Self>`.
pub trait SemanticValue: Sized {
    #[doc(hidden)]
    const COMPILED_BATCH: bool = false;

    /// Exchange an empty root allocation with a generated thread-local slot.
    #[doc(hidden)]
    fn exchange_spare<I: 'static>(_stack: &mut super::nondeterministic::SpareStack<Self, I>) {}

    /// A direct parser can consume runs without replaying individual shifts.
    #[doc(hidden)]
    const HAS_BYTE_RUNS: bool = false;
    #[doc(hidden)]
    fn byte_run(_state: usize) -> &'static [(u8, u8)] {
        &[]
    }

    /// Apply verified terminal appends to the current list in input order.
    #[doc(hidden)]
    fn append_run<T: super::input::BatchInput>(
        _state: usize,
        _rule: usize,
        _values: &mut [Self],
        _input: &mut T,
    ) -> usize {
        0
    }

    #[doc(hidden)]
    #[inline(always)]
    fn skip_ignored<T: super::input::BatchInput>(state: usize, input: &mut T) -> usize {
        input.skip_run(Self::byte_run(state))
    }

    /// Execute real lookaheads on an exclusive deterministic stack.
    /// A pending lookahead belongs to the caller on a miss or rejection.
    /// Never synthesize EOF at the end of a batch.
    #[doc(hidden)]
    fn compiled_batch<
        I: crate::parser::table::Index,
        T: super::input::BatchInput<Item = (Self::Term, Self::Location, usize)>,
    >(
        _cursor: BinaryRun<'_, Self, I, T>,
        _values: &mut Vec<Self>,
        _loc: &mut Vec<Self::Location>,
        _offset: &mut u16,
    ) -> Result<(), (usize, Self::ReduceActionError)> {
        Ok(())
    }

    /// Opt into a generated stack of separate typed payloads.
    #[doc(hidden)]
    const TYPED_STACK: bool = false;

    #[doc(hidden)]
    fn payloads() -> impl PayloadStack<Self> {
        Vec::new()
    }
    /// Type for terminal symbols.
    type Term: 'static;
    /// Type for non-terminal symbols.
    type NonTerm: crate::parser::nonterminal::NonTerminal + 'static;
    /// Type for user data owned by the parsing context.
    type UserData;
    /// Type for `Err` variant returned by reduce action.
    type ReduceActionError;
    /// Type for location of the token.
    type Location: crate::Location;

    /// True when generated `reduce_action` skips touching `location_stack` because `Location::IS_NOOP`
    /// is true, allowing parser contexts to elide all `location_stack` pushes, pops, clones, and merges.
    /// Defaults to `false` for backward compatibility with older generated parsers and hand-written mocks.
    const ELIDE_NOOP_LOCATION_STACK: bool = false;

    /// Enables exhaustive, local ambiguity resolution at selected reductions.
    const HAS_MERGES: bool = false;

    /// Whether a reduction creates a merge boundary.
    fn is_merge_target(_lhs: Self::NonTerm) -> bool {
        false
    }

    /// Combine two alternatives at the same boundary, moving both values
    /// and both branches' user data. The lookahead and span are shared.
    fn merge(
        _lhs: Self::NonTerm,
        _left: (Self, Self::UserData),
        _right: (Self, Self::UserData),
        _lookahead: &crate::TerminalSymbol<Self::Term>,
        _location: &Self::Location,
    ) -> (Self, Self::UserData) {
        unreachable!("no merge action for this nonterminal")
    }

    /// Release values needed only during the fold, even for a singleton.
    fn finish_merge(_lhs: Self::NonTerm, _value: &mut Self) {}

    fn new_empty() -> Self;
    fn new_terminal(term: Self::Term) -> Self;

    /// Performs a reduce action with the given production rule index.
    ///
    /// Returning `Err` rejects only this reduction path.
    /// Other reductions and any competing shift remain available.
    fn reduce_action(
        // the child values for the reduction
        // the caller (usually from generated code) must pop all of the values used for this reduce_action
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<Self::Location>,
        push_data: bool,

        // the index of the production rule to reduce
        rule_index: usize,

        // the lookahead token that caused this reduce action
        lookahead: &crate::TerminalSymbol<Self::Term>,
        // user data owned by the parsing context
        userdata: &mut Self::UserData,
        // location of this non-terminal, e.g. `@$`
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError>;

    /// Generated contexts use this flag to size each forced reduction's fold
    /// storage. Terminal folds live on table shifts and need no plan slot.
    const HAS_LIST_FOLDS: bool = false;

    /// Pure list reduction eligible immediately after a successful nonterminal
    /// reduction in the same forced DFS plan. No lookup remains for grammars
    /// without eligible lists.
    #[inline(always)]
    fn planned_list_fold(_rule_index: usize) -> super::table::FoldAction {
        super::table::FoldAction::None
    }

    /// Performs an in-place length-1 pure pattern fold (`VecInit` or `OptionSome`)
    /// on the incoming element at the top of `data_stack`.
    fn fold_init(_data_stack: &mut Vec<Self>, rule_index: usize) {
        unreachable!("Invalid fold_init rule: {}", rule_index);
    }

    /// Performs an in-place left-recursive pure pattern append (`VecPush`) on `data_stack`.
    ///
    /// Pops the incoming element from the top of `data_stack`, discards `pop_extra` intermediate
    /// entries (e.g., separator tokens), and pushes the element into the `Vec` now at the top.
    fn fold_append(_data_stack: &mut Vec<Self>, rule_index: usize, _pop_extra: usize) {
        unreachable!("Invalid fold_append rule: {}", rule_index);
    }
}

/// Extracts the accepted start value from the generated semantic-value enum.
#[doc(hidden)]
pub trait StartExtractor<Data: SemanticValue>: Sized {
    type StartType;

    const BRANCH_INDEX: u32;

    fn extract(value: Data) -> Option<Self::StartType>;
}

/// Storage for generated token repetitions observed only through their length.
#[doc(hidden)]
pub mod count {
    // The generator sees a concrete Rust type but cannot inspect its trait
    // implementations. At the use site the inherent constant takes precedence
    // over the fallback trait only if the concrete type implements Copy.
    pub struct Probe<T>(core::marker::PhantomData<T>);
    pub trait Fallback {
        const IS_COPY: bool = false;
    }
    impl<T> Fallback for Probe<T> {}
    impl<T: Copy> Probe<T> {
        pub const IS_COPY: bool = true;
    }

    pub struct Select<const COPY: bool>;
    pub trait Storage<T> {
        type List;
    }
    impl<T> Storage<T> for Select<false> {
        type List = alloc::vec::Vec<T>;
    }
    impl<T: Copy> Storage<T> for Select<true> {
        type List = Count;
    }

    #[derive(Default, Clone)]
    pub struct Count(usize);
    impl Count {
        #[inline]
        pub fn push<T: Copy>(&mut self, _: T) {
            self.0 += 1;
        }
        #[inline]
        pub fn len(&self) -> usize {
            self.0
        }
    }
}

#[cfg(not(target_has_atomic = "ptr"))]
use alloc::rc::Rc as SharedPtr;
#[cfg(target_has_atomic = "ptr")]
use alloc::sync::Arc as SharedPtr;

/// A branch-local value that shares storage until a mutable borrow.
///
/// Cloning a checkpoint clones the handle. The first mutable borrow of a
/// shared value calls `T::clone`. Immutable reads, including lookups in a
/// symbol table, need no deep copy. Prefer plain values for small Copy types.
///
/// Use this only when deferring or skipping clones and drops is acceptable.
/// Interior mutation through a shared reference is visible to every branch.
/// Wrap the individual field that benefits from sharing, so that writes to
/// unrelated fields do not cause a copy.
///
/// This uses `Arc` on targets with pointer-width atomic operations. On targets
/// without them it uses `Rc`, so the handle cannot be sent or shared between threads.
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Shared<T>(SharedPtr<T>);

impl<T> From<T> for Shared<T> {
    fn from(value: T) -> Self {
        Self(SharedPtr::new(value))
    }
}

impl<T> Clone for Shared<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T> core::ops::Deref for Shared<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.0
    }
}

impl<T: Clone> core::ops::DerefMut for Shared<T> {
    fn deref_mut(&mut self) -> &mut T {
        SharedPtr::make_mut(&mut self.0)
    }
}

/// A borrowed view of the deterministic loop. The lookahead is always
/// the next unshifted token, including on a rejected semantic action.
#[doc(hidden)]
pub struct BinaryRun<'a, D: SemanticValue, I, T> {
    pub states: &'a mut Vec<I>,
    pub tables: &'a crate::parser::table::DirectTables,
    pub user: &'a mut D::UserData,
    pub input: &'a mut T,
    pub consumed: &'a mut usize,
    pub look: &'a mut Option<(crate::TerminalSymbol<D::Term>, D::Location, usize)>,
}

/// Storage for deterministic contexts that keep typed columns between
/// single-token feeds. Other parsers use () and pay no space overhead.
#[doc(hidden)]
pub trait StreamStorage<D: SemanticValue>: Default {
    type Columns: PayloadStack<D> + Default;
    const ENABLED: bool;
    fn columns(&self) -> Option<&Self::Columns> {
        None
    }
    fn take_columns(&mut self) -> Option<Box<Self::Columns>>;
    fn keep_columns(&mut self, columns: Box<Self::Columns>);
}

impl<D: SemanticValue> StreamStorage<D> for () {
    type Columns = Vec<D>;
    const ENABLED: bool = false;
    fn take_columns(&mut self) -> Option<Box<Self::Columns>> {
        None
    }
    fn keep_columns(&mut self, _: Box<Self::Columns>) {
        unreachable!()
    }
}

impl<D: SemanticValue, C: PayloadStack<D> + Default> StreamStorage<D> for Option<Box<C>> {
    type Columns = C;
    const ENABLED: bool = true;
    fn columns(&self) -> Option<&C> {
        self.as_deref()
    }
    fn take_columns(&mut self) -> Option<Box<C>> {
        self.take()
    }
    fn keep_columns(&mut self, columns: Box<C>) {
        *self = Some(columns);
    }
}

/// Split the logical value stack into typed LIFO payloads. Tags can
/// be explicit or recovered from the LR state path at batch boundaries.
/// A tag's most recent live occurrence always owns the last payload of
/// that type, so an explicit offset per occurrence is unnecessary.
#[doc(hidden)]
pub trait PayloadStack<D: SemanticValue> {
    /// Generated Data prints only its variant name. Expose the same
    /// labels for a packed stack without cloning any user payloads.
    fn debug_name<I: crate::parser::table::Index>(&self, _states: &[I], _i: usize) -> &'static str {
        unreachable!("only stored columns have implicit debug names")
    }

    fn reduce(
        &mut self,
        loc: &mut Vec<D::Location>,
        push: bool,
        id: usize,
        t: &crate::TerminalSymbol<D::Term>,
        u: &mut D::UserData,
        l: &mut D::Location,
    ) -> Result<(), D::ReduceActionError>;
    #[inline(always)]
    fn has_runs(&self) -> bool {
        false
    }
    /// Consume a proven cycle and leave the first unhandled lookahead
    /// for ordinary dispatch. None means that the iterator ended.
    #[inline(always)]
    fn run<I: crate::parser::table::Index, T: Iterator<Item = (D::Term, D::Location, usize)>>(
        &mut self,
        _cursor: BinaryRun<'_, D, I, T>,
    ) -> Result<(), (usize, D::ReduceActionError)> {
        Ok(())
    }
    fn reserve_tags(&mut self) {}
    #[inline(always)]
    fn shift(&mut self, term: D::Term, push: bool) {
        self.store(if push {
            D::new_terminal(term)
        } else {
            D::new_empty()
        });
    }
    fn store(&mut self, value: D);
    fn take(&mut self) -> Option<D>;
    /// Reconstitute the ordinary value stack for incremental feeds and EOF.
    #[inline(always)]
    fn restore<I: crate::parser::table::Index>(&mut self, _states: &[I], values: &mut Vec<D>) {
        while let Some(x) = self.take() {
            values.push(x);
        }
        values.reverse();
    }
    #[inline(always)]
    fn load_rhs(&mut self, values: &mut Vec<D>, count: usize) {
        debug_assert!(values.is_empty());
        for _ in 0..count {
            values.push(self.take().unwrap());
        }
        values.reverse();
    }
}
impl<D: SemanticValue> PayloadStack<D> for Vec<D> {
    fn reduce(
        &mut self,
        loc: &mut Vec<D::Location>,
        push: bool,
        id: usize,
        t: &crate::TerminalSymbol<D::Term>,
        u: &mut D::UserData,
        l: &mut D::Location,
    ) -> Result<(), D::ReduceActionError> {
        D::reduce_action(self, loc, push, id, t, u, l)
    }
    fn store(&mut self, value: D) {
        self.push(value);
    }
    fn take(&mut self) -> Option<D> {
        self.pop()
    }
}

/// Select a bounded, inline slot only for small payloads. Large payloads
/// retain the usual demand-allocated storage.
#[doc(hidden)]
pub struct Slot<const INLINE: bool>;
#[doc(hidden)]
pub trait PayloadStorage<T, const N: usize = 1> {
    type Stack;
}
impl<T, const N: usize> PayloadStorage<T, N> for Slot<false> {
    type Stack = Vec<T>;
}
impl<T, const N: usize> PayloadStorage<T, N> for Slot<true> {
    type Stack = arrayvec::ArrayVec<T, N>;
}

/// Storage for payloads that can nest. Keep the most recent
/// values inline. Move full chunks to a single growable buffer in
/// insertion order, so a pop can check the inline part first.
#[doc(hidden)]
pub trait RecursiveStorage<T, const N: usize> {
    type Stack;
}
impl<T, const N: usize> RecursiveStorage<T, N> for Slot<false> {
    type Stack = Vec<T>;
}
impl<T, const N: usize> RecursiveStorage<T, N> for Slot<true> {
    type Stack = PayloadColumn<T, N>;
}

#[doc(hidden)]
#[derive(Clone)]
pub struct PayloadColumn<T, const N: usize> {
    older: Vec<T>,
    recent: arrayvec::ArrayVec<T, N>,
}

impl<T, const N: usize> Default for PayloadColumn<T, N> {
    fn default() -> Self {
        Self {
            older: Vec::new(),
            recent: arrayvec::ArrayVec::new(),
        }
    }
}

impl<T, const N: usize> PayloadColumn<T, N> {
    #[inline(always)]
    pub fn push(&mut self, value: T) {
        if self.recent.is_full() {
            self.spill(value);
        } else {
            self.recent.push(value);
        }
    }

    #[cold]
    fn spill(&mut self, value: T) {
        self.older.extend(self.recent.drain(..));
        self.recent.push(value);
    }

    #[inline(always)]
    pub fn pop(&mut self) -> Option<T> {
        self.recent.pop().or_else(|| self.pop_older())
    }
    #[cold]
    fn pop_older(&mut self) -> Option<T> {
        self.older.pop()
    }

    #[inline(always)]
    pub fn last_mut(&mut self) -> Option<&mut T> {
        if self.recent.is_empty() {
            self.last_older()
        } else {
            self.recent.last_mut()
        }
    }
    #[cold]
    fn last_older(&mut self) -> Option<&mut T> {
        self.older.last_mut()
    }
}

#[cfg(test)]
mod column_tests {
    use super::PayloadColumn;
    use alloc::borrow::ToOwned;
    use alloc::string::{String, ToString};
    use alloc::vec::Vec;
    #[test]
    fn nested_payloads_match_vec_across_spills_and_reuse() {
        // Use non-Copy values and exercise last_mut on both sides of
        // each boundary. Reuse the same column after draining it.
        let mut column = PayloadColumn::<String, 2>::default();
        let mut reference = Vec::new();
        for n in [1, 2, 3, 4, 17, 2049, 5, 1] {
            for i in 0..n {
                column.push(i.to_string());
                reference.push(i.to_string());
            }
            for i in 0..n {
                column.last_mut().unwrap().push('!');
                reference.last_mut().unwrap().push('!');
                if i % 3 == 1 {
                    column.push("extra".to_owned());
                    reference.push("extra".to_owned());
                    assert_eq!(column.pop(), reference.pop());
                }
                assert_eq!(column.pop(), reference.pop());
            }
            assert!(column.pop().is_none());
            assert!(column.last_mut().is_none());
        }
    }
}
#[cfg(test)]
#[test]
fn shared_data_detaches_on_write() {
    let original = Shared::from(alloc::vec![1]);
    let mut branch = original.clone();
    assert!(core::ptr::eq(&*original, &*branch));
    branch.push(2);
    assert_eq!(*original, [1]);
    assert_eq!(*branch, [1, 2]);
}
