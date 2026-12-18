/// A trait for semantic values stored on the parser data stack.
///
/// Generated parsers implement this trait for the enum that represents terminal,
/// non-terminal, and empty semantic values. Parser contexts store these values
/// directly in `Vec<Self>`.
pub trait SemanticValue: Sized {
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
    pub struct Probe<T>(std::marker::PhantomData<T>);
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
        type List = Vec<T>;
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
#[derive(Debug, Default, PartialEq, Eq)]
pub struct Shared<T>(std::sync::Arc<T>);

impl<T> From<T> for Shared<T> {
    fn from(value: T) -> Self {
        Self(std::sync::Arc::new(value))
    }
}

impl<T> Clone for Shared<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T> std::ops::Deref for Shared<T> {
    type Target = T;
    fn deref(&self) -> &T {
        &self.0
    }
}

impl<T: Clone> std::ops::DerefMut for Shared<T> {
    fn deref_mut(&mut self) -> &mut T {
        std::sync::Arc::make_mut(&mut self.0)
    }
}

#[cfg(test)]
#[test]
fn shared_data_detaches_on_write() {
    let original = Shared::from(vec![1]);
    let mut branch = original.clone();
    assert!(std::ptr::eq(&*original, &*branch));
    branch.push(2);
    assert_eq!(*original, [1]);
    assert_eq!(*branch, [1, 2]);
}
