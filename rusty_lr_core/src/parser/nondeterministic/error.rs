use crate::TerminalSymbol;
use crate::parser::terminalclass::TerminalClass;
use crate::parser::{ErrorKind, Failure};
use alloc::vec::Vec;
use core::alloc::Allocator;

/// Syntax and action diagnostics for a failed parse.
///
/// Generated modules call this type `SyntaxError<A>`. Their public `ParseError<A>`
/// wraps it in [`Failure::Syntax`](crate::parser::Failure::Syntax) and can
/// also represent an [allocation failure](crate::parser::AllocationError).
/// The diagnostic owns its branch data and can outlive the context. A borrowed
/// allocator must remain valid until this diagnostic is dropped.
///
/// `Display` summarizes the position, failure and expectations without
/// requiring the token or action error to implement a formatting trait.
/// `Debug` also shows the token and first rejection via their `Debug`
/// implementations. Alternate formatting adds branch states and removes
/// summary limits. Neither format prints branch user data. Inspect
/// [`Self::branch_errors`] explicitly for that data, or use
/// [`Report`](crate::parser::Report) for action messages via `Display`.
#[derive(Clone)]
pub struct ParseError<
    Term,
    Location,
    ReduceActionError,
    UserData,
    Class,
    A: Allocator = alloc::alloc::Global,
> {
    /// The terminal symbol that caused the error.
    pub term: crate::TerminalSymbol<Term>,
    /// Location of the terminal symbol.
    pub location: Location,
    /// Zero-based logical token position. EOF follows the final token.
    pub input_index: usize,
    /// Reported failures at this token. Each entry preserves the branch's
    /// reason and data at failure. Lookahead can prune paths and change
    /// the reported position, membership, multiplicity and stored order.
    pub branch_errors: Vec<ParseErrorBranch<ReduceActionError, UserData>, A>,
    /// Unique terminal classes in table index order that could shift on the reported
    /// `NoAction` stacks, including EOF when possible. The synthetic recovery
    /// symbol and an unreachable fallback class are excluded.
    ///
    /// Only branches that reached this input position contribute, after any
    /// forced reductions already performed. The parser simulates grammar
    /// transitions without running actions or replaying checkpoints.
    /// `None` means there was no such branch (only action errors or an
    /// invalid context). An empty vector means no terminal was viable.
    /// The context allocator owns the storage. If collection runs out of
    /// memory, parsing returns [`Failure::Allocation`](crate::parser::Failure::Allocation).
    pub expected: Option<Vec<Class, A>>,
    /// Whether this error was produced by using a context after it had already been consumed.
    pub invalid_context: bool,
}

/// Errors observed while processing one branch for a single lookahead.
///
/// A branch failure is either a grammatical `NoAction` at one parser state or one reduce-action
/// error raised at one parser state. Keeping that pair in a single value makes it explicit that
/// the state and semantic error came from the same branch. Reusing a context after
/// every branch has already been consumed is reported by `ParseError::invalid_context`, because no
/// reusable branch remains to attach branch-local state to.
#[derive(Clone, Debug)]
pub enum ParseErrorBranch<ReduceActionError, UserData> {
    /// No parser-table action was available for this branch.
    ///
    /// Forced reductions can already have run. The error owns the
    /// resulting user data and this parse cannot be resumed.
    NoAction {
        /// Parser state associated with this branch's failure.
        state: usize,
        /// User data owned by this branch when it failed.
        userdata: UserData,
    },
    /// A reduce action rejected this branch.
    ///
    /// The branch may have partially mutated semantic state before returning `Err`, so this branch
    /// is consumed and its user data is moved into the error.
    ReduceAction {
        /// Parser state associated with this branch's failure.
        state: usize,
        /// Error returned from the reduce action while replaying this branch.
        source: ReduceActionError,
        /// User data owned by this branch when it failed.
        userdata: UserData,
    },
}

impl<Term, Location, ReduceActionError, UserData, Class, A: Allocator>
    ParseError<Term, Location, ReduceActionError, UserData, Class, A>
{
    /// Classify failures at the reported position. An action may reject at
    /// EOF, so check [`Self::term`] independently for the lookahead.
    pub fn kind(&self) -> ErrorKind {
        if self.invalid_context {
            return ErrorKind::InvalidContext;
        }
        let count = self.action_errors().count();
        if count != 0 && count < self.branch_errors.len() {
            ErrorKind::Mixed
        } else if count != 0 {
            ErrorKind::Action
        } else if self.term.is_eof() {
            ErrorKind::UnexpectedEof
        } else {
            ErrorKind::Syntax
        }
    }

    /// Borrow every reported rejection at this position in stored branch order,
    /// including duplicates. No actions run during iteration.
    pub fn action_errors(&self) -> impl Iterator<Item = &ReduceActionError> {
        self.branch_errors
            .iter()
            .filter_map(ParseErrorBranch::reduce_action_error)
    }

    pub fn location(&self) -> &Location {
        &self.location
    }
    pub fn term(&self) -> &crate::TerminalSymbol<Term> {
        &self.term
    }
    /// States when the error occurred, flattened across all failed branches.
    pub fn states(&self) -> impl Iterator<Item = usize> + '_ {
        self.branch_errors.iter().flat_map(|branch| branch.states())
    }

    /// Borrow the exact [union of viable classes](Self::expected) for
    /// the reported `NoAction` stacks in class order. A different collection
    /// of failures may give a different union.
    pub fn expected_tokens(&self) -> Option<&[Class]> {
        self.expected.as_deref()
    }

    /// Iterate over the printable names without allocating another list.
    pub fn expected_token_str(&self) -> Option<impl Iterator<Item = &'static str> + '_>
    where
        Class: TerminalClass,
    {
        self.expected_tokens()
            .map(|terms| terms.iter().map(TerminalClass::as_str))
    }

    pub fn is_invalid_context(&self) -> bool {
        self.invalid_context
    }
}

impl<ReduceActionError, UserData> ParseErrorBranch<ReduceActionError, UserData> {
    pub(crate) fn no_action(state: usize, userdata: UserData) -> Self {
        ParseErrorBranch::NoAction { state, userdata }
    }

    pub(crate) fn reduce_action(
        state: usize,
        source: ReduceActionError,
        userdata: UserData,
    ) -> Self {
        ParseErrorBranch::ReduceAction {
            state,
            source,
            userdata,
        }
    }

    /// State associated with this branch's failure.
    pub fn state(&self) -> usize {
        match self {
            ParseErrorBranch::NoAction { state, .. } => *state,
            ParseErrorBranch::ReduceAction { state, .. } => *state,
        }
    }

    /// State associated with this branch's failure, returned as an iterator for API symmetry with
    /// `ParseError::states()`.
    pub fn states(&self) -> impl Iterator<Item = usize> + '_ {
        core::iter::once(self.state())
    }

    /// Reduce-action error for this branch, if this branch failed semantically.
    pub fn reduce_action_error(&self) -> Option<&ReduceActionError> {
        match self {
            ParseErrorBranch::NoAction { .. } => None,
            ParseErrorBranch::ReduceAction { source, .. } => Some(source),
        }
    }

    /// User data owned by this branch when it failed.
    pub fn userdata(&self) -> &UserData {
        match self {
            ParseErrorBranch::NoAction { userdata, .. } => userdata,
            ParseErrorBranch::ReduceAction { userdata, .. } => userdata,
        }
    }

    /// Consume this branch error and return its user data.
    pub fn into_userdata(self) -> UserData {
        match self {
            ParseErrorBranch::NoAction { userdata, .. } => userdata,
            ParseErrorBranch::ReduceAction { userdata, .. } => userdata,
        }
    }
}

impl<T, L, E, U, C, A: Allocator> Failure<ParseError<T, L, E, U, C, A>> {
    /// Classify a generated parse error without unpacking its diagnostic.
    pub fn kind(&self) -> ErrorKind {
        self.as_syntax()
            .map_or(ErrorKind::Allocation, ParseError::kind)
    }

    /// Zero-based logical token index, including EOF. A consumed context
    /// or allocation failure has no failing input position.
    pub fn input_index(&self) -> Option<usize> {
        self.diagnostic().map(|error| error.input_index)
    }

    /// Location of the lookahead, if there is a failing input position.
    pub fn location(&self) -> Option<&L> {
        self.diagnostic().map(ParseError::location)
    }

    /// Lookahead (including EOF), if there is a failing input position.
    pub fn term(&self) -> Option<&TerminalSymbol<T>> {
        self.diagnostic().map(ParseError::term)
    }

    /// Borrow all action errors at this position in stored branch order.
    /// Duplicates are preserved. Allocation failures have no branch errors.
    pub fn action_errors(&self) -> impl Iterator<Item = &E> {
        self.as_syntax()
            .into_iter()
            .flat_map(ParseError::action_errors)
    }

    fn diagnostic(&self) -> Option<&ParseError<T, L, E, U, C, A>> {
        self.as_syntax().filter(|error| !error.invalid_context)
    }
}
