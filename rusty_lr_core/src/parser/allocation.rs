//! Allocation failures and support for copying semantic values during backtracking.
//!
//! A generated context uses one allocator for its stacks, checkpoints, input
//! replay, temporary storage and diagnostics. The same handle backs generated
//! lists and boxes. See [`AllocationError`] for the recovery contract and
//! [`TryBranchClone`] for user-defined values.
use alloc::alloc::{Allocator, Layout};
use alloc::boxed::Box;
use alloc::vec::Vec;
use core::fmt;

/// A parser allocation failed or a requested collection capacity was too large.
///
/// This error is possible even with the default [`Global`](alloc::alloc::Global)
/// allocator. A fallible request can be refused, and a requested capacity
/// can exceed the limits of the collection even when memory is available.
/// The error carries no heap data. RustyLR can therefore report it even if
/// building a syntax diagnostic failed. There is no associated token index.
///
/// # Where this error appears
///
/// * Context constructors and `reset` use the
///   [standard allocation error handler](alloc::alloc::handle_alloc_error)
///   and panic on capacity overflow. Their `try_` variants report either
///   failure as this error. If `try_reset` fails, retry with fresh user data.
/// * Queries, `debug_check`, `to_tree_list` and `discard_branch` panic on
///   allocation failure. Their `try_` variants and `try_clone` return this error.
///   A failed query or snapshot leaves the original search usable. A failed
///   `try_discard_branch` stops the search and requires a reset.
/// * `parse`, `feed` and `accept` return [`Failure::Allocation`]. This stops
///   the entire search, including unexplored branches. Grammar recovery with
///   `error` does not handle an allocation failure. Call
///   [`reset`](crate::parser::nondeterministic::Context::reset) successfully
///   before reusing the context. A failed reset also requires another reset.
/// * `parse_all` and `accept_all` can fail before returning an iterator.
///   If a later allocation fails, the iterator yields `Err(AllocationError)`
///   once and then ends. Earlier results and a separately reset context
///   remain valid.
///
/// # Scope
///
/// This covers fallible requests by the parser, including the generated
/// storage for repetitions and automatic boxes. A process abort, panic in
/// an allocator or termination by the operating system cannot be translated
/// into this error. User actions, input iterators and ordinary `Clone`
/// implementations control their own allocations. Returning `Err` from a
/// reduce action rejects its branch, even if the action's own error type
/// happens to be `AllocationError`. Earlier side effects are preserved.
///
/// ```
/// use rusty_lr_core::parser::{AllocationError, Failure};
///
/// fn classify<E>(error: Failure<E>) -> Result<E, AllocationError> {
///     match error {
///         Failure::Syntax(diagnostic) => Ok(diagnostic),
///         Failure::Allocation(cause) => Err(cause),
///     }
/// }
///
/// assert_eq!(classify::<()>(Failure::Allocation(AllocationError)), Err(AllocationError));
/// ```
#[derive(Clone, Copy, Debug, Eq, PartialEq)]
pub struct AllocationError;

impl fmt::Display for AllocationError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("parser allocation failed")
    }
}
impl core::error::Error for AllocationError {}

impl From<alloc::collections::TryReserveError> for AllocationError {
    #[cold]
    fn from(_: alloc::collections::TryReserveError) -> Self {
        Self
    }
}

/// The common parse failure type for `Global` and explicit allocators.
///
/// The generated `ParseError<A>` alias supplies the grammar's own
/// `SyntaxError<A>` as `E`. Match both variants even when `A` is `Global`.
/// Fallible `try_` methods return [`AllocationError`] directly. Its `From`
/// conversion lets `?` propagate it from functions returning `ParseError<A>`.
/// See [`AllocationError`] for when the context needs a reset.
///
/// For a generated error, [`Self::kind`] classifies the failure and
/// [`Self::action_errors`] borrows every rejection at that position.
/// Use [`Self::as_syntax`] to inspect individual branches, including their
/// user data. For a CLI, [`Report`](crate::parser::Report) formats action
/// messages even when Rust calls `Debug` on the error returned by `main`.
#[derive(Clone, Debug)]
pub enum Failure<E> {
    /// The search failed to produce a result. The diagnostic can include
    /// syntax errors and rejections from reduce actions on different branches.
    Syntax(E),
    /// Parsing stopped because a reservation failed, possibly while
    /// constructing syntax diagnostics. See [`AllocationError`] for recovery.
    Allocation(AllocationError),
}
impl<E> From<AllocationError> for Failure<E> {
    #[cold]
    fn from(e: AllocationError) -> Self {
        Self::Allocation(e)
    }
}
impl<E> From<alloc::collections::TryReserveError> for Failure<E> {
    #[cold]
    fn from(_: alloc::collections::TryReserveError) -> Self {
        Self::Allocation(AllocationError)
    }
}
impl<E: fmt::Display> fmt::Display for Failure<E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Syntax(e) => e.fmt(f),
            Self::Allocation(e) => e.fmt(f),
        }
    }
}
impl<E: fmt::Debug + fmt::Display> core::error::Error for Failure<E> {}

/// A parser operation whose only reported failure is an [`AllocationError`].
pub type AllocResult<T> = Result<T, AllocationError>;

/// Append an item, requesting memory only when the vector is full.
///
/// # Errors
///
/// Returns [`AllocationError`] if growth fails. The input item is dropped
/// and the vector retains its existing contents.
#[inline(always)]
pub fn try_push<T, A: Allocator>(items: &mut Vec<T, A>, item: T) -> AllocResult<()> {
    let len = items.len();
    if len == items.capacity() {
        grow(items)?;
    }
    // SAFETY: if the spare slot was missing, a successful growth has
    // just provided it. No code can observe the uninitialized slot.
    unsafe {
        items.as_mut_ptr().add(len).write(item);
        items.set_len(len + 1);
    }
    Ok(())
}
#[cold]
#[inline(never)]
fn grow<T, A: Allocator>(items: &mut Vec<T, A>) -> AllocResult<()> {
    items.try_reserve(1)?;
    Ok(())
}

/// Allocate a box with the supplied allocator. Zero-sized values need no allocation.
///
/// # Errors
///
/// If the request is refused, drops `x` and returns [`AllocationError`].
#[inline]
pub fn try_box_in<T, A: Allocator>(x: T, a: A) -> AllocResult<Box<T, A>> {
    let layout = Layout::new::<T>();
    if layout.size() == 0 {
        return Ok(Box::new_in(x, a));
    }
    let ptr = a.allocate(layout).map_err(|_| AllocationError)?.cast::<T>();
    // SAFETY: the pointer is unique, properly aligned and large enough
    // for T. No user code runs between initialization and transfer.
    unsafe {
        ptr.as_ptr().write(x);
        Ok(Box::from_raw_in(ptr.as_ptr(), a))
    }
}
pub(crate) trait CheckedVec<T> {
    fn push_checked(&mut self, value: T) -> AllocResult<()>;
}
impl<T, A: Allocator> CheckedVec<T> for Vec<T, A> {
    #[inline(always)]
    fn push_checked(&mut self, value: T) -> AllocResult<()> {
        try_push(self, value)
    }
}

#[doc(hidden)]
pub trait PushValue<T> {
    fn push_value(&mut self, x: T) -> AllocResult<()>;
}
impl<T, A: Allocator> PushValue<T> for Vec<T, A> {
    #[inline(always)]
    fn push_value(&mut self, x: T) -> AllocResult<()> {
        try_push(self, x)
    }
}
impl<T, const N: usize> PushValue<T> for arrayvec::ArrayVec<T, N> {
    #[inline(always)]
    fn push_value(&mut self, x: T) -> AllocResult<()> {
        // Only used when a grammar analysis proves a static upper bound.
        self.push(x);
        Ok(())
    }
}

impl<E> Failure<E> {
    #[doc(hidden)]
    #[inline(always)]
    pub fn at(self, base: usize) -> Failure<(usize, E)> {
        match self {
            Self::Syntax(e) => Failure::Syntax((base, e)),
            Self::Allocation(e) => Failure::Allocation(e),
        }
    }
}

pub(crate) trait Separate<T, E> {
    fn separate(self) -> AllocResult<Result<T, E>>;
}
impl<T, E> Separate<T, E> for Result<T, Failure<E>> {
    #[inline(always)]
    fn separate(self) -> AllocResult<Result<T, E>> {
        match self {
            Ok(v) => Ok(Ok(v)),
            Err(Failure::Syntax(e)) => Ok(Err(e)),
            Err(Failure::Allocation(e)) => Err(e),
        }
    }
}
/// Fallible copying for a user-defined semantic value shared by parse branches.
///
/// Generated parsers use this hook when they need a separate copy of a
/// semantic value during backtracking or a [snapshot](super::nondeterministic::Context::try_clone).
/// The type must still implement [`Clone`]. Ordinary calls to `clone` and
/// copies of user data or input tokens do not use this hook.
///
/// ```
/// use std::alloc::Allocator;
/// use rusty_lr_core::parser::{AllocationError, allocation::TryBranchClone};
///
/// #[derive(Clone)]
/// struct Names<A: Allocator>(Vec<u32, A>);
///
/// impl<A: Allocator + Copy> TryBranchClone for Names<A> {
///     fn try_branch_clone(&self) -> Result<Self, AllocationError> {
///         let mut ids = Vec::new_in(*self.0.allocator());
///         ids.try_reserve_exact(self.0.len())?;
///         ids.extend_from_slice(&self.0);
///         Ok(Self(ids))
///     }
/// }
/// ```
pub trait TryBranchClone: Sized {
    /// Return an independent copy with the same semantics as [`Clone::clone`].
    ///
    /// # Errors
    ///
    /// Return [`AllocationError`] if a reservation fails. A failed snapshot
    /// leaves the source usable. Failure during parsing stops the search.
    fn try_branch_clone(&self) -> AllocResult<Self>;
}

#[doc(hidden)]
pub struct Leaf<'a, T>(pub &'a T);
impl<T: TryBranchClone> Leaf<'_, T> {
    #[inline]
    pub fn copy_value(&self) -> AllocResult<T> {
        self.0.try_branch_clone()
    }
}

#[doc(hidden)]
pub trait Ordinary<T> {
    fn copy_value(&self) -> AllocResult<T>;
}
impl<T: Clone> Ordinary<T> for Leaf<'_, T> {
    #[inline]
    fn copy_value(&self) -> AllocResult<T> {
        Ok(self.0.clone())
    }
}

// Emitting a parser must not require all its semantic types to implement
// Clone. Context operations that fork a branch require Data: Clone.
impl<T> Ordinary<T> for &Leaf<'_, T> {
    fn copy_value(&self) -> AllocResult<T> {
        unreachable!("uncloneable semantic value")
    }
}

#[doc(hidden)]
pub fn copy_list<T, A: Allocator + Copy>(
    items: &Vec<T, A>,
    mut copy: impl FnMut(&T) -> AllocResult<T>,
) -> AllocResult<Vec<T, A>> {
    let mut out = Vec::new_in(*items.allocator());
    out.try_reserve_exact(items.len())?;
    for x in items {
        out.push(copy(x)?);
    }
    Ok(out)
}
#[doc(hidden)]
pub fn copy_box<T, A: Allocator + Copy>(
    v: &Box<T, A>,
    copy: impl FnOnce(&T) -> AllocResult<T>,
) -> AllocResult<Box<T, A>> {
    try_box_in(copy(v)?, *Box::allocator(v))
}

impl<E> Failure<E> {
    /// Return the syntax diagnostics when available.
    pub fn into_syntax(self) -> Option<E> {
        match self {
            Self::Syntax(e) => Some(e),
            Self::Allocation(_) => None,
        }
    }
    /// Borrow the syntax diagnostics when available.
    pub fn as_syntax(&self) -> Option<&E> {
        match self {
            Self::Syntax(e) => Some(e),
            Self::Allocation(_) => None,
        }
    }
}

/// The first item always needs storage unless it is zero-sized.
#[doc(hidden)]
#[inline(always)]
pub fn start_list<T, A: Allocator>(first: T, a: A) -> AllocResult<Vec<T, A>> {
    let n = match core::mem::size_of::<T>() {
        0 => {
            let mut v = Vec::new_in(a);
            v.push(first);
            return Ok(v);
        }
        1 => 8,
        2..=1024 => 4,
        _ => 1,
    };
    let layout = Layout::array::<T>(n).map_err(|_| AllocationError)?;
    let ptr = a.allocate(layout).map_err(|_| AllocationError)?.cast::<T>();
    // SAFETY: the allocator provided a nonzero array layout with room for n
    // elements. Transfer its ownership with the same allocator and
    // layout before initializing the first slot using a normal push.
    let mut v = unsafe { Vec::from_raw_parts_in(ptr.as_ptr(), 0, n, a) };
    v.push(first);
    Ok(v)
}
