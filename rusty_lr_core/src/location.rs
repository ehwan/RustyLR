/// A source span for a token or a sequence of symbols.
///
/// A production consuming no symbols of the input has a location of
/// its own (see [`empty_after`](Self::empty_after)). Such children do not
/// extend a parent's span. A shifted token always participates, even if
/// its span has zero width. A recovery `error` symbol covers only the
/// discarded input. An insertion has its own position and contributes
/// no extent until it absorbs a token.
///
/// The parser forwards a single child's location unchanged. It may regroup
/// adjacent spans, omit unneeded locations and reuse earlier results. Both
/// operations and `Clone` must preserve the meaning of a span independently
/// of call counts, grouping and evaluation order.
///
/// For example, the span of `A: x y z;` can be computed as either
/// `x.join(&y).join(&z)` or `x.join(&y.join(&z))`. These must be
/// interchangeable wherever a location is observed, including in actions.
/// A history of parser reductions does not satisfy this requirement.
pub trait Location: Clone {
    /// True only for a zero-sized no-op (such as [`DefaultLocation`]) whose
    /// operations always yield the same unit value without reading their inputs.
    const IS_NOOP: bool = false;

    /// Join two adjacent symbols in source order, with `self` on the left.
    /// This operation must be associative, but need not be commutative.
    /// The built-in range uses the first start and the last end, including
    /// any gap between tokens. The end of the joined span must agree
    /// with the end of `other` when computing [`Self::empty_after`].
    fn join(&self, other: &Self) -> Self;

    /// Locate an empty production, the start of input or an inferred EOF.
    /// Return the zero-width span just after `previous`, or at the start
    /// of input for `None`. Only the end position matters. In particular,
    /// repeating this operation at the same position must give the same
    /// location, including after the parser's empty virtual start symbol.
    fn empty_after(previous: Option<&Self>) -> Self;
}

/// The top of a parser stack is the rightmost child. Fold from the right
/// so even a reduction across shared stack nodes needs no temporary buffer.
#[inline]
pub(crate) fn joined<'a, L: Location + 'a>(mut stack: impl Iterator<Item = &'a L>) -> Option<L> {
    let last = stack.next()?;
    let Some(left) = stack.next() else {
        return Some(last.clone());
    };
    Some(stack.fold(left.join(last), |span, child| child.join(&span)))
}

/// Combine a nonempty RHS and replace its empty-child markers with the
/// parent's marker, if any. The action can still read every child span.
/// The common case (no empty children) needs no per-child marker checks.
#[inline]
pub(crate) fn reduced<L: Location, A: alloc::alloc::Allocator>(
    locations: &[L],
    empty: &mut alloc::vec::Vec<usize, A>,
    len: usize,
) -> L {
    let base = locations.len() - len;
    let children = &locations[base..];
    if empty.last().is_none_or(|&i| i < base) {
        return joined(children.iter().rev()).unwrap();
    }
    let first = empty.partition_point(|&i| i < base);
    if empty.len() - first == len {
        // All children are at the same insertion point.
        empty.truncate(first + 1);
        return children[0].clone();
    }
    let mut skip = empty[first..].iter().rev().peekable();
    let span = joined(
        children
            .iter()
            .enumerate()
            .rev()
            .filter_map(|(i, child)| skip.next_if_eq(&&(base + i)).is_none().then_some(child)),
    )
    .unwrap();
    empty.truncate(first);
    span
}

/// Default location type that does nothing.
#[derive(Clone, Default, Debug, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub struct DefaultLocation;
impl Location for DefaultLocation {
    const IS_NOOP: bool = true;

    fn join(&self, _: &Self) -> Self {
        Self
    }

    fn empty_after(_: Option<&Self>) -> Self {
        Self
    }
}

impl<T: Clone + Default> Location for core::ops::Range<T> {
    fn join(&self, other: &Self) -> Self {
        self.start.clone()..other.end.clone()
    }

    fn empty_after(previous: Option<&Self>) -> Self {
        let end = previous.map_or_else(T::default, |span| span.end.clone());
        end.clone()..end
    }
}
