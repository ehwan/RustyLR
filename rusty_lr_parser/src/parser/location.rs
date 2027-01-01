use std::hash::Hash;

use proc_macro2::Span;

/// `SpanManager` is used to map a byte range `(start, end]` back to `proc_macro2::Span`.
/// Since it is generally impossible to directly instantiate a `Span` from an arbitrary byte range,
/// `SpanManager` constructs a mapping from `byte_range()` to `Span` for all token spans
/// collected during the parsing phase (`feed_recursive`). Using this map, it provides
/// a method to retrieve all `Span`s that are fully contained within a given range `(start, end]`.
#[derive(Clone, Default, Debug)]
pub struct SpanManager {
    pub spans: Vec<Span>,
}

impl SpanManager {
    pub fn new() -> Self {
        Self { spans: Vec::new() }
    }

    pub fn add_span(&mut self, span: Span) -> usize {
        let i = self.spans.len();
        self.spans.push(span);
        i
    }

    pub fn get_spans_in_location(&self, location: &Location) -> Vec<Span> {
        match location {
            // An action can introduce a new span during substitution after the
            // diagnostic caller has taken its snapshot. Keep the error visible.
            &Location::Range(start, end) => self
                .spans
                .get(start..end)
                .map(<[Span]>::to_vec)
                .unwrap_or_else(|| vec![Span::call_site()]),
            Location::CallSite => vec![Span::call_site()], // TODO: handle CallSite case
        }
    }
    pub fn get_span_in_location(&self, location: &Location) -> Span {
        self.get_spans_in_location(location)
            .first()
            .copied()
            .unwrap_or_else(Span::call_site)
    }
    pub fn get_byterange(&self, location: &Location) -> Option<std::ops::Range<usize>> {
        match location {
            &Location::Range(start, end) => {
                if start > end {
                    return None;
                }
                if start == end {
                    if start == 0 {
                        return None;
                    }
                    // zero-length span: point to position after the most recent token
                    let prev_span = self.spans.get(start - 1)?;
                    let pos = prev_span.byte_range().end;
                    return Some(pos..pos);
                }
                let start_span = self.spans.get(start)?;
                let end_span = self.spans.get(end - 1)?;
                Some((start_span.byte_range().start)..(end_span.byte_range().end))
            }
            Location::CallSite => {
                let span = Span::call_site();
                Some(span.byte_range().start..span.byte_range().end)
            }
        }
    }
}

/// type for %location for each token
/// stores index range `[start, end)` in the `SpanManager::spans` vector, where `start` is the index of the first token in the span and `end` is the index of the last token + 1.
#[derive(Clone, Debug, Copy, PartialEq, Eq, Hash)]
pub enum Location {
    /// index range `[start, end)` of the token span.
    /// zero-length spans are represented with equal values `(pos, pos)`.
    Range(usize, usize),

    CallSite,
}

impl From<std::ops::Range<usize>> for Location {
    fn from(value: std::ops::Range<usize>) -> Self {
        // Even 0..0 denotes an input position. CallSite is reserved for
        // locations that do not come from the token stream.
        Self::Range(value.start, value.end)
    }
}

impl Default for Location {
    fn default() -> Self {
        Location::CallSite
    }
}
impl Location {
    pub fn merge(&self, other: &Location) -> Location {
        match (self, other) {
            (&Location::Range(s1, e1), &Location::Range(s2, e2)) => {
                let start = s1.min(s2);
                let end = e1.max(e2);
                Location::Range(start, end)
            }
            _ => Location::CallSite, // TODO: handle merging with Generated
        }
    }
}
impl rusty_lr_core::Location for Location {
    fn join(&self, other: &Self) -> Self {
        let start = match self {
            Self::Range(start, _) => *start,
            Self::CallSite => 0,
        };
        let end = match other {
            Self::Range(_, end) => *end,
            Self::CallSite => 0,
        };
        Self::Range(start, end)
    }

    fn empty_after(previous: Option<&Self>) -> Self {
        match previous {
            Some(&Self::Range(_, end)) => Self::Range(end, end),
            Some(Self::CallSite) | None => Self::Range(0, 0),
        }
    }
}

#[derive(Debug, Clone, Copy, Default)]
pub struct Located<T> {
    pub value: T,
    location: Location,
}

impl<T: std::fmt::Display> std::fmt::Display for Located<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        self.value.fmt(f)
    }
}
impl<T: PartialEq> PartialEq for Located<T> {
    fn eq(&self, other: &Self) -> bool {
        self.value == other.value
    }
}
impl<T: Eq> Eq for Located<T> {}
impl<T: PartialOrd> PartialOrd for Located<T> {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        self.value.partial_cmp(&other.value)
    }
}
impl<T: Ord> Ord for Located<T> {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        self.value.cmp(&other.value)
    }
}
impl<T: Hash> Hash for Located<T> {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.value.hash(state);
    }
}
impl<T> std::ops::Deref for Located<T> {
    type Target = T;
    fn deref(&self) -> &Self::Target {
        &self.value
    }
}
impl<T> std::ops::DerefMut for Located<T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.value
    }
}

impl<T> Located<T> {
    pub fn new(value: T, location: Location) -> Self {
        Self { value, location }
    }
    pub fn location(&self) -> Location {
        self.location
    }
    pub fn value(&self) -> &T {
        &self.value
    }
    pub fn into_value(self) -> T {
        self.value
    }

    pub fn map<U, F: FnOnce(T) -> U>(self, f: F) -> Located<U> {
        Located {
            value: f(self.value),
            location: self.location,
        }
    }
    pub fn map_location<F: FnOnce(Location) -> Location>(self, f: F) -> Located<T> {
        Located {
            value: self.value,
            location: f(self.location),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use proc_macro2::Span;
    use rusty_lr_core::Location as CoreLocation;

    #[test]
    fn location_construction_and_merge() {
        assert!(matches!(Location::default(), Location::CallSite));
        assert!(matches!(
            Location::Range(1, 3).merge(&Location::Range(2, 5)),
            Location::Range(1, 5)
        ));
        assert!(matches!(
            Location::Range(1, 3).merge(&Location::CallSite),
            Location::CallSite
        ));

        assert_eq!(Location::empty_after(None), Location::Range(0, 0));
        assert_eq!(
            Location::empty_after(Some(&Location::CallSite)),
            Location::Range(0, 0)
        );
        assert_eq!(
            Location::empty_after(Some(&Location::Range(2, 4))),
            Location::Range(4, 4)
        );
        assert_eq!(
            Location::Range(1, 3).join(&Location::Range(4, 6)),
            Location::Range(1, 6)
        );
    }

    #[test]
    fn span_manager_lookup() {
        let mut manager = SpanManager::new();
        assert_eq!(manager.add_span(Span::call_site()), 0);
        assert_eq!(manager.add_span(Span::call_site()), 1);

        let loc = Location::Range(0, 2);
        assert_eq!(manager.get_spans_in_location(&loc).len(), 2);
        assert_eq!(
            manager.spans[0].byte_range(),
            manager.get_span_in_location(&loc).byte_range()
        );
        assert_eq!(manager.get_spans_in_location(&Location::CallSite).len(), 1);
        assert!(manager.get_byterange(&Location::Range(0, 1)).is_some());
    }
}
