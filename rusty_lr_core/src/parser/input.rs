//! Input dispatch for default-location batches.

use alloc::string::String;
use alloc::vec::Vec;

/// Input accepted by [`parse`](super::nondeterministic::Context::parse),
/// [`parse_all`](super::nondeterministic::Context::parse_all) and
/// [`feed_many`](super::nondeterministic::Context::feed_many).
///
/// The compiler infers `Kind`. Generic callers can keep using
/// `impl IntoIterator<Item = T>`. The separate kinds let borrowed byte slices,
/// borrowed byte vectors with any allocator, and UTF-8 strings coexist with
/// the blanket iterator implementation.
pub trait FeedInput<T, Kind> {
    #[doc(hidden)]
    type Tokens: Iterator<Item = T>;
    #[doc(hidden)]
    fn into_tokens(self) -> Self::Tokens;
    #[doc(hidden)]
    const CONTIGUOUS: bool = false;
    #[doc(hidden)]
    fn skip_run(tokens: &mut Self::Tokens, ranges: &[(u8, u8)]) -> usize {
        Self::take_run(tokens, ranges, None).1
    }
    #[doc(hidden)]
    fn skip_prefix(_tokens: &mut Self::Tokens, _pattern: Prefix) -> usize {
        0
    }

    /// Return the matched bytes and number of logical tokens consumed.
    /// A separator requires a complete (separator, element) pair.
    #[doc(hidden)]
    fn take_run<'run>(
        _tokens: &'run mut Self::Tokens,
        _ranges: &[(u8, u8)],
        _sep: Option<u8>,
    ) -> (&'run [u8], usize) {
        (&[], 0)
    }
}

#[doc(hidden)]
pub enum IterInput {}
#[doc(hidden)]
pub enum ByteInput {}
#[doc(hidden)]
pub enum TextInput {}

impl<T, I: IntoIterator<Item = T>> FeedInput<T, IterInput> for I {
    type Tokens = I::IntoIter;
    #[inline]
    fn into_tokens(self) -> Self::Tokens {
        self.into_iter()
    }
}

#[doc(hidden)]
pub struct Bytes<'a>(&'a [u8]);

impl Iterator for Bytes<'_> {
    type Item = u8;
    #[inline]
    fn next(&mut self) -> Option<u8> {
        let (&first, rest) = self.0.split_first()?;
        self.0 = rest;
        Some(first)
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.0.len(), Some(self.0.len()))
    }
}

// Limit these implementations to concrete sources. A user's borrowed
// collection may already implement both IntoIterator and AsRef.
trait ByteSource: AsRef<[u8]> {}
impl ByteSource for [u8] {}
impl<const N: usize> ByteSource for [u8; N] {}
impl<A: alloc::alloc::Allocator> ByteSource for Vec<u8, A> {}
impl ByteSource for str {}
impl ByteSource for String {}

trait TextSource: AsRef<str> {}
impl TextSource for str {}
impl TextSource for String {}

impl<'a, B: ByteSource + ?Sized> FeedInput<u8, ByteInput> for &'a B {
    type Tokens = Bytes<'a>;
    const CONTIGUOUS: bool = true;

    #[inline]
    fn into_tokens(self) -> Self::Tokens {
        Bytes(self.as_ref())
    }

    #[inline(always)]
    fn skip_prefix(tokens: &mut Self::Tokens, pattern: Prefix) -> usize {
        let n = pattern.matched(tokens.0);
        tokens.0 = &tokens.0[n..];
        n
    }

    #[inline(always)]
    fn take_run<'run>(
        tokens: &'run mut Self::Tokens,
        ranges: &[(u8, u8)],
        sep: Option<u8>,
    ) -> (&'run [u8], usize) {
        let n = scan_input(tokens.0, ranges, sep);
        let (run, tail) = tokens.0.split_at(n);
        tokens.0 = tail;
        (run, n)
    }
}

impl<'a, S: TextSource + ?Sized> FeedInput<char, TextInput> for &'a S {
    type Tokens = core::str::Chars<'a>;
    const CONTIGUOUS: bool = true;

    #[inline]
    fn into_tokens(self) -> Self::Tokens {
        self.as_ref().chars()
    }

    #[inline(always)]
    fn skip_prefix(tokens: &mut Self::Tokens, pattern: Prefix) -> usize {
        let text = tokens.as_str();
        let n = pattern.matched(text.as_bytes());
        *tokens = text[n..].chars();
        n
    }

    #[inline(always)]
    fn take_run<'run>(
        tokens: &'run mut Self::Tokens,
        ranges: &[(u8, u8)],
        sep: Option<u8>,
    ) -> (&'run [u8], usize) {
        // Non-ASCII is either excluded or accepted in full. A first
        // mismatch cannot be inside a UTF-8 scalar.
        let text = tokens.as_str();
        let (n, count) = if matches!(ranges.last(), Some((_, 255))) && sep.is_none() {
            text_prefix(text, ranges)
        } else {
            let n = scan_input(text.as_bytes(), ranges, sep);
            (n, n)
        };
        let (run, tail) = text.split_at(n);
        *tokens = tail.chars();
        (run.as_bytes(), count)
    }
}

/// Match only complete, verified shifts. Text parsers emit ASCII patterns
/// here, so consumed bytes and logical tokens always agree.
#[doc(hidden)]
pub enum Prefix {
    Literal(&'static [u8]),
    Before(&'static [(u8, u8)], &'static [u64; 4]),
}

impl Prefix {
    #[inline(always)]
    fn matched(self, bytes: &[u8]) -> usize {
        match self {
            Self::Literal(literal) => {
                if bytes.starts_with(literal) {
                    literal.len()
                } else {
                    0
                }
            }
            Self::Before(ranges, stops) => {
                let n = prefix(bytes, ranges);
                // At a chunk boundary or on malformed input the ordinary
                // driver must retain every intermediate state for inspection.
                match bytes.get(n) {
                    Some(&b) if stops[(b >> 6) as usize] & (1u64 << (b & 63)) != 0 => n,
                    _ => 0,
                }
            }
        }
    }
}

/// Classified input used by the generated deterministic batch loop.
#[doc(hidden)]
pub trait BatchInput: Iterator {
    #[inline(always)]
    fn skip_prefix(&mut self, _pattern: Prefix) -> usize {
        0
    }

    #[inline(always)]
    fn skip_run(&mut self, ranges: &[(u8, u8)]) -> usize {
        self.take_run(ranges, None).1
    }
    #[inline(always)]
    fn take_run(&mut self, _ranges: &[(u8, u8)], _sep: Option<u8>) -> (&[u8], usize) {
        (&[], 0)
    }
}

impl<T> BatchInput for core::iter::Once<T> {}
impl<I, F> BatchInput for core::iter::Map<I, F> where Self: Iterator {}

#[cfg(not(feature = "tree"))]
pub(super) struct Classified<I, F, S, P> {
    pub iter: I,
    pub classify: F,
    pub skip: S,
    pub probe: P,
}

#[cfg(not(feature = "tree"))]
impl<I: Iterator, F: FnMut(I::Item) -> T, S, P, T> Iterator for Classified<I, F, S, P> {
    type Item = T;
    #[inline]
    fn next(&mut self) -> Option<T> {
        self.iter.next().map(&mut self.classify)
    }
    fn size_hint(&self) -> (usize, Option<usize>) {
        self.iter.size_hint()
    }
}

#[cfg(not(feature = "tree"))]
impl<
    I,
    F,
    P: Fn(&mut I, Prefix) -> usize,
    S: for<'a> Fn(&'a mut I, &[(u8, u8)], Option<u8>) -> (&'a [u8], usize),
> BatchInput for Classified<I, F, S, P>
where
    Self: Iterator,
{
    #[inline(always)]
    fn skip_prefix(&mut self, pattern: Prefix) -> usize {
        (self.probe)(&mut self.iter, pattern)
    }

    #[inline(always)]
    fn take_run(&mut self, ranges: &[(u8, u8)], sep: Option<u8>) -> (&[u8], usize) {
        (self.skip)(&mut self.iter, ranges, sep)
    }
}

#[inline(always)]
fn scan_input(bytes: &[u8], ranges: &[(u8, u8)], sep: Option<u8>) -> usize {
    // Never consume a trailing separator. The normal parser must see it
    // when reporting an error or continuing across a chunk boundary.
    if let Some(sep) = sep {
        if let &[range] = ranges {
            return scan(bytes, [range], Some(sep));
        }
        let mut n = 0;
        while let [s, d, ..] = &bytes[n..] {
            if *s != sep || !ranges.iter().any(|&(lo, hi)| (lo..=hi).contains(d)) {
                break;
            }
            n += 2;
        }
        n
    } else {
        prefix(bytes, ranges)
    }
}

// Accept complete scalars in the short prefix. Many delimiters follow
// just a few characters, even in a large input buffer.
#[inline(always)]
fn text_prefix(text: &str, ranges: &[(u8, u8)]) -> (usize, usize) {
    let mut i = 0;
    let bytes = text.as_bytes();
    const SHORT: usize = 8;
    for count in 0..SHORT {
        let Some(&b) = bytes.get(i) else {
            return (i, count);
        };
        if b < 128 {
            if !ranges.iter().any(|&(lo, hi)| (lo..=hi).contains(&b)) {
                return (i, count);
            }
            i += 1;
        } else {
            // i is on a boundary in a valid str. Skip the entire scalar,
            // without decoding its value or counting its continuation bytes.
            i += 2 + (b >= 0xe0) as usize + (b >= 0xf0) as usize;
        }
    }
    let n = prefix(&bytes[i..], ranges);
    (i + n, SHORT + text[i..i + n].chars().count())
}

// One dispatch per run. Keep the range count constant inside the vector loop.
#[inline(always)]
fn prefix(bytes: &[u8], ranges: &[(u8, u8)]) -> usize {
    match ranges {
        &[a] => scan(bytes, [a], None),
        &[a, b] => scan(bytes, [a, b], None),
        &[a, b, c] => scan(bytes, [a, b, c], None),
        &[a, b, c, d] => scan(bytes, [a, b, c, d], None),
        _ => 0,
    }
}

#[inline(always)]
fn scan<const N: usize>(bytes: &[u8], ranges: [(u8, u8); N], sep: Option<u8>) -> usize {
    let step = if sep.is_some() { 2 } else { 1 };
    let matches = |i: usize| {
        let mut i = i;
        if let Some(sep) = sep {
            if bytes.get(i) != Some(&sep) {
                return false;
            }
            i += 1;
        }
        i < bytes.len() && ranges.iter().any(|&(lo, hi)| (lo..=hi).contains(&bytes[i]))
    };
    let mut i = 0;
    #[cfg(target_arch = "x86_64")]
    {
        use core::arch::x86_64::*;
        // Most separators are short. Finish them before setting up a
        // vector comparison or introducing a dependency on its mask.
        while i < 6 {
            if !matches(i) {
                return i;
            }
            i += step;
        }
        while bytes.len() - i >= 16 {
            // SAFETY: SSE2 is baseline on x86-64. The unaligned load is
            // wholly inside this slice, including on the last iteration.
            let mask = unsafe {
                let x = _mm_loadu_si128(bytes.as_ptr().add(i).cast());
                let mut matches = _mm_setzero_si128();
                for (lo, hi) in ranges {
                    // Translate [lo, hi] to [0, hi-lo] modulo 256.
                    let d = _mm_sub_epi8(x, _mm_set1_epi8(lo as i8));
                    let max = _mm_set1_epi8((hi - lo) as i8);
                    let inside = _mm_cmpeq_epi8(_mm_min_epu8(d, max), d);
                    matches = _mm_or_si128(matches, inside);
                }
                let mask = _mm_movemask_epi8(matches) as u32;
                // Pair scans enter each block at a separator. Even
                // lanes test the separator and odd lanes the element.
                if let Some(sep) = sep {
                    let delimiters =
                        _mm_movemask_epi8(_mm_cmpeq_epi8(x, _mm_set1_epi8(sep as i8))) as u32;
                    (delimiters & 0x5555) | (mask & 0xaaaa)
                } else {
                    mask
                }
            };
            if mask != 0xffff {
                // Round down to a complete pair on an element miss.
                return i + (mask.trailing_ones() as usize & !(step - 1));
            }
            i += 16;
        }
    }
    while matches(i) {
        i += step;
    }
    i
}

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::format;

    #[test]
    fn vector_prefix_matches_scalar_across_boundaries() {
        for ranges in [
            &[(128, 255)][..],
            &[(0, 0), (2, 200)],
            &[(9, 10), (13, 13), (32, 32)],
            &[(48, 57), (65, 90), (95, 95), (97, 122)],
        ] {
            for n in 0..=65 {
                let mut bytes: Vec<_> = ranges.iter().cycle().take(n).map(|r| r.0).collect();
                bytes.extend([ranges[0].0; 33]);
                for byte in 0..=255 {
                    bytes[n] = byte;
                    let expected = if ranges.iter().any(|&(lo, hi)| (lo..=hi).contains(&byte)) {
                        bytes.len()
                    } else {
                        n
                    };
                    assert_eq!(prefix(&bytes, ranges), expected);
                }
                assert_eq!(prefix(&bytes[..n], ranges), n);
            }
        }
    }

    #[test]
    fn separated_runs_consume_only_complete_pairs() {
        for (sep, lo, hi) in [(b',', b'0', b'9'), (255, 128, 255), (0, 0, 0)] {
            let ranges = &[(lo, hi)];
            for cut in 0..=65 {
                let mut bytes = [sep, lo].repeat(48);
                assert_eq!(scan_input(&bytes[..cut], ranges, Some(sep)), cut & !1);
                for byte in 0..=255 {
                    bytes[cut] = byte;
                    let valid = if cut % 2 == 0 {
                        byte == sep
                    } else {
                        (lo..=hi).contains(&byte)
                    };
                    let end = if valid { bytes.len() } else { cut & !1 };
                    assert_eq!(scan_input(&bytes, ranges, Some(sep)), end);
                }
            }
        }
    }

    #[test]
    fn utf8_boundaries() {
        for n in 0..=128 {
            let s = "a\0한é🦀\u{10ffff}"
                .chars()
                .cycle()
                .take(n)
                .collect::<String>();
            for stop in ['"', '\\'] {
                let input = format!("{s}{stop}나");
                let mut chars = input.chars();
                let (run, count) = <&str as FeedInput<char, TextInput>>::take_run(
                    &mut chars,
                    &[(0, 33), (35, 91), (93, 255)],
                    None,
                );
                assert_eq!((run, count), (s.as_bytes(), n));
                assert_eq!(chars.next(), Some(stop));
                let mut chars = input.chars();
                let (run, count) = <&str as FeedInput<char, TextInput>>::take_run(
                    &mut chars,
                    &[(0, 33), (35, 91), (93, 127)],
                    None,
                );
                assert_eq!(count, n.min(2));
                assert_eq!(run, &s.as_bytes()[..n.min(2)]);
                assert_eq!(chars.as_str(), &input[count..]);
            }
        }
    }
}
