use lsp_types::{Position, Range};
use std::ops::Range as ByteRange;
use std::sync::OnceLock;

/// One index per immutable text snapshot. Replace it together with the text on
/// edit. Requests that produce no positions need not build the line table.
#[derive(Default)]
pub(super) struct LineIndex {
    starts: OnceLock<Vec<usize>>,
}

/// A request borrows both fields from the same snapshot. The caller may also
/// use a temporary index for an uncached request.
#[derive(Clone, Copy)]
pub(super) struct Source<'a> {
    pub text: &'a str,
    index: &'a LineIndex,
}

impl LineIndex {
    /// Always pass the same text for the lifetime of this index.
    pub fn source<'a>(&'a self, text: &'a str) -> Source<'a> {
        Source { text, index: self }
    }
}

impl<'a> Source<'a> {
    fn starts(self) -> &'a [usize] {
        self.index.starts.get_or_init(|| {
            // Include the empty line after a final terminator. CRLF contributes
            // a single start, immediately after LF.
            let mut starts = vec![0];
            let bytes = self.text.as_bytes();
            for (i, &b) in bytes.iter().enumerate() {
                if b == b'\n' || (b == b'\r' && bytes.get(i + 1) != Some(&b'\n')) {
                    starts.push(i + 1);
                }
            }
            starts
        })
    }

    pub fn line_number(self, offset: usize) -> usize {
        self.starts().partition_point(|&start| start <= offset) - 1
    }

    /// Byte range of the line contents, excluding the entire terminator.
    pub fn line(self, number: usize) -> Option<ByteRange<usize>> {
        let starts = self.starts();
        let start = *starts.get(number)?;
        let end = match starts.get(number + 1) {
            None => self.text.len(),
            Some(&next) if self.text[start..next].ends_with("\r\n") => next - 2,
            Some(&next) => next - 1,
        };
        Some(start..end)
    }

    /// Round partial UTF-8 characters down. The interior of CRLF and the
    /// position just before CR both denote the end of the same line.
    pub fn position(self, offset: usize) -> Position {
        let number = self.line_number(offset);
        let line = self.line(number).unwrap();
        let end = self.text.floor_char_boundary(offset.min(line.end));
        Position::new(number as u32, utf16_len(&self.text[line.start..end]))
    }

    /// Clamp past-the-end columns to this line, and missing lines to EOF.
    /// A UTF-16 position inside a surrogate pair rounds up to the next scalar
    /// boundary so that the returned offset is always safe for Rust slicing.
    pub fn offset(self, pos: Position) -> usize {
        let Some(line) = self.line(pos.line as usize) else {
            return self.text.len();
        };
        let text = &self.text[line.clone()];
        let prefix = (pos.character as usize).min(text.len());
        if text.as_bytes()[..prefix].is_ascii() {
            return line.start + prefix;
        }
        let mut units = 0;
        for (i, ch) in text.char_indices() {
            if units >= pos.character {
                return line.start + i;
            }
            units += ch.len_utf16() as u32;
        }
        line.end
    }

    pub fn range(self, range: ByteRange<usize>) -> Range {
        Range::new(self.position(range.start), self.position(range.end))
    }
}

pub(super) fn utf16_len(text: &str) -> u32 {
    if text.is_ascii() {
        text.len() as u32
    } else {
        text.encode_utf16().count() as u32
    }
}

/// Preserve the document's first line ending when generating new lines.
pub(super) fn line_ending(text: &str) -> &'static str {
    match text.find(['\r', '\n']) {
        Some(i) if text[i..].starts_with("\r\n") => "\r\n",
        Some(i) if text.as_bytes()[i] == b'\r' => "\r",
        _ => "\n",
    }
}

#[cfg(test)]
pub(super) fn offset_to_position(content: &str, offset: usize) -> Position {
    LineIndex::default().source(content).position(offset)
}

#[cfg(test)]
pub(super) fn position_to_offset(content: &str, pos: Position) -> usize {
    LineIndex::default().source(content).offset(pos)
}

#[cfg(test)]
pub(super) fn range_to_lsp_range(content: &str, range: ByteRange<usize>) -> Range {
    LineIndex::default().source(content).range(range)
}
