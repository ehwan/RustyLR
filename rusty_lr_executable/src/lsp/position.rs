use super::analysis::Analysis;
use super::grammar::{self, SymbolIndex};
use lsp_types::{Position, Range};
use rusty_lr_parser::GrammarArgs;
use std::ops::Range as ByteRange;
use std::sync::{Mutex, OnceLock};

/// A full document revision. Owning the text and index together keeps old
/// diagnostic jobs isolated even if a client reuses a version after reopening.
pub(super) struct Source {
    pub uri: Option<lsp_types::Uri>,
    text: String,
    grammar_sets: bool,
    lines: OnceLock<LineIndex>,
    grammar_start: OnceLock<usize>,
    symbols: OnceLock<SymbolIndex>,
    analysis: OnceLock<Option<Box<Analysis>>>,
    sep_probe: Mutex<Option<(usize, bool)>>,
}

struct LineIndex {
    starts: Vec<usize>,
}

impl LineIndex {
    fn new(text: &str) -> Self {
        // Keep the empty line after a final terminator. CRLF adds one start.
        let mut starts = vec![0];
        for i in 0..text.len() {
            if ends_line(text, i) {
                starts.push(i + 1);
            }
        }
        Self { starts }
    }
}

/// Both the random-access index and the semantic token cursor count a CRLF
/// at its LF. Byte offsets inside multi-byte characters never end a line.
pub(super) fn ends_line(text: &str, i: usize) -> bool {
    let bytes = text.as_bytes();
    bytes[i] == b'\n' || (bytes[i] == b'\r' && bytes.get(i + 1) != Some(&b'\n'))
}

impl Source {
    pub fn new(text: impl Into<String>) -> Self {
        Self {
            uri: None,
            text: text.into(),
            grammar_sets: false,
            lines: OnceLock::new(),
            grammar_start: OnceLock::new(),
            symbols: OnceLock::new(),
            analysis: OnceLock::new(),
            sep_probe: Mutex::new(None),
        }
    }

    pub fn document(uri: lsp_types::Uri, text: String) -> Self {
        Self {
            uri: Some(uri),
            ..Self::new(text)
        }
    }

    pub fn with_grammar_sets(mut self, enabled: bool) -> Self {
        self.grammar_sets = enabled;
        self
    }

    pub fn text(&self) -> &str {
        &self.text
    }

    /// Diagnostics already located the real top-level separator. Only its
    /// byte offset crosses threads, so quick fixes never re-tokenize the file.
    pub fn record_grammar_start(&self, offset: usize) {
        self.grammar_start.get_or_init(|| offset);
    }

    pub fn grammar_start(&self) -> Option<usize> {
        self.grammar_start.get().copied()
    }

    /// Only interactive queries need types. Navigation and diagnostics can
    /// populate the cheaper symbol index without starting a foreground build.
    pub fn analysis(&self) -> Option<&Analysis> {
        self.analysis
            .get_or_init(|| {
                let args = grammar::parse_args(self.text()).ok();
                let symbols = self.record_symbols(args.as_ref());
                Some(Box::new(Analysis::new(
                    args?,
                    self.text(),
                    self.grammar_sets && symbols.valid_args,
                )))
            })
            .as_deref()
    }

    /// A speculative $sep edit is a different grammar. Keep just the most
    /// recent answer, even when parsing the document itself failed.
    pub fn sep_option(&self, offset: usize, probe: impl FnOnce() -> bool) -> bool {
        if let Some((position, result)) = *self.sep_probe.lock().unwrap()
            && position == offset
        {
            return result;
        }
        let result = probe();
        *self.sep_probe.lock().unwrap() = Some((offset, result));
        result
    }

    pub fn symbols(&self) -> &SymbolIndex {
        self.symbols_with(|| grammar::parse_args(self.text()).ok())
    }

    /// Diagnostics can supply their own parse. Navigation and highlighting
    /// must also work before the diagnostic debounce timer expires.
    pub fn symbols_with(&self, parse: impl FnOnce() -> Option<GrammarArgs>) -> &SymbolIndex {
        self.symbols.get_or_init(|| {
            parse()
                .as_ref()
                .map(|args| SymbolIndex::new(args, self.text()))
                .unwrap_or_default()
        })
    }

    pub fn record_symbols(&self, args: Option<&GrammarArgs>) -> &SymbolIndex {
        self.symbols.get_or_init(|| {
            args.map(|args| SymbolIndex::new(args, self.text()))
                .unwrap_or_default()
        })
    }

    // Edits superseded before the first position query need no line table.
    fn starts(&self) -> &[usize] {
        &self.lines.get_or_init(|| LineIndex::new(&self.text)).starts
    }

    #[cfg(test)]
    pub fn is_indexed(&self) -> bool {
        self.lines.get().is_some()
    }

    pub fn line_number(&self, offset: usize) -> usize {
        self.starts().partition_point(|&start| start <= offset) - 1
    }

    /// Byte range of the line contents, excluding the entire terminator.
    pub fn line(&self, number: usize) -> Option<ByteRange<usize>> {
        let starts = self.starts();
        let start = *starts.get(number)?;
        let end = match starts.get(number + 1) {
            None => self.text.len(),
            Some(&next) if self.text[start..next].ends_with("\r\n") => next - 2,
            Some(&next) => next - 1,
        };
        Some(start..end)
    }

    /// Preserve the first line ending when generating new lines.
    pub fn line_ending(&self) -> &'static str {
        let Some(&next) = self.starts().get(1) else {
            return "\n";
        };
        let first = &self.text[..next];
        if first.ends_with("\r\n") {
            "\r\n"
        } else if first.ends_with('\r') {
            "\r"
        } else {
            "\n"
        }
    }

    /// Round partial UTF-8 characters down. The interior of CRLF and the
    /// position just before CR both denote the end of the same line.
    pub fn position(&self, offset: usize) -> Position {
        let number = self.line_number(offset);
        let line = self.line(number).unwrap();
        let end = self.text.floor_char_boundary(offset.min(line.end));
        Position::new(number as u32, utf16_len(&self.text[line.start..end]))
    }

    /// Clamp past-the-end columns to this line, and missing lines to EOF.
    /// A UTF-16 position inside a surrogate pair rounds up to the next scalar
    /// boundary so that the returned offset is always safe for Rust slicing.
    pub fn offset(&self, pos: Position) -> usize {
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

    pub fn range(&self, range: ByteRange<usize>) -> Range {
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

#[cfg(test)]
pub(super) fn offset_to_position(content: &str, offset: usize) -> Position {
    Source::new(content).position(offset)
}

#[cfg(test)]
pub(super) fn position_to_offset(content: &str, pos: Position) -> usize {
    Source::new(content).offset(pos)
}

#[cfg(test)]
pub(super) fn range_to_lsp_range(content: &str, range: ByteRange<usize>) -> Range {
    Source::new(content).range(range)
}
