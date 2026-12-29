//! Opt-in rendering for explicit byte ranges.
use super::SpannedError;
use super::report::field;
use core::fmt::{self, Display, Write};
use unicode_width::UnicodeWidthStr;

/// A plain text diagnostic borrowing an error and the original UTF-8 input.
///
/// Created with [`SpannedError::with_source`] (feature `source`). Formatting
/// streams to the writer without allocating a copy of the input. It may
/// disclose the entire starting line. Filename, message and label use the
/// same single-line limits as [`Report`](super::Report).
pub struct SourceReport<'a, E> {
    problem: &'a SpannedError<E>,
    name: &'a str,
    source: &'a str,
    label: &'a str,
}

impl<E> SpannedError<E> {
    /// Show the first affected line with a one-based line and display column.
    ///
    /// The span must be a half-open byte range in `source`. Invalid ranges
    /// (including non-character boundaries) show just the message. Empty
    /// ranges, including EOF, get one caret. LF and CRLF end a line. A
    /// multi-line span is marked with an ellipsis after the first underline.
    /// Tabs advance to four-column stops. Unicode widths are estimates and
    /// may vary with the terminal.
    ///
    /// ```rust
    /// use rusty_lr_core::parser::SpannedError;
    ///
    /// let error = SpannedError::new(2..3, "division by zero");
    /// let report = error.with_source("input", "1/0").with_label("divisor must be nonzero");
    /// assert_eq!(report.to_string(), "error: division by zero\n  ┌─ input:1:3\n1 │ 1/0\n  │   ^ divisor must be nonzero");
    /// ```
    pub fn with_source<'a>(&'a self, name: &'a str, source: &'a str) -> SourceReport<'a, E> {
        SourceReport {
            problem: self,
            name,
            source,
            label: "",
        }
    }
}

impl<'a, E> SourceReport<'a, E> {
    /// Append a short explanation after the underline.
    pub fn with_label(mut self, label: &'a str) -> Self {
        self.label = label;
        self
    }
}

// Measure and emit the same text. Measure whole runs to preserve emoji
// sequences, and replace terminal controls before they reach the writer.
fn line(
    text: &str,
    mut column: usize,
    mut emit: impl FnMut(&str) -> fmt::Result,
) -> Result<usize, fmt::Error> {
    for run in text.split_inclusive(char::is_control) {
        let control = run.chars().next_back().filter(|c| c.is_control());
        let body = run.trim_end_matches(char::is_control);
        emit(body)?;
        column += body.width();
        match control {
            Some('\t') => {
                let spaces = 4 - column % 4;
                emit(&"    "[..spaces])?;
                column += spaces;
            }
            Some(_) => {
                emit("�")?;
                column += 1;
            }
            None => {}
        }
    }
    Ok(column)
}

impl<E: Display> Display for SourceReport<'_, E> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("error: ")?;
        field(f, false, "parse error", |out| {
            write!(out, "{}", self.problem.error)
        })?;
        let span = &self.problem.span;
        if self.source.get(span.clone()).is_none() {
            return Ok(());
        }
        let before = &self.source[..span.start];
        let number = before.bytes().filter(|&b| b == b'\n').count() + 1;
        let start = before.rfind('\n').map_or(0, |i| i + 1);
        let rest = &self.source[start..];
        let (text, next) = match rest.split_once('\n') {
            Some((raw, _)) => (raw.strip_suffix('\r').unwrap_or(raw), start + raw.len() + 1),
            None => (rest, self.source.len()),
        };
        // A position on either byte of CRLF is at the end of the line.
        let left = (span.start - start).min(text.len());
        let right = (span.end - start).min(text.len());
        let column = line(&text[..left], 0, |_| Ok(()))?;
        let end = line(&text[left..right], column, |_| Ok(()))?;
        let gutter = number.ilog10() as usize + 1;
        write!(f, "\n{:gutter$} ┌─ ", "")?;
        field(f, false, "<input>", |out| out.write_str(self.name))?;
        write!(f, ":{number}:{}\n{number} │ ", column + 1)?;
        line(text, 0, |s| f.write_str(s))?;
        write!(f, "\n{:gutter$} │ {:column$}", "", "")?;
        for _ in 0..(end - column).max(1) {
            f.write_char('^')?;
        }
        if span.end > next {
            f.write_str("…")?;
        }
        if !self.label.is_empty() {
            f.write_char(' ')?;
            field(f, false, "", |out| out.write_str(self.label))?;
        }
        Ok(())
    }
}
