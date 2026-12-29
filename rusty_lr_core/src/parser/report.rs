//! Classification and formatting of generated parser failures.
use super::nondeterministic::{ParseError, ParseErrorBranch};
use super::terminalclass::TerminalClass;
use super::{AllocationError, Failure};
use core::alloc::Allocator;
use core::fmt::{self, Debug, Display, Write};

/// Why parsing stopped at the reported token. An action rejection or a
/// mixed failure can also occur at EOF. Inspect [`Failure::term`] to tell.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[non_exhaustive]
pub enum ErrorKind {
    /// No branch could process the input token.
    Syntax,
    /// Only grammatical failures occurred at end of input.
    UnexpectedEof,
    /// All reported branches were rejected by reduce actions.
    Action,
    /// Both grammatical failures and action rejections occurred.
    Mixed,
    /// The context needs a reset before further use.
    InvalidContext,
    /// Allocation failed before a diagnostic could be returned.
    Allocation,
}

/// A parser failure with human-readable action messages.
///
/// Use `Report(&error)` to borrow a generated error, or return
/// `Result<(), Report<parser::ParseError>>` from `main`. Both `Display` and
/// `Debug` use the action error's `Display` implementation and the grammar's
/// terminal names. Neither requires formatting the token or user data.
/// The original failure remains available in `.0`.
///
/// The summary shows the first reason, counts subsequent rejections (including
/// duplicates) and lists up to four expectations. It flattens control
/// characters and limits each field to 96 Unicode scalars. Alternate formatting (`{:#}`)
/// includes each branch's state and full reason, and all expectations.
/// Formatting streams to the writer. User-defined formatters control their own
/// allocations and what they disclose.
pub struct Report<F>(pub F);

impl<D> From<Failure<D>> for Report<Failure<D>> {
    fn from(error: Failure<D>) -> Self {
        Self(error)
    }
}

// The ? operator only performs one conversion, including on parse_all items.
impl<D> From<AllocationError> for Report<Failure<D>> {
    fn from(error: AllocationError) -> Self {
        Self(Failure::Allocation(error))
    }
}

impl<F> Debug for Report<F>
where
    Self: Display,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Display::fmt(self, f)
    }
}

impl<F> core::error::Error for Report<F> where Self: Display {}

impl<D> Display for Report<Failure<D>>
where
    for<'a> Report<&'a Failure<D>>: Display,
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Display::fmt(&Report(&self.0), f)
    }
}

// Bound each field independently so a long reason cannot hide a mixed
// failure's expectations. Count Unicode scalars across formatter writes.
struct Brief<'a> {
    out: &'a mut dyn Write,
    remaining: usize,
    truncated: bool,
}

impl Write for Brief<'_> {
    fn write_str(&mut self, text: &str) -> fmt::Result {
        for ch in text.chars() {
            if self.remaining == 0 {
                self.out.write_str("…")?;
                self.truncated = true;
                // Stop even a streaming formatter at the first omitted character.
                return Err(fmt::Error);
            }
            self.remaining -= 1;
            self.out
                .write_char(if ch.is_control() { ' ' } else { ch })?;
        }
        Ok(())
    }
}

pub(super) fn field(
    out: &mut dyn Write,
    full: bool,
    fallback: &str,
    show: impl FnOnce(&mut dyn Write) -> fmt::Result,
) -> fmt::Result {
    if full {
        return show(out);
    }
    const LIMIT: usize = 96;
    let mut brief = Brief {
        out,
        remaining: LIMIT,
        truncated: false,
    };
    let result = show(&mut brief);
    if brief.truncated {
        return Ok(());
    }
    result?;
    if brief.remaining == LIMIT {
        out.write_str(fallback)?;
    }
    Ok(())
}

impl<T, L, E, U, C, A: Allocator> ParseError<T, L, E, U, C, A> {
    // Keep the three formatting contracts independent. In particular, neither
    // the action error nor the token has to implement Display for a plain error.
    fn render(
        &self,
        f: &mut fmt::Formatter<'_>,
        token: impl FnOnce(&mut dyn Write, &T) -> fmt::Result,
        reason: fn(&mut dyn Write, &E) -> fmt::Result,
        expected: impl Fn(&mut dyn Write, &C) -> fmt::Result,
    ) -> fmt::Result {
        if self.invalid_context {
            return f.write_str("invalid parser context. Call reset(data) before parsing again");
        }
        let full = f.alternate();
        write!(f, "token {}", self.input_index)?;
        if self.term.is_eof() {
            f.write_str(" (end of input)")?;
        } else if let Some(term) = self.term.to_term() {
            token(f, term)?;
        }

        let mut actions = self.action_errors();
        let first = actions.next();
        let mut syntax_count = self.branch_errors.len();
        if let Some(error) = first {
            let more = actions.count();
            syntax_count -= 1 + more;
            f.write_str(" — ")?;
            if full {
                f.write_str("action rejected")?;
            } else {
                field(f, false, "action rejected", |out| reason(out, error))?;
            }
            match more {
                0 => {}
                1 => f.write_str(" (+1 more rejection)")?,
                n => write!(f, " (+{n} more rejections)")?,
            }
        }
        if first.is_none() || syntax_count > 0 {
            let classes = self.expected_tokens().unwrap_or_default();
            if first.is_none() {
                f.write_str(" — syntax error")?;
                if !classes.is_empty() {
                    f.write_str(", expected ")?;
                }
            } else if classes.is_empty() {
                f.write_str(" · syntax error on another branch")?;
            } else if syntax_count == 1 {
                f.write_str(" · another branch expected ")?;
            } else {
                f.write_str(" · other branches expected ")?;
            }
            for (i, class) in classes.iter().enumerate() {
                if !full && i == 4 {
                    f.write_str(", …")?;
                    break;
                }
                if i > 0 {
                    f.write_str(", ")?;
                }
                field(f, full, "", |out| expected(out, class))?;
            }
        }
        if full {
            for branch in &self.branch_errors {
                write!(f, "\n  state {}: ", branch.state())?;
                match branch {
                    ParseErrorBranch::NoAction { .. } => f.write_str("syntax error")?,
                    ParseErrorBranch::ReduceAction { source, .. } => reason(f, source)?,
                }
            }
        }
        Ok(())
    }
}

impl<T, L, E, U, C: TerminalClass, A: Allocator> Display for ParseError<T, L, E, U, C, A> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        self.render(
            f,
            |_, _| Ok(()),
            |out, _| out.write_str("action rejected"),
            |out, class| out.write_str(class.as_str()),
        )
    }
}

impl<T: Debug, L, E: Debug, U, C: Debug, A: Allocator> Debug for ParseError<T, L, E, U, C, A> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let full = f.alternate();
        self.render(
            f,
            |out, term| {
                out.write_str(" (")?;
                field(out, full, "", |out| write!(out, "{term:?}"))?;
                out.write_char(')')
            },
            |out, error| write!(out, "action error {error:?}"),
            |out, class| write!(out, "{class:?}"),
        )
    }
}

impl<T, L, E: Display, U, C: TerminalClass<Term = T>, A: Allocator> Display
    for Report<&Failure<ParseError<T, L, E, U, C, A>>>
{
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let error = match self.0 {
            Failure::Allocation(error) => return Display::fmt(error, f),
            Failure::Syntax(error) => error,
        };
        let full = f.alternate();
        error.render(
            f,
            |out, term| {
                let name = C::from_term(term).as_str();
                if name != "<Others>" {
                    out.write_str(" (")?;
                    field(out, full, "", |out| out.write_str(name))?;
                    out.write_char(')')?;
                }
                Ok(())
            },
            |out, error| write!(out, "{error}"),
            |out, class| out.write_str(class.as_str()),
        )
    }
}

/// An error paired with the location chosen by its author.
///
/// Use this as the grammar's `%error` type to keep a reduction's `@$` or
/// a particular child's `@name` alongside each rejection. The parser's
/// lookahead location remains independent. [`Report`] uses the inner message.
/// Enable the `source` feature to display a byte range with its source text.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct SpannedError<E, L = core::ops::Range<usize>> {
    /// Location of the problem, in the grammar's chosen coordinate system.
    pub span: L,
    /// The original error, available without formatting.
    pub error: E,
}

impl<E, L> SpannedError<E, L> {
    /// Pair an explicit location with an error.
    pub fn new(span: L, error: E) -> Self {
        Self { span, error }
    }
}

impl<E: Display, L> Display for SpannedError<E, L> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        Display::fmt(&self.error, f)
    }
}

impl<E: core::error::Error + 'static, L: Debug> core::error::Error for SpannedError<E, L> {
    fn source(&self) -> Option<&(dyn core::error::Error + 'static)> {
        Some(&self.error)
    }
}
