use proc_macro2::TokenStream;
use quote::ToTokens;

use std::collections::BTreeSet;

use crate::error::ParseError;
use crate::grammar::Grammar;
use crate::grammar::Terminal;
use crate::parser::location::Located;
use crate::parser::location::Location;
use crate::pattern::Pattern;
use crate::pattern::PatternInternal;
use crate::terminal_info::TerminalName;
use crate::terminalset::TerminalSet;

#[derive(Debug, Clone)]
pub enum IdentOrLiteral {
    Ident(Located<String>),
    Byte(Located<u8>),
    Char(Located<char>),
}

#[derive(Debug, Clone)]
pub enum AllowTarget {
    Ident(Located<String>),
    Byte(Located<u8>),
    Char(Located<char>),
    ByteRange(Located<u8>, Located<u8>),
    CharRange(Located<char>, Located<char>),
    TerminalSet(TerminalSet),
}

impl AllowTarget {
    pub fn to_string_repr(&self) -> String {
        match self {
            AllowTarget::Ident(ident) => ident.value().clone(),
            AllowTarget::Byte(b) => {
                let byte = *b.value();
                let b_tok =
                    syn::LitByte::new(byte, proc_macro2::Span::call_site()).to_token_stream();
                format!("{b_tok}")
            }
            AllowTarget::Char(c) => {
                let character = *c.value();
                let c_tok =
                    syn::LitChar::new(character, proc_macro2::Span::call_site()).to_token_stream();
                format!("{c_tok}")
            }
            AllowTarget::ByteRange(start, end) => {
                let s_byte = *start.value();
                let e_byte = *end.value();
                let s_tok =
                    syn::LitByte::new(s_byte, proc_macro2::Span::call_site()).to_token_stream();
                let e_tok =
                    syn::LitByte::new(e_byte, proc_macro2::Span::call_site()).to_token_stream();
                format!("{s_tok}-{e_tok}")
            }
            AllowTarget::CharRange(start, end) => {
                let s_char = *start.value();
                let e_char = *end.value();
                let s_tok =
                    syn::LitChar::new(s_char, proc_macro2::Span::call_site()).to_token_stream();
                let e_tok =
                    syn::LitChar::new(e_char, proc_macro2::Span::call_site()).to_token_stream();
                format!("{s_tok}-{e_tok}")
            }
            AllowTarget::TerminalSet(ts) => {
                format!("{ts}")
            }
        }
    }

    pub fn location(&self) -> Location {
        match self {
            AllowTarget::Ident(ident) => ident.location(),
            AllowTarget::Byte(l) => l.location(),
            AllowTarget::Char(l) => l.location(),
            AllowTarget::ByteRange(s, e) => s.location().merge(&e.location()),
            AllowTarget::CharRange(s, e) => s.location().merge(&e.location()),
            AllowTarget::TerminalSet(ts) => ts.location(),
        }
    }

    pub fn resolve(
        &self,
        grammar: &mut Grammar,
    ) -> Result<crate::grammar::ResolvedAllowTarget, ParseError> {
        match self {
            AllowTarget::Ident(ident) => Ok(crate::grammar::ResolvedAllowTarget::Name(
                ident.value().clone(),
            )),
            AllowTarget::Byte(b) => {
                let val = *b.value();
                let name: TerminalName = (val, val).into();
                if let Some(&idx) = grammar.terminals_index.get(&name) {
                    Ok(crate::grammar::ResolvedAllowTarget::Terminals(
                        BTreeSet::from([idx]),
                    ))
                } else {
                    Err(ParseError::TerminalNotDefined(b.location()))
                }
            }
            AllowTarget::Char(c) => {
                let val = *c.value();
                let name: TerminalName = (val, val).into();
                if let Some(&idx) = grammar.terminals_index.get(&name) {
                    Ok(crate::grammar::ResolvedAllowTarget::Terminals(
                        BTreeSet::from([idx]),
                    ))
                } else {
                    Err(ParseError::TerminalNotDefined(c.location()))
                }
            }
            AllowTarget::ByteRange(start, end) => {
                let first_val = *start.value();
                let last_val = *end.value();
                if first_val > last_val {
                    return Err(ParseError::InvalidLiteralRange(self.location()));
                }
                let set: BTreeSet<Terminal> = grammar
                    .get_terminal_indices_from_char_range(first_val as char, last_val as char)
                    .collect();
                Ok(crate::grammar::ResolvedAllowTarget::Terminals(set))
            }
            AllowTarget::CharRange(start, end) => {
                let first_val = *start.value();
                let last_val = *end.value();
                if first_val > last_val {
                    return Err(ParseError::InvalidLiteralRange(self.location()));
                }
                let set: BTreeSet<Terminal> = grammar
                    .get_terminal_indices_from_char_range(first_val, last_val)
                    .collect();
                Ok(crate::grammar::ResolvedAllowTarget::Terminals(set))
            }
            AllowTarget::TerminalSet(ts) => {
                let (_negate, set) = ts.to_terminal_set(grammar)?;
                let terminal_set = if _negate {
                    grammar.negate_terminal_set(&set)
                } else {
                    set
                };
                Ok(crate::grammar::ResolvedAllowTarget::Terminals(terminal_set))
            }
        }
    }

    pub fn range_resolve(&self, grammar: &mut Grammar) -> Result<(), ParseError> {
        match self {
            AllowTarget::Ident(_) => Ok(()),
            AllowTarget::Byte(b) => {
                let val = *b.value() as u32;
                grammar.range_resolver.insert(val, val);
                Ok(())
            }
            AllowTarget::Char(c) => {
                let val = *c.value() as u32;
                grammar.range_resolver.insert(val, val);
                Ok(())
            }
            AllowTarget::ByteRange(start, end) => {
                let first_val = *start.value() as u32;
                let last_val = *end.value() as u32;
                if first_val > last_val {
                    return Err(ParseError::InvalidLiteralRange(self.location()));
                }
                grammar.range_resolver.insert(first_val, last_val);
                Ok(())
            }
            AllowTarget::CharRange(start, end) => {
                let first_val = *start.value() as u32;
                let last_val = *end.value() as u32;
                if first_val > last_val {
                    return Err(ParseError::InvalidLiteralRange(self.location()));
                }
                grammar.range_resolver.insert(first_val, last_val);
                Ok(())
            }
            AllowTarget::TerminalSet(ts) => {
                ts.range_resolve(grammar)?;
                Ok(())
            }
        }
    }
}

impl From<IdentOrLiteral> for AllowTarget {
    fn from(val: IdentOrLiteral) -> Self {
        match val {
            IdentOrLiteral::Ident(i) => AllowTarget::Ident(i),
            IdentOrLiteral::Byte(b) => AllowTarget::Byte(b),
            IdentOrLiteral::Char(c) => AllowTarget::Char(c),
        }
    }
}
impl IdentOrLiteral {
    pub fn to_string_repr(&self) -> String {
        match self {
            IdentOrLiteral::Ident(ident) => ident.value().clone(),
            IdentOrLiteral::Byte(b) => {
                let byte = *b.value();
                let b_tok =
                    syn::LitByte::new(byte, proc_macro2::Span::call_site()).to_token_stream();
                format!("{b_tok}")
            }
            IdentOrLiteral::Char(c) => {
                let character = *c.value();
                let c_tok =
                    syn::LitChar::new(character, proc_macro2::Span::call_site()).to_token_stream();
                format!("{c_tok}")
            }
        }
    }
}
impl PartialEq for IdentOrLiteral {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (IdentOrLiteral::Ident(ident1), IdentOrLiteral::Ident(ident2)) => ident1 == ident2,
            (IdentOrLiteral::Byte(b1), IdentOrLiteral::Byte(b2)) => b1 == b2,
            (IdentOrLiteral::Char(c1), IdentOrLiteral::Char(c2)) => c1 == c2,
            _ => false,
        }
    }
}
impl Eq for IdentOrLiteral {}
impl std::hash::Hash for IdentOrLiteral {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        match self {
            IdentOrLiteral::Ident(ident) => {
                ident.hash(state);
            }
            IdentOrLiteral::Byte(b) => {
                b.hash(state);
            }
            IdentOrLiteral::Char(c) => {
                c.hash(state);
            }
        }
    }
}
impl IdentOrLiteral {
    pub fn location(&self) -> Location {
        match self {
            IdentOrLiteral::Ident(ident) => ident.location(),
            IdentOrLiteral::Byte(l) => l.location(),
            IdentOrLiteral::Char(l) => l.location(),
        }
    }
    pub fn range_resolve(&self, grammar: &mut Grammar) -> Result<(), ParseError> {
        match self {
            IdentOrLiteral::Ident(_) => {}
            IdentOrLiteral::Byte(b) => {
                let val = *b.value() as u32;
                grammar.range_resolver.insert(val, val);
            }
            IdentOrLiteral::Char(c) => {
                let val = *c.value() as u32;
                grammar.range_resolver.insert(val, val);
            }
        }
        Ok(())
    }
}
impl std::fmt::Display for IdentOrLiteral {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            IdentOrLiteral::Ident(ident) => write!(f, "{}", ident),
            IdentOrLiteral::Byte(literal) => write!(f, "{}", literal.to_token_stream()),
            IdentOrLiteral::Char(literal) => write!(f, "{}", literal.to_token_stream()),
        }
    }
}

/// Finite, inclusive repetition counts. Keep the spelling of a singleton
/// because only the single-number form can also denote a Rust action.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Bounds {
    pub(crate) min: usize,
    pub(crate) max: usize,
    pub(crate) exact: bool,
}

impl Bounds {
    /// The inclusive lower and upper bounds, checked before generating rules.
    pub fn inclusive(self) -> (usize, usize) {
        (self.min, self.max)
    }

    /// Whether the grammar used a single integer literal.
    pub fn is_single_literal(self) -> bool {
        self.exact
    }

    /// Recognize the entire group. Expressions such as { 2 + 1 }, typed
    /// literals and nested blocks must remain ordinary Rust.
    pub(crate) fn parse(stream: TokenStream) -> Option<Result<Self, &'static str>> {
        use proc_macro2::TokenTree;
        fn decimal(t: TokenTree) -> Option<String> {
            let TokenTree::Literal(l) = t else {
                return None;
            };
            let text = l.to_string();
            text.bytes()
                .all(|c| c.is_ascii_digit() || c == b'_')
                .then(|| text.replace('_', ""))
        }
        let mut tokens = stream.into_iter();
        let first = tokens.next()?;
        if matches!(&first, TokenTree::Punct(c) if c.as_char() == ',') {
            return Some(Err("Expected a lower bound before the comma"));
        }
        let first = decimal(first)?;
        let second = match tokens.next() {
            None => None,
            Some(TokenTree::Punct(c)) if c.as_char() == ',' => {
                let Some(last) = tokens.next().and_then(decimal) else {
                    return Some(Err("Expected an upper bound after the comma"));
                };
                if tokens.next().is_some() {
                    return Some(Err("Expected two decimal repetition bounds"));
                }
                Some(last)
            }
            _ => return None,
        };
        const LIMIT: &str = "Repetition bounds must be between 0 and 256";
        let number = |s: &str| s.parse::<usize>().ok().filter(|&n| n <= 256).ok_or(LIMIT);
        Some((|| {
            let min = number(&first).map_err(|_| if second.is_none() {
                "Repetition counts must be between 0 and 256. Use double braces for a numeric reduce action"
            } else { LIMIT })?;
            let max = second.as_deref().map(number).transpose()?.unwrap_or(min);
            if min > max {
                return Err("The lower repetition bound exceeds the upper bound");
            }
            Ok(Self {
                min,
                max,
                exact: second.is_none(),
            })
        })())
    }
}

/// Source occurrences must be checked before equivalent patterns are interned.
#[derive(Default)]
pub(crate) struct PatternChecks<'a> {
    pub owner: Option<&'a Located<String>>,
    pub list_items: Vec<(Location, Pattern)>,
}

/// Parsed arguments for a pattern.
#[derive(Clone)]
pub enum PatternArgs {
    Ident(Located<String>),

    /// location of punctuation('+', '*', ...) after the pattern
    Plus {
        base: Box<PatternArgs>,
        /// if true, lazy (`P+?`, reduce-first in DFS GLR); otherwise greedy (`P+`, shift-first in DFS GLR)
        lazy: bool,
        op_location: Location,
    },
    Star {
        base: Box<PatternArgs>,
        /// if true, lazy (`P*?`, reduce-first in DFS GLR); otherwise greedy (`P*`, shift-first in DFS GLR)
        lazy: bool,
        op_location: Location,
    },
    Counted {
        base: Box<PatternArgs>,
        bounds: Bounds,
        lazy: bool,
        op_location: Location,
    },
    Question {
        base: Box<PatternArgs>,
        /// if true, lazy (`P??`, reduce-first in DFS GLR); otherwise greedy (`P?`, shift-first in DFS GLR)
        lazy: bool,
        op_location: Location,
    },
    Exclamation {
        base: Box<PatternArgs>,
        op_location: Location,
    },

    /// a group delimited by '[' and ']' containing terminal set
    TerminalSet(TerminalSet),

    /// ( Pattern+ )
    /// alternatives is a list of alternatives (separated by '|'),
    /// each alternative is a list of patterns.
    Group {
        alternatives: Vec<Vec<PatternArgs>>,
        open_location: Location,
        close_location: Location,
    },

    /// b'a'
    Byte(Located<u8>),
    /// b"abc"
    ByteString(Located<Vec<u8>>),
    /// 'a'
    Char(Located<char>),
    /// "abc"
    String(Located<String>),

    /// Pattern - Terminals exclusion
    Minus {
        base: Box<PatternArgs>,
        exclude: Box<PatternArgs>,
    },

    Sep {
        base: Box<PatternArgs>,
        delimiter: Box<PatternArgs>,
        /// if true, use '+' (at least one); otherwise '*' (zero or more)
        at_least_one: bool,
        /// if true, lazy (`+?` or `*?`, reduce-first in DFS GLR); otherwise greedy (`+` or `*`, shift-first in DFS GLR)
        lazy: bool,
        /// Location of the contextual `trailing` option, when present.
        trailing: Option<Location>,
        /// location of the whole $sep(...)
        location: Location,
    },
}

impl std::fmt::Display for PatternArgs {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            PatternArgs::Ident(ident) => write!(f, "{}", ident),
            PatternArgs::Plus { base, lazy, .. } => {
                write!(f, "{}+{}", base, if *lazy { "?" } else { "" })
            }
            PatternArgs::Star { base, lazy, .. } => {
                write!(f, "{}*{}", base, if *lazy { "?" } else { "" })
            }
            PatternArgs::Counted {
                base, bounds, lazy, ..
            } => {
                write!(f, "{base}{{{}", bounds.min)?;
                if !bounds.exact {
                    write!(f, ",{}", bounds.max)?;
                }
                write!(f, "}}{}", if *lazy { "?" } else { "" })
            }
            PatternArgs::Question { base, lazy, .. } => {
                write!(f, "{}?{}", base, if *lazy { "?" } else { "" })
            }
            PatternArgs::Exclamation { base, .. } => write!(f, "{}", base),
            PatternArgs::TerminalSet(terminal_set) => write!(f, "{}", terminal_set),
            PatternArgs::Group { alternatives, .. } => {
                write!(
                    f,
                    "({})",
                    alternatives
                        .iter()
                        .map(|p| p
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Vec<_>>()
                            .join(", "))
                        .collect::<Vec<_>>()
                        .join(" | ")
                )
            }
            PatternArgs::Byte(b) => write!(f, "{}", b.to_token_stream()),
            PatternArgs::ByteString(s) => {
                write!(
                    f,
                    "{}",
                    syn::LitByteStr::new(s.value(), proc_macro2::Span::call_site())
                        .to_token_stream()
                )
            }
            PatternArgs::Char(c) => write!(f, "{}", c.to_token_stream()),
            PatternArgs::String(s) => write!(f, "{}", s.to_token_stream()),

            PatternArgs::Minus { base, exclude } => {
                write!(f, "{}-{}", base, exclude)
            }
            PatternArgs::Sep {
                base,
                delimiter,
                at_least_one,
                lazy,
                trailing,
                ..
            } => {
                write!(
                    f,
                    "$sep({base}, {delimiter}, {}{}{})",
                    if *at_least_one { '+' } else { '*' },
                    if *lazy { "?" } else { "" },
                    if trailing.is_some() { ", trailing" } else { "" }
                )
            }
        }
    }
}

impl PatternArgs {
    pub(crate) fn counted(
        self,
        counts: Result<Bounds, &'static str>,
        lazy: bool,
        op_location: Location,
        issues: &mut Vec<RecoveredError>,
    ) -> Self {
        match counts {
            Ok(bounds) => Self::Counted {
                base: Box::new(self),
                bounds,
                lazy,
                op_location,
            },
            Err(message) => {
                issues.push(RecoveredError {
                    message: message.to_owned(),
                    location: op_location,
                    link: "https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#counted-repetition"
                        .into(),
                });
                self
            }
        }
    }

    /// When converting to Pattern, if any exclamation mark `!` is present, put it in the most inner pattern.
    /// e.g. Pattern like `A+?!` will be converted to `A!+?`
    /// Since `A+` or `A?` will generate new rule with RuleType Vec<T> or Option<T>,
    /// it is more efficient to put the exclamation mark inside the pattern.
    pub fn into_pattern(
        self,
        grammar: &mut Grammar,
        put_exclamation: bool,
    ) -> Result<Pattern, ParseError> {
        self.lower(grammar, put_exclamation, &mut PatternChecks::default())
    }

    // Capture each written one-or-more list before identical patterns share a
    // generated production. A zero-or-more list can also create a '+' helper.
    pub(crate) fn lower(
        self,
        grammar: &mut Grammar,
        put_exclamation: bool,
        checks: &mut PatternChecks<'_>,
    ) -> Result<Pattern, ParseError> {
        let pretty_name = format!("{}", self);
        match self {
            PatternArgs::Ident(ident) => {
                // utils::check_reserved_name(&ident)?;
                let pattern = Pattern {
                    internal: PatternInternal::Ident(ident),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::Plus { base, lazy, .. } => Ok(Pattern {
                internal: PatternInternal::Plus(
                    Box::new(base.lower(grammar, put_exclamation, checks)?),
                    lazy,
                ),
                pretty_name,
            }),
            PatternArgs::Star { base, lazy, .. } => Ok(Pattern {
                internal: PatternInternal::Star(
                    Box::new(base.lower(grammar, put_exclamation, checks)?),
                    lazy,
                ),
                pretty_name,
            }),
            PatternArgs::Counted {
                base, bounds, lazy, ..
            } => Ok(Pattern {
                internal: PatternInternal::Counted(
                    Box::new(base.lower(grammar, put_exclamation, checks)?),
                    bounds.min,
                    bounds.max,
                    lazy,
                ),
                pretty_name,
            }),
            PatternArgs::Question { base, lazy, .. } => Ok(Pattern {
                internal: PatternInternal::Question(
                    Box::new(base.lower(grammar, put_exclamation, checks)?),
                    lazy,
                ),
                pretty_name,
            }),
            PatternArgs::Exclamation { base, .. } => base.lower(grammar, true, checks),
            PatternArgs::TerminalSet(terminal_set) => {
                let location = terminal_set.location();
                let (negate, terminal_set) = terminal_set.resolve(grammar, checks.owner, true)?;
                grammar.warn_empty_set(checks.owner, location, negate, &terminal_set);
                let pattern = Pattern {
                    internal: PatternInternal::TerminalSet(negate, terminal_set),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::Group { alternatives, .. } => {
                if alternatives.len() == 1 && alternatives[0].len() == 1 {
                    let line = alternatives.into_iter().next().unwrap();
                    return line.into_iter().next().unwrap().lower(
                        grammar,
                        put_exclamation,
                        checks,
                    );
                }

                let patterns = alternatives
                    .into_iter()
                    .map(|line| {
                        line.into_iter()
                            .map(|p| p.lower(grammar, put_exclamation, checks))
                            .collect::<Result<_, _>>()
                    })
                    .collect::<Result<Vec<_>, _>>()?;
                Ok(Pattern {
                    internal: PatternInternal::Group(patterns),
                    pretty_name,
                })
            }
            PatternArgs::Byte(l) => {
                if !grammar.is_u8 {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let pattern = Pattern {
                    internal: PatternInternal::Byte(l),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::ByteString(l) => {
                if !grammar.is_u8 {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let pattern = Pattern {
                    internal: PatternInternal::ByteString(l),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::Char(l) => {
                if !grammar.is_char {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let pattern = Pattern {
                    internal: PatternInternal::Char(l),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::String(l) => {
                if !grammar.is_char {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let pattern = Pattern {
                    internal: PatternInternal::String(l),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::Minus { .. } => {
                let (negate, terminal_set) = self.resolve_set(grammar, checks.owner)?;
                grammar.warn_empty_set(checks.owner, self.location(), negate, &terminal_set);
                let pattern = Pattern {
                    internal: PatternInternal::TerminalSet(negate, terminal_set),
                    pretty_name: pretty_name.clone(),
                };
                if put_exclamation {
                    Ok(Pattern {
                        internal: PatternInternal::Exclamation(Box::new(pattern)),
                        pretty_name,
                    })
                } else {
                    Ok(pattern)
                }
            }
            PatternArgs::Sep {
                base,
                delimiter,
                at_least_one,
                lazy,
                trailing,
                ..
            } => {
                let item_location = base.location();
                let base = base.lower(grammar, put_exclamation, checks)?;
                if at_least_one && trailing.is_none() && checks.owner.is_some() {
                    checks.list_items.push((item_location, base.clone()));
                }
                let delimiter = delimiter.lower(grammar, false, checks)?;
                let pattern = Pattern {
                    internal: PatternInternal::Sep {
                        base: Box::new(base),
                        delimiter: Box::new(delimiter),
                        at_least_one,
                        lazy,
                        trailing: trailing.is_some(),
                    },
                    pretty_name: pretty_name.clone(),
                };
                Ok(pattern)
            }
        }
    }

    /// if this pattern consists of single-length terminals, returns the set of terminals
    pub fn to_terminal_set(
        &self,
        grammar: &mut Grammar,
    ) -> Result<(bool, BTreeSet<usize>), ParseError> {
        self.resolve_set(grammar, None)
    }

    // Set difference can intentionally subtract punctuation from a broad
    // range. Check overlaps in each operand, and emptiness only on the result.
    fn resolve_set(
        &self,
        grammar: &mut Grammar,
        owner: Option<&Located<String>>,
    ) -> Result<(bool, BTreeSet<usize>), ParseError> {
        match self {
            PatternArgs::TerminalSet(terminal_set) => terminal_set.resolve(grammar, owner, false),
            PatternArgs::Ident(ident) => {
                if let Some(idx) = grammar
                    .terminals_index
                    .get(&TerminalName::Ident(ident.value().clone()))
                {
                    Ok((false, BTreeSet::from([*idx])))
                } else {
                    Err(ParseError::TerminalNotDefined(ident.location()))
                }
            }
            PatternArgs::Plus { .. } => Err(ParseError::OnlyTerminalSet(self.location())),
            PatternArgs::Counted { .. } | PatternArgs::Star { .. } => {
                Err(ParseError::OnlyTerminalSet(self.location()))
            }
            PatternArgs::Question { .. } => Err(ParseError::OnlyTerminalSet(self.location())),
            PatternArgs::Exclamation { base, .. } => base.resolve_set(grammar, owner),
            PatternArgs::Group { alternatives, .. } => {
                if alternatives.len() == 1 && alternatives[0].len() == 1 {
                    alternatives[0][0].resolve_set(grammar, owner)
                } else {
                    Err(ParseError::OnlyTerminalSet(self.location()))
                }
            }
            PatternArgs::Byte(l) => {
                if !grammar.is_u8 {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let val = *l.value();
                let name: TerminalName = (val, val).into();
                let idx = *grammar.terminals_index.get(&name).unwrap();
                Ok((false, BTreeSet::from([idx])))
            }
            PatternArgs::Char(l) => {
                if !grammar.is_char {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let val = *l.value();
                let name: TerminalName = (val, val).into();
                let idx = *grammar.terminals_index.get(&name).unwrap();
                Ok((false, BTreeSet::from([idx])))
            }
            PatternArgs::ByteString(_) => Err(ParseError::OnlyTerminalSet(self.location())),
            PatternArgs::String(_) => Err(ParseError::OnlyTerminalSet(self.location())),
            PatternArgs::Minus { base, exclude } => {
                let (negate_lhs, mut lhs_set) = base.resolve_set(grammar, owner)?;
                let (negate_rhs, mut rhs_set) = exclude.resolve_set(grammar, owner)?;

                // A - B = A and B^c

                match (negate_lhs, negate_rhs) {
                    // L and R^c
                    (false, false) => Ok((false, lhs_set.difference(&rhs_set).copied().collect())),
                    // L^c and R^c = (L or R)^c
                    (true, false) => {
                        lhs_set.append(&mut rhs_set);
                        Ok((true, lhs_set))
                    }
                    // Subtracting the complement keeps exactly L ∩ R.
                    (false, true) => Ok((false, lhs_set.intersection(&rhs_set).copied().collect())),

                    // L^c and R
                    (true, true) => Ok((false, rhs_set.difference(&lhs_set).copied().collect())),
                }
            }
            PatternArgs::Sep { location, .. } => Err(ParseError::OnlyTerminalSet(*location)),
        }
    }
    pub fn location(&self) -> Location {
        match self {
            PatternArgs::Ident(ident) => ident.location(),
            PatternArgs::Plus {
                base,
                op_location: op_span,
                ..
            } => base.location().merge(op_span),
            PatternArgs::Counted {
                base,
                op_location: op_span,
                ..
            }
            | PatternArgs::Star {
                base,
                op_location: op_span,
                ..
            } => base.location().merge(op_span),
            PatternArgs::Question {
                base,
                op_location: op_span,
                ..
            } => base.location().merge(op_span),
            PatternArgs::Exclamation {
                base,
                op_location: op_span,
            } => base.location().merge(op_span),
            PatternArgs::TerminalSet(terminal_set) => terminal_set.location(),
            PatternArgs::Group {
                open_location: open_span,
                close_location: close_span,
                ..
            } => open_span.merge(close_span),
            PatternArgs::Byte(l) => l.location(),
            PatternArgs::ByteString(l) => l.location(),
            PatternArgs::Char(l) => l.location(),
            PatternArgs::String(l) => l.location(),
            PatternArgs::Minus { base, exclude } => base.location().merge(&exclude.location()),
            PatternArgs::Sep { location, .. } => *location,
        }
    }

    pub fn range_resolve(&self, grammar: &mut Grammar) -> Result<(), ParseError> {
        match self {
            PatternArgs::Ident(_) => Ok(()),
            PatternArgs::Plus { base, .. } => base.range_resolve(grammar),
            PatternArgs::Counted { base, .. } | PatternArgs::Star { base, .. } => {
                base.range_resolve(grammar)
            }
            PatternArgs::Question { base, .. } => base.range_resolve(grammar),
            PatternArgs::Exclamation { base, .. } => base.range_resolve(grammar),
            PatternArgs::TerminalSet(terminal_set) => terminal_set.range_resolve(grammar),
            PatternArgs::Group { alternatives, .. } => {
                for line in alternatives {
                    for pattern in line {
                        pattern.range_resolve(grammar)?;
                    }
                }
                Ok(())
            }
            PatternArgs::Byte(l) => {
                if !grammar.is_u8 {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let val = *l.value() as u32;
                grammar.range_resolver.insert(val, val);
                Ok(())
            }
            PatternArgs::ByteString(l) => {
                if !grammar.is_u8 {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                for &ch in l.value() {
                    let val = ch as u32;
                    grammar.range_resolver.insert(val, val);
                }
                Ok(())
            }
            PatternArgs::Char(l) => {
                if !grammar.is_char {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                let val = *l.value() as u32;
                grammar.range_resolver.insert(val, val);
                Ok(())
            }
            PatternArgs::String(l) => {
                if !grammar.is_char {
                    return Err(ParseError::UnsupportedLiteralType(l.location()));
                }
                for ch in l.value().chars() {
                    let val = ch as u32;
                    grammar.range_resolver.insert(val, val);
                }
                Ok(())
            }
            PatternArgs::Minus { base, exclude } => {
                base.range_resolve(grammar)?;
                exclude.range_resolve(grammar)?;
                Ok(())
            }
            PatternArgs::Sep {
                base, delimiter, ..
            } => {
                base.range_resolve(grammar)?;
                delimiter.range_resolve(grammar)?;
                Ok(())
            }
        }
    }
}

/// parsed arguments for single line of a rule separated by '|'
#[derive(Clone)]
pub struct RuleLineArgs {
    /// mapto '=' pattern
    pub tokens: Vec<(Option<Located<String>>, PatternArgs)>,
    pub reduce_action: Option<TokenStream>,
    /// location of ':' or '|' in front of this rule line
    pub separator_location: Location,
    /// Production directives. Duplicates are diagnosed after parsing.
    pub precs: Vec<PrecDPrecArgs>,
}

impl RuleLineArgs {
    pub(crate) fn precs(&self) -> impl Iterator<Item = &'_ IdentOrLiteral> + '_ {
        self.precs.iter().filter_map(|p| match p {
            PrecDPrecArgs::Prec(prec) => Some(prec),
            _ => None,
        })
    }
    pub(crate) fn dprecs(&self) -> impl Iterator<Item = &'_ Located<syn::LitInt>> + '_ {
        self.precs.iter().filter_map(|p| match p {
            PrecDPrecArgs::DPrec(dprec) => Some(dprec),
            _ => None,
        })
    }
}

/// Modifiers at the end of a production, before its action.
#[derive(Clone)]
pub enum PrecDPrecArgs {
    Prec(IdentOrLiteral),
    /// The integer literal following `%dprec`. Use `syn` 3 when constructing
    /// this variant or naming its [`syn::LitInt`] type explicitly.
    DPrec(Located<syn::LitInt>),
    /// for error recovery
    None,
}

/// parsed arguments for multiple lines of a rule
#[derive(Clone)]
pub struct RuleDefArgs {
    pub name: Located<String>,
    pub typename: Option<TokenStream>,
    pub rule_lines: Vec<RuleLineArgs>,
}

#[derive(Clone)]
pub struct RecoveredError {
    pub message: String,
    pub link: String,
    pub location: Location,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum TableLayout {
    Auto,
    Dense,
    Sparse,
}

/// Code generation policy. Mandatory grammar checks apply at every level.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum Optimization {
    /// Disable optional grammar and table transformations.
    None,
    /// Balance parsing speed and generated size.
    #[default]
    Balanced,
    /// Allow specialized code for eligible grammars.
    Speed,
    /// Prefer compact tables when layout selection is automatic.
    Size,
}
impl std::str::FromStr for Optimization {
    type Err = &'static str;
    fn from_str(value: &str) -> Result<Self, Self::Err> {
        match value {
            "none" => Ok(Self::None),
            "balanced" => Ok(Self::Balanced),
            "speed" => Ok(Self::Speed),
            "size" => Ok(Self::Size),
            _ => Err("expected none, balanced, speed or size"),
        }
    }
}

/// parsed arguments for the grammar
#[derive(Clone)]
pub struct GrammarArgs {
    pub module_prefix: Vec<(Location, TokenStream)>,
    pub token_typename: Vec<(Location, TokenStream)>,
    pub merges: Vec<(Located<String>, Option<TokenStream>)>,
    pub start_rule_name: Vec<Located<String>>,
    pub error_typename: Vec<(Location, TokenStream)>,
    pub terminals: Vec<(Located<String>, TokenStream)>,
    pub precedences: Vec<(
        Location,                                         // location of %left, %right, %precedence
        Option<rusty_lr_core::production::Associativity>, // actual definition of precedence type
        Vec<IdentOrLiteral>,                              // items
    )>,
    pub rules: Vec<RuleDefArgs>,
    pub warnings: Vec<crate::error::Warning>,
    pub deny_conflicts: bool,
    pub deny_ambiguity: bool,
    pub optimization: Optimization,
    pub layout: TableLayout,
    pub dense_limit: usize,
    pub location_typename: Vec<(Location, TokenStream)>,
    pub allowed_diagnostics: Vec<(Located<String>, Option<AllowTarget>)>,

    pub error_recovered: Vec<RecoveredError>,
    pub span_manager: crate::parser::location::SpanManager,
}

impl Default for GrammarArgs {
    fn default() -> Self {
        GrammarArgs {
            module_prefix: Vec::new(),
            token_typename: Vec::new(),
            merges: Vec::new(),
            start_rule_name: Vec::new(),
            error_typename: Vec::new(),
            terminals: Vec::new(),
            precedences: Vec::new(),
            rules: Vec::new(),
            warnings: Vec::new(),
            deny_conflicts: false,
            deny_ambiguity: false,
            optimization: Optimization::default(),
            layout: TableLayout::Auto,
            dense_limit: 32768, // default 32KB
            location_typename: Vec::new(),
            allowed_diagnostics: Vec::new(),
            error_recovered: Vec::new(),
            span_manager: crate::parser::location::SpanManager::default(),
        }
    }
}
