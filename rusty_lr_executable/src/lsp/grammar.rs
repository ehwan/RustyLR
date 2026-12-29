use proc_macro2::{Spacing, TokenStream, TokenTree};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::{
    GrammarArgs, IdentOrLiteral, Located, PatternArgs, PrecDPrecArgs, TerminalSetItem,
};
use std::collections::{HashMap, HashSet};
use std::ops::Range;
use std::str::FromStr;

/// Only a top-level pair of percent signs separates the grammar. Keep its
/// absolute span for edits and diagnostics, even if the prelude contains "%%".
pub(super) fn split_stream(input: TokenStream) -> Result<(Range<usize>, TokenStream), ()> {
    let mut tokens = input.into_iter().peekable();
    while let Some(token) = tokens.next() {
        if let TokenTree::Punct(first) = token
            && first.as_char() == '%'
            && first.spacing() == Spacing::Joint
            && let Some(TokenTree::Punct(second)) = tokens.peek()
            && second.as_char() == '%'
            && second.spacing() == Spacing::Alone
        {
            let separator = first.span().byte_range().start..second.span().byte_range().end;
            tokens.next();
            return Ok((separator, tokens.collect()));
        }
    }
    Err(())
}

pub(super) fn parse_with_separator(content: &str) -> Result<(Range<usize>, GrammarArgs), ()> {
    let tokens = TokenStream::from_str(content).map_err(|_| ())?;
    let (separator, grammar) = split_stream(tokens)?;
    Ok((separator, Grammar::parse_args(grammar).map_err(|_| ())?))
}

pub(super) fn parse_args(content: &str) -> Result<GrammarArgs, ()> {
    parse_with_separator(content).map(|(_, args)| args)
}

/// Type resolution assumes a token type exists. Keep other partially
/// entered directives usable for editing, even before full validation.
pub(super) fn resolve_grammar(args: &GrammarArgs) -> Option<Grammar> {
    if args.token_typename.is_empty() {
        return None;
    }
    Grammar::from_grammar_args(args.clone()).ok()
}

/// Owned facts from one parse. Keep byte offsets until a request needs UTF-16
/// positions. Never retain a token stream or span across requests.
#[derive(Default)]
pub(super) struct SymbolIndex {
    definitions: Vec<Option<Range<usize>>>,
    occurrences: Vec<Occurrence>,
    pub terminals: HashSet<String>,
    pub nonterminals: HashSet<String>,
    pub patterns: PatternSpans,
}

#[derive(Default)]
pub(super) struct PatternSpans {
    pub counts: HashSet<usize>,
    pub trailing: HashSet<usize>,
}

struct Occurrence {
    range: Range<usize>,
    symbol: usize,
    // Local bindings and diagnostic names allow jumping to a namesake,
    // but are neither reference targets nor references.
    lookup_only: bool,
}

impl SymbolIndex {
    pub fn new(args: &GrammarArgs) -> Self {
        let mut index = Self::default();
        let mut symbols = HashMap::new();
        // The first declaration wins, with rules before tokens and precedence
        // last. The recovery symbol can be referenced without a declaration.
        let rules = args.rules.iter().map(|r| &r.name);
        let terminals = args.terminals.iter().map(|(t, _)| t);
        let precedence = args.precedences.iter().flat_map(|(_, _, items)| items);
        index
            .nonterminals
            .extend(rules.clone().map(|r| r.value().clone()));
        index
            .terminals
            .extend(terminals.clone().map(|t| t.value().clone()));
        index
            .terminals
            .extend(precedence.clone().map(ToString::to_string));
        let precedence = precedence.filter_map(|item| match item {
            IdentOrLiteral::Ident(ident) => Some(ident),
            _ => None,
        });
        for ident in rules.chain(terminals).chain(precedence.clone()) {
            let id = symbols.len();
            symbols
                .entry(ident.value().as_str())
                .or_insert((id, Some(ident.location())));
        }
        let id = symbols.len();
        symbols.entry("error").or_insert((id, None));
        index.definitions.resize(symbols.len(), None);

        // Preserve AST traversal order in Find References, including across
        // multiple declarations and nested patterns.
        let mut record = |ident: &Located<String>, lookup_only| {
            if let Some(&(symbol, definition)) = symbols.get(ident.value().as_str())
                && let Some(range) = args.span_manager.get_byterange(&ident.location())
            {
                // Resolve each declaration span only once.
                if definition == Some(ident.location()) {
                    index.definitions[symbol] = Some(range.clone());
                }
                index.occurrences.push(Occurrence {
                    range,
                    symbol,
                    lookup_only,
                });
            }
        };
        for (target, _) in &args.merges {
            record(target, false);
        }
        for start in &args.start_rule_name {
            record(start, false);
        }
        for (terminal, _) in &args.terminals {
            record(terminal, false);
        }
        for ident in precedence {
            record(ident, false);
        }
        for (name, _) in &args.allowed_diagnostics {
            record(name, true);
        }
        let mut stack = Vec::new();
        for rule in &args.rules {
            record(&rule.name, false);
            for production in &rule.rule_lines {
                for (binding, pattern) in &production.tokens {
                    if let Some(binding) = binding {
                        record(binding, true);
                    }
                    index
                        .patterns
                        .collect(args, pattern, &mut stack, &mut record);
                }
                for prec in &production.precs {
                    if let PrecDPrecArgs::Prec(IdentOrLiteral::Ident(ident)) = prec {
                        record(ident, false);
                    }
                }
            }
        }
        index.occurrences.shrink_to_fit();
        index
    }

    pub fn definition(&self, offset: usize) -> Option<Range<usize>> {
        let clicked = self
            .occurrences
            .iter()
            .find(|o| o.range.contains(&offset))?;
        self.definitions[clicked.symbol].clone()
    }

    pub fn references(&self, offset: usize) -> Option<impl Iterator<Item = Range<usize>>> {
        let clicked = self
            .occurrences
            .iter()
            .find(|o| !o.lookup_only && o.range.contains(&offset))?;
        Some(
            self.occurrences
                .iter()
                .filter(move |o| !o.lookup_only && o.symbol == clicked.symbol)
                .map(|o| o.range.clone()),
        )
    }
}

impl PatternSpans {
    /// Record nested identifiers and contextual syntax in the same walk.
    fn collect<'a>(
        &mut self,
        args: &GrammarArgs,
        pattern: &'a PatternArgs,
        stack: &mut Vec<&'a PatternArgs>,
        record: &mut impl FnMut(&Located<String>, bool),
    ) {
        stack.push(pattern);
        while let Some(pattern) = stack.pop() {
            match pattern {
                PatternArgs::Ident(ident) => record(ident, false),
                PatternArgs::TerminalSet(set) => {
                    for item in &set.items {
                        match item {
                            TerminalSetItem::Terminal(ident) => record(ident, false),
                            TerminalSetItem::Range(first, last) => {
                                record(first, false);
                                record(last, false);
                            }
                            _ => {}
                        }
                    }
                }
                PatternArgs::Counted { op_location, .. } => {
                    if let Some(range) = args.span_manager.get_byterange(op_location) {
                        self.counts.insert(range.start);
                    }
                }
                PatternArgs::Sep {
                    trailing: Some(location),
                    ..
                } => {
                    if let Some(range) = args.span_manager.get_byterange(location) {
                        self.trailing.insert(range.start);
                    }
                }
                _ => {}
            }
            stack.extend(super::hover::pattern_children(pattern).into_iter().rev());
        }
    }
}
