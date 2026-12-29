use proc_macro2::{Spacing, TokenStream, TokenTree};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::{
    GrammarArgs, IdentOrLiteral, Located, PatternArgs, PrecDPrecArgs, TerminalSetItem,
};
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

#[derive(Clone, Copy)]
pub(super) enum IdentifierScope {
    /// Definition lookup also accepts local bindings and diagnostic names.
    DefinitionLookup,
    /// References exclude local bindings and diagnostic names, even when names coincide.
    SymbolReferences,
}

/// Collects identifiers in AST traversal order without copying their names or locations.
pub(super) fn collect_identifiers(
    args: &GrammarArgs,
    scope: IdentifierScope,
) -> Vec<&Located<String>> {
    let mut collected = Vec::new();

    collected.extend(args.merges.iter().map(|(target, _)| target));
    for start_name in &args.start_rule_name {
        collected.push(start_name);
    }

    for (terminal, _) in &args.terminals {
        collected.push(terminal);
    }

    for (_, _, items) in &args.precedences {
        for item in items {
            if let IdentOrLiteral::Ident(ident) = item {
                collected.push(ident);
            }
        }
    }

    if matches!(scope, IdentifierScope::DefinitionLookup) {
        for (allow_name, _) in &args.allowed_diagnostics {
            collected.push(allow_name);
        }
    }

    for nonterminal in &args.rules {
        collected.push(&nonterminal.name);
        for production in &nonterminal.rule_lines {
            for (binding, pattern) in &production.tokens {
                if matches!(scope, IdentifierScope::DefinitionLookup) {
                    if let Some(identifier) = binding {
                        collected.push(identifier);
                    }
                }
                collect_pattern_identifiers(pattern, &mut collected);
            }
            for prec in &production.precs {
                if let PrecDPrecArgs::Prec(IdentOrLiteral::Ident(ident)) = prec {
                    collected.push(ident);
                }
            }
        }
    }

    collected
}

fn collect_pattern_identifiers<'a>(
    pattern: &'a PatternArgs,
    collected: &mut Vec<&'a Located<String>>,
) {
    match pattern {
        PatternArgs::Ident(ident) => {
            collected.push(ident);
        }
        PatternArgs::Plus { base, .. }
        | PatternArgs::Counted { base, .. }
        | PatternArgs::Star { base, .. }
        | PatternArgs::Question { base, .. }
        | PatternArgs::Exclamation { base, .. } => {
            collect_pattern_identifiers(base, collected);
        }
        PatternArgs::TerminalSet(ts) => {
            for item in &ts.items {
                match item {
                    TerminalSetItem::Terminal(ident) => {
                        collected.push(ident);
                    }
                    TerminalSetItem::Range(first, last) => {
                        collected.push(first);
                        collected.push(last);
                    }
                    _ => {}
                }
            }
        }
        PatternArgs::Group { alternatives, .. } => {
            for alt in alternatives {
                for pat in alt {
                    collect_pattern_identifiers(pat, collected);
                }
            }
        }
        PatternArgs::Minus { base, exclude } => {
            collect_pattern_identifiers(base, collected);
            collect_pattern_identifiers(exclude, collected);
        }
        PatternArgs::Sep {
            base, delimiter, ..
        } => {
            collect_pattern_identifiers(base, collected);
            collect_pattern_identifiers(delimiter, collected);
        }
        PatternArgs::Byte(_)
        | PatternArgs::ByteString(_)
        | PatternArgs::Char(_)
        | PatternArgs::String(_) => {}
    }
}

pub(super) fn identifier_at_offset<'a>(
    args: &GrammarArgs,
    identifiers: &[&'a Located<String>],
    offset: usize,
) -> Option<&'a Located<String>> {
    identifiers.iter().copied().find(|ident| {
        args.span_manager
            .get_byterange(&ident.location())
            .is_some_and(|range| range.contains(&offset))
    })
}

/// Nonterminal and terminal declarations take priority over precedence declarations.
pub(super) fn symbol_definition<'a>(
    args: &'a GrammarArgs,
    name: &str,
) -> Option<&'a Located<String>> {
    let nonterminals = args.rules.iter().map(|nonterminal| &nonterminal.name);
    let terminals = args.terminals.iter().map(|(name, _)| name);
    let precedence_symbols = args
        .precedences
        .iter()
        .flat_map(|(_, _, items)| items)
        .filter_map(|item| match item {
            IdentOrLiteral::Ident(ident) => Some(ident),
            IdentOrLiteral::Byte(_) | IdentOrLiteral::Char(_) => None,
        });

    nonterminals
        .chain(terminals)
        .chain(precedence_symbols)
        .find(|ident| ident.value() == name)
}
