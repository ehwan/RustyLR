use super::grammar::{SymbolIndex, split_stream};
use super::position::{Source, ends_line, utf16_len};
use lsp_types::{SemanticToken, SemanticTokens};
use proc_macro2::{Delimiter, TokenStream, TokenTree};
use rusty_lr_parser::grammar::Grammar;
use std::collections::HashSet;
use std::ops::Range;
use std::str::FromStr;

#[derive(Debug, Clone, PartialEq, Eq)]
struct RawSemanticToken {
    range: Range<usize>,
    token_type: u32,
}

#[cfg(test)]
pub(super) fn semantic_tokens(content: &str) -> Option<SemanticTokens> {
    semantic_tokens_in(&Source::new(content))
}

pub(super) fn semantic_tokens_in(source: &Source) -> Option<SemanticTokens> {
    let content = source.text();
    let stream = TokenStream::from_str(content).ok()?;
    let section = split_stream(stream.clone())
        .ok()
        .map(|(_, grammar)| grammar);
    let tokens: Vec<_> = section.clone().unwrap_or(stream).into_iter().collect();
    // Keep the lexical fallback even when parsing recovered only part of a file.
    let (mut terminals, non_terminals) = collect_names(&tokens);
    let symbols = source.symbols_with(|| Grammar::parse_args(section?).ok());
    terminals.insert("error".to_string());

    let mut raw_tokens = Vec::new();
    traverse_tokens(
        tokens,
        false,
        false,
        &terminals,
        &non_terminals,
        symbols,
        &mut raw_tokens,
    );

    raw_tokens.sort_by_key(|t| (t.range.start, t.range.end));
    Some(SemanticTokens {
        result_id: None,
        data: encode(content, raw_tokens),
    })
}

/// LSP deltas are relative to the previous token's start. Carry its width
/// forward, then scan only the gap, even on long non-ASCII lines.
fn encode(content: &str, tokens: Vec<RawSemanticToken>) -> Vec<SemanticToken> {
    let mut data = Vec::with_capacity(tokens.len());
    let mut previous_end = 0;
    let mut previous_length = 0;
    for token in tokens {
        let Range { start, end } = token.range;
        let Some(text) = content.get(start..end) else {
            continue;
        };
        // proc_macro2 synthesizes a doc attribute whose identifiers span
        // the entire comment. Never color it as a binding.
        if start < previous_end
            || text.is_empty()
            || text.starts_with("//")
            || text.starts_with("/*")
            || text.contains(['\r', '\n'])
        {
            continue;
        }
        let mut delta_line = 0;
        let mut delta_start = previous_length;
        let gap = &content[previous_end..start];
        for (i, ch) in gap.char_indices() {
            if ends_line(gap, i) {
                delta_line += 1;
                delta_start = 0;
            } else {
                delta_start += ch.len_utf16() as u32;
            }
        }

        let length = utf16_len(text);
        data.push(SemanticToken {
            delta_line,
            delta_start,
            length,
            token_type: token.token_type,
            token_modifiers_bitset: 0,
        });
        previous_end = end;
        previous_length = length;
    }
    data
}

/// Helper to scan top-level tokens in the grammar section to extract terminal/non-terminal declarations.
fn collect_names(tokens: &[TokenTree]) -> (HashSet<String>, HashSet<String>) {
    let mut terminals = HashSet::new();
    let mut non_terminals = HashSet::new();
    let mut iter = tokens.iter().peekable();

    while let Some(token) = iter.next() {
        match token {
            TokenTree::Punct(punct) if punct.as_char() == '%' => {
                if let Some(TokenTree::Ident(ident)) = iter.peek() {
                    let directive = ident.to_string();
                    if directive == "token" {
                        iter.next(); // consume "token"
                        if let Some(TokenTree::Ident(term_name)) = iter.peek() {
                            terminals.insert(term_name.to_string());
                        }
                    } else if directive == "left"
                        || directive == "right"
                        || directive == "precedence"
                    {
                        iter.next(); // consume directive keyword
                        while let Some(next_token) = iter.peek() {
                            match next_token {
                                TokenTree::Punct(p) if p.as_char() == ';' => {
                                    iter.next();
                                    break;
                                }
                                TokenTree::Ident(id) => {
                                    terminals.insert(id.to_string());
                                    iter.next();
                                }
                                TokenTree::Literal(lit) => {
                                    terminals.insert(lit.to_string());
                                    iter.next();
                                }
                                TokenTree::Punct(_) => {
                                    iter.next();
                                }
                                _ => {
                                    iter.next();
                                }
                            }
                        }
                    }
                }
            }
            TokenTree::Ident(ident) => {
                // A rule may have a result type. A path such as Token::Num
                // in a terminal declaration does not declare a rule.
                let mut rest = iter.clone();
                rest.next_if(
                    |t| matches!(t, TokenTree::Group(g) if g.delimiter() == Delimiter::Parenthesis),
                );
                if matches!(rest.next(), Some(TokenTree::Punct(p)) if p.as_char() == ':')
                    && !matches!(rest.peek(), Some(TokenTree::Punct(p)) if p.as_char() == ':')
                {
                    non_terminals.insert(ident.to_string());
                }
            }
            _ => {}
        }
    }

    (terminals, non_terminals)
}

/// Recursive traversal of the token stream.
fn traverse_tokens(
    tokens: Vec<TokenTree>,
    in_merge: bool,
    in_action: bool,
    terminals: &HashSet<String>,
    non_terminals: &HashSet<String>,
    symbols: &SymbolIndex,
    raw_tokens: &mut Vec<RawSemanticToken>,
) {
    let mut merge_directive = false;
    let eof_target =
        !in_action && matches!(tokens.as_slice(), [TokenTree::Punct(p)] if p.as_char() == '$');
    let mut iter = tokens.into_iter().peekable();

    while let Some(token) = iter.next() {
        match token {
            TokenTree::Group(group) => {
                let delimiter = group.delimiter();
                if delimiter == Delimiter::Brace
                    && symbols
                        .patterns
                        .counts
                        .contains(&group.span().byte_range().start)
                {
                    for token in group.stream() {
                        if let TokenTree::Literal(number) = token {
                            raw_tokens.push(RawSemanticToken {
                                range: number.span().byte_range(),
                                token_type: 6,
                            });
                        }
                    }
                    continue;
                }
                let sub_in_action = in_action || delimiter == Delimiter::Brace;
                let sub_tokens: Vec<TokenTree> = group.stream().into_iter().collect();
                traverse_tokens(
                    sub_tokens,
                    in_merge || merge_directive,
                    sub_in_action,
                    terminals,
                    non_terminals,
                    symbols,
                    raw_tokens,
                );
            }
            TokenTree::Punct(punct) => {
                let ch = punct.as_char();
                let range = punct.span().byte_range();
                match ch {
                    ';' => merge_directive = false,
                    '%' if !in_action => {
                        let Some(TokenTree::Ident(name)) = iter.peek() else {
                            continue;
                        };
                        push_pair(raw_tokens, range, name.span().byte_range(), 2);
                        merge_directive = name == "merge";
                        let policy = name == "deny";
                        let optimize = name == "optimize";
                        iter.next();
                        if let Some(TokenTree::Ident(operand)) = iter.peek()
                            && ((policy && (operand == "conflicts" || operand == "ambiguity"))
                                || (optimize
                                    && operand
                                        .to_string()
                                        .parse::<rusty_lr_parser::Optimization>()
                                        .is_ok()))
                        {
                            raw_tokens.push(RawSemanticToken {
                                range: operand.span().byte_range(),
                                token_type: 2,
                            });
                            iter.next();
                        }
                    }
                    '$' | '@' => {
                        let token_type = match ch {
                            '@' => 5,
                            _ if eof_target => 0,
                            _ => 4,
                        };
                        let suffix = match iter.peek() {
                            Some(TokenTree::Ident(id)) => Some(id.span()),
                            Some(TokenTree::Literal(lit))
                                if lit.to_string().bytes().all(|b| b.is_ascii_digit()) =>
                            {
                                Some(lit.span())
                            }
                            Some(TokenTree::Punct(p)) if p.as_char() == '$' => Some(p.span()),
                            _ => None,
                        };
                        if let Some(span) = suffix {
                            push_pair(raw_tokens, range, span.byte_range(), token_type);
                            iter.next();
                        } else {
                            raw_tokens.push(RawSemanticToken { range, token_type });
                        }
                    }
                    _ => {}
                }
            }
            TokenTree::Ident(ident) => {
                let name = ident.to_string();
                let token_type = if in_action {
                    if name == "lookahead"
                        || name == "allocator"
                        || (!in_merge && name == "data")
                        || (in_merge
                            && matches!(name.as_str(), "lhs" | "rhs" | "lhs_data" | "rhs_data"))
                    {
                        3
                    } else {
                        continue;
                    }
                } else if matches!(iter.peek(), Some(TokenTree::Punct(p)) if p.as_char() == '=') {
                    3
                } else if symbols
                    .patterns
                    .trailing
                    .contains(&ident.span().byte_range().start)
                {
                    2
                } else if terminals.contains(&name) || symbols.terminals.contains(&name) {
                    0
                } else if non_terminals.contains(&name) || symbols.nonterminals.contains(&name) {
                    1
                } else {
                    continue;
                };
                raw_tokens.push(RawSemanticToken {
                    range: ident.span().byte_range(),
                    token_type,
                });
            }
            _ => {}
        }
    }
}

/// The token stream omits whitespace and comments. Color both pieces of a
/// directive or substitution without coloring any intervening source text.
fn push_pair(
    tokens: &mut Vec<RawSemanticToken>,
    prefix: Range<usize>,
    suffix: Range<usize>,
    token_type: u32,
) {
    if prefix.end == suffix.start {
        tokens.push(RawSemanticToken {
            range: prefix.start..suffix.end,
            token_type,
        });
    } else {
        tokens.push(RawSemanticToken {
            range: prefix,
            token_type,
        });
        tokens.push(RawSemanticToken {
            range: suffix,
            token_type,
        });
    }
}
