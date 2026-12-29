use lsp_types::TextEdit;
use proc_macro2::{TokenStream, TokenTree};
use rusty_lr_parser::{GrammarArgs, PatternArgs};
use std::ops::Range;

use super::position::Source;

const RULE_INDENT: &str = "    ";
const ACTION_INNER_INDENT: &str = "        ";

#[cfg(test)]
pub(super) fn formatting(content: &str) -> Vec<TextEdit> {
    formatting_in(&Source::new(content))
}

pub(super) fn formatting_in(source: &Source) -> Vec<TextEdit> {
    let content = source.text();
    let Ok((separator, args)) = super::grammar::parse_with_separator(content) else {
        return Vec::new();
    };

    let mut edits = Vec::new();
    edits.extend(directive_edits_in(source, separator.end));
    edits.extend(rule_edits(&args, source));
    edits
}

#[cfg(test)]
pub(super) fn directive_edits(content: &str) -> Vec<TextEdit> {
    let (separator, _) = super::grammar::split_stream(content.parse().unwrap()).unwrap();
    directive_edits_in(&Source::new(content), separator.end)
}

fn directive_edits_in(source: &Source, grammar_start: usize) -> Vec<TextEdit> {
    let content = source.text();

    let comments = comment_ranges(content);
    let mut edits = Vec::new();
    let mut number = source.line_number(grammar_start) + 1;
    while let Some(line) = source.line(number) {
        number += 1;
        let prefix = &content[line.clone()];
        let directive = prefix.trim_start();
        if !directive.starts_with('%') {
            continue;
        }
        let start = line.end - directive.len();
        if let Some((end, new_text)) = format_directive_block(source, line.start, start, &comments)
        {
            edits.push(TextEdit {
                range: source.range(line.start..end),
                new_text,
            });
            number = source.line_number(end) + 1;
        }
    }
    edits
}

fn format_directive_block(
    source: &Source,
    line_start: usize,
    start: usize,
    comments: &[Range<usize>],
) -> Option<(usize, String)> {
    let content = source.text();
    let semicolon = find_directive_semicolon(content, start)?;
    if range_has_comment(comments, start..semicolon) {
        return None;
    }

    let range_end = source.line(source.line_number(semicolon))?.end;
    let directive = &content[start..semicolon];
    let trailing = content[semicolon + 1..range_end].trim_end();
    let mut formatted = normalize_directive_spacing(directive);
    formatted.push(';');
    if !trailing.is_empty() {
        formatted.push_str(trailing);
    }

    (formatted != content[line_start..range_end]).then_some((range_end, formatted))
}

fn normalize_directive_spacing(directive: &str) -> String {
    let mut result = String::new();
    let mut pending_space = false;
    let trimmed = directive.trim();
    let mut chars = trimmed.char_indices();
    let mut quote = None;
    let mut escaped = false;

    while let Some((idx, ch)) = chars.next() {
        if let Some(quote_ch) = quote {
            result.push(ch);
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == quote_ch {
                quote = None;
            }
            continue;
        }

        if ch == '"' || (ch == '\'' && is_single_quote_literal_start(trimmed, idx)) {
            if pending_space && !result.is_empty() {
                result.push(' ');
                pending_space = false;
            }
            result.push(ch);
            quote = Some(ch);
        } else if ch.is_whitespace() {
            pending_space = true;
        } else {
            if pending_space && !result.is_empty() {
                result.push(' ');
                pending_space = false;
            }
            result.push(ch);
        }
    }

    result
}

fn find_directive_semicolon(content: &str, start: usize) -> Option<usize> {
    let mut quote = None;
    let mut escaped = false;
    let mut paren_depth = 0usize;
    let mut bracket_depth = 0usize;
    let mut brace_depth = 0usize;

    let remaining = &content[start..];
    let mut iter = remaining.char_indices().peekable();
    while let Some((relative_idx, ch)) = iter.next() {
        if let Some(quote_ch) = quote {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == quote_ch {
                quote = None;
            }
            continue;
        }

        match ch {
            '"' => quote = Some(ch),
            '\'' if is_single_quote_literal_start(remaining, relative_idx) => quote = Some(ch),
            '/' => match iter.peek().copied() {
                Some((_, '/')) => {
                    iter.next();
                    while let Some((_, next_ch)) = iter.peek() {
                        if *next_ch == '\n' {
                            break;
                        }
                        iter.next();
                    }
                }
                Some((_, '*')) => {
                    iter.next();
                    while let Some((_, next_ch)) = iter.next() {
                        if next_ch == '*' {
                            if let Some((_, '/')) = iter.peek() {
                                iter.next();
                                break;
                            }
                        }
                    }
                }
                _ => {}
            },
            '(' => paren_depth += 1,
            ')' => paren_depth = paren_depth.saturating_sub(1),
            '[' => bracket_depth += 1,
            ']' => bracket_depth = bracket_depth.saturating_sub(1),
            '{' => brace_depth += 1,
            '}' => brace_depth = brace_depth.saturating_sub(1),
            ';' if paren_depth == 0 && bracket_depth == 0 && brace_depth == 0 => {
                return Some(start + relative_idx);
            }
            _ => {}
        }
    }
    None
}

fn is_single_quote_literal_start(text: &str, quote_idx: usize) -> bool {
    let mut escaped = false;
    for (relative_idx, ch) in text[quote_idx + 1..].char_indices() {
        if ch == '\n' || ch == '\r' {
            return false;
        }

        if escaped {
            escaped = false;
            continue;
        }
        if ch == '\\' {
            escaped = true;
            continue;
        }
        if ch == '\'' {
            let close_end = quote_idx + 1 + relative_idx + ch.len_utf8();
            return match text[close_end..].chars().next() {
                Some(next) => !matches!(next, '_' | 'a'..='z' | 'A'..='Z' | '0'..='9'),
                None => true,
            };
        }
    }

    false
}

fn rule_edits(args: &GrammarArgs, source: &Source) -> Vec<TextEdit> {
    let content = source.text();
    let newline = source.line_ending();
    let comments = comment_ranges(content);
    args.rules
        .iter()
        .filter_map(|rule| {
            let rule_start = args
                .span_manager
                .get_byterange(&rule.name.location())?
                .start;
            let start = source.line(source.line_number(rule_start))?.start;
            // Each edit replaces complete lines. Skip a rule if either
            // boundary would also replace another rule or directive.
            if !content[start..rule_start].trim().is_empty() {
                return None;
            }
            let end = rule_block_end(args, source, rule)?;
            let first_separator = rule.rule_lines.first().and_then(|line| {
                args.span_manager
                    .get_byterange(&line.separator_location)
                    .map(|range| range.start)
            })?;
            let header = content[start..first_separator.min(content.len())].trim();

            let mut formatted = String::new();
            formatted.push_str(header);
            for (line_idx, line) in rule.rule_lines.iter().enumerate() {
                let tokens = line_tokens_text(args, content, line);
                let modifiers = line_modifiers_text(args, content, rule, line_idx);
                let action = line
                    .reduce_action
                    .as_ref()
                    .and_then(|action| token_stream_text(content, action));

                formatted.push_str(newline);
                formatted.push_str(RULE_INDENT);
                formatted.push(if line_idx == 0 { ':' } else { '|' });
                if !tokens.is_empty() {
                    formatted.push(' ');
                    formatted.push_str(&tokens);
                }
                if !modifiers.is_empty() {
                    formatted.push(' ');
                    formatted.push_str(&modifiers);
                }
                if let Some(action) = action {
                    formatted.push(' ');
                    formatted.push_str(&format_reduce_action(&action, newline));
                }
            }
            formatted.push_str(newline);
            formatted.push_str(RULE_INDENT);
            formatted.push(';');

            let action_ranges = rule
                .rule_lines
                .iter()
                .filter_map(|line| line.reduce_action.as_ref().and_then(token_stream_range))
                .collect::<Vec<_>>();
            if formatted == content[start..end]
                || has_comment_outside_ranges(&comments, start..end, &action_ranges)
            {
                return None;
            }

            Some(TextEdit {
                range: source.range(start..end),
                new_text: formatted,
            })
        })
        .collect()
}

pub(super) fn format_reduce_action(action: &str, newline: &str) -> String {
    let trimmed = action.trim();
    if !trimmed.contains(['\r', '\n']) {
        return trimmed.to_string();
    }

    let normalized = trimmed.replace("\r\n", "\n").replace('\r', "\n");
    let lines = normalized.lines().collect::<Vec<_>>();
    let last_non_empty = lines.iter().rposition(|line| !line.trim().is_empty());
    let body_indent = lines
        .iter()
        .enumerate()
        .filter(|(idx, line)| *idx != 0 && Some(*idx) != last_non_empty && !line.trim().is_empty())
        .map(|(_, line)| leading_indent_len(line))
        .min()
        .unwrap_or(0);

    lines
        .iter()
        .enumerate()
        .map(|(idx, line)| {
            if idx == 0 {
                line.trim_end().to_string()
            } else if line.trim().is_empty() {
                String::new()
            } else if Some(idx) == last_non_empty && line.trim_start().starts_with('}') {
                format!("{RULE_INDENT}{}", line.trim_start())
            } else {
                format!("{ACTION_INNER_INDENT}{}", strip_indent(line, body_indent))
            }
        })
        .collect::<Vec<_>>()
        .join(newline)
}

fn leading_indent_len(line: &str) -> usize {
    line.char_indices()
        .find_map(|(idx, ch)| (!matches!(ch, ' ' | '\t')).then_some(idx))
        .unwrap_or(line.len())
}

fn strip_indent(line: &str, indent: usize) -> &str {
    if leading_indent_len(line) >= indent {
        &line[indent..]
    } else {
        line.trim_start()
    }
}

fn comment_ranges(content: &str) -> Vec<Range<usize>> {
    let mut ranges = Vec::new();
    let mut iter = content.char_indices().peekable();
    let mut quote = None;
    let mut escaped = false;

    while let Some((idx, ch)) = iter.next() {
        if let Some(quote_ch) = quote {
            if escaped {
                escaped = false;
            } else if ch == '\\' {
                escaped = true;
            } else if ch == quote_ch {
                quote = None;
            }
            continue;
        }

        match ch {
            '"' => quote = Some(ch),
            '\'' if is_single_quote_literal_start(content, idx) => quote = Some(ch),
            '/' => match iter.peek().copied() {
                Some((next_idx, '/')) => {
                    iter.next();
                    // Rust line comments end at LF, even though LSP also
                    // counts a bare CR as a line break for positions.
                    let end = content[next_idx + 1..]
                        .find('\n')
                        .map_or(content.len(), |line_end| next_idx + 1 + line_end);
                    ranges.push(idx..end);
                    while let Some((comment_idx, _)) = iter.peek().copied() {
                        if comment_idx >= end {
                            break;
                        }
                        iter.next();
                    }
                }
                Some((_, '*')) => {
                    iter.next();
                    let end = content[idx + 2..]
                        .find("*/")
                        .map_or(content.len(), |comment_end| idx + 2 + comment_end + 2);
                    ranges.push(idx..end);
                    while let Some((comment_idx, _)) = iter.peek().copied() {
                        if comment_idx >= end {
                            break;
                        }
                        iter.next();
                    }
                }
                _ => {}
            },
            _ => {}
        }
    }

    ranges
}

fn range_has_comment(comments: &[Range<usize>], range: Range<usize>) -> bool {
    comments
        .iter()
        .any(|comment| ranges_overlap(comment, &range))
}

fn has_comment_outside_ranges(
    comments: &[Range<usize>],
    outer: Range<usize>,
    allowed: &[Range<usize>],
) -> bool {
    comments
        .iter()
        .filter(|comment| ranges_overlap(comment, &outer))
        .any(|comment| {
            !allowed
                .iter()
                .any(|allowed_range| range_contains(allowed_range, comment))
        })
}

fn ranges_overlap(left: &Range<usize>, right: &Range<usize>) -> bool {
    left.start < right.end && right.start < left.end
}

fn range_contains(outer: &Range<usize>, inner: &Range<usize>) -> bool {
    outer.start <= inner.start && inner.end <= outer.end
}

fn line_tokens_text(
    args: &GrammarArgs,
    content: &str,
    line: &rusty_lr_parser::RuleLineArgs,
) -> String {
    line.tokens
        .iter()
        .map(|(mapped_name, pattern)| {
            let start = mapped_name
                .as_ref()
                .and_then(|name| {
                    args.span_manager
                        .get_byterange(&name.location())
                        .map(|range| range.start)
                })
                .unwrap_or_else(|| pattern_start(args, pattern));
            let end = pattern_end(args, pattern);
            content[start.min(content.len())..end.min(content.len())]
                .trim()
                .to_string()
        })
        .collect::<Vec<_>>()
        .join(" ")
}

fn line_modifiers_text(
    args: &GrammarArgs,
    content: &str,
    rule: &rusty_lr_parser::RuleDefArgs,
    line_idx: usize,
) -> String {
    let line = &rule.rule_lines[line_idx];
    let start = line
        .tokens
        .iter()
        .map(|(_, pattern)| pattern_end(args, pattern))
        .max()
        .unwrap_or_else(|| {
            args.span_manager
                .get_byterange(&line.separator_location)
                .map_or(0, |range| range.end)
        });
    let end = line
        .reduce_action
        .as_ref()
        .and_then(|action| token_stream_range(action).map(|range| range.start))
        .unwrap_or_else(|| rule_line_end(args, content, rule, line_idx));

    content[start.min(content.len())..end.min(content.len())]
        .trim()
        .to_string()
}

fn rule_block_end(
    args: &GrammarArgs,
    source: &Source,
    rule: &rusty_lr_parser::RuleDefArgs,
) -> Option<usize> {
    let content = source.text();
    let last_line_idx = rule.rule_lines.len().checked_sub(1)?;
    let end_hint = rule_line_end(args, content, rule, last_line_idx);
    let semicolon = content[end_hint.min(content.len())..].find(';')?;
    let after = end_hint + semicolon + 1;
    let end = source.line(source.line_number(after))?.end;
    content[after..end].trim().is_empty().then_some(end)
}

fn rule_line_end(
    args: &GrammarArgs,
    content: &str,
    rule: &rusty_lr_parser::RuleDefArgs,
    line_idx: usize,
) -> usize {
    if let Some(next_line) = rule.rule_lines.get(line_idx + 1) {
        return args
            .span_manager
            .get_byterange(&next_line.separator_location)
            .map_or(content.len(), |range| range.start);
    }

    let mut end = args
        .span_manager
        .get_byterange(&rule.name.location())
        .map_or(0, |range| range.end);
    for (_, pattern) in &rule.rule_lines[line_idx].tokens {
        end = end.max(pattern_end(args, pattern));
    }
    if let Some(action) = &rule.rule_lines[line_idx].reduce_action {
        if let Some(range) = token_stream_range(action) {
            end = end.max(range.end);
        }
    }

    content[end.min(content.len())..]
        .find(';')
        .map_or(content.len(), |semi| end + semi)
}

fn pattern_end(args: &GrammarArgs, pattern: &PatternArgs) -> usize {
    match pattern {
        PatternArgs::Ident(ident) => args
            .span_manager
            .get_byterange(&ident.location())
            .map_or(0, |range| range.end),
        PatternArgs::Plus {
            base, op_location, ..
        }
        | PatternArgs::Counted {
            base, op_location, ..
        }
        | PatternArgs::Star {
            base, op_location, ..
        }
        | PatternArgs::Question {
            base, op_location, ..
        }
        | PatternArgs::Exclamation { base, op_location } => pattern_end(args, base).max(
            args.span_manager
                .get_byterange(op_location)
                .map_or(0, |range| range.end),
        ),
        PatternArgs::TerminalSet(set) => args
            .span_manager
            .get_byterange(&set.location())
            .map_or(0, |range| range.end),
        PatternArgs::Group {
            alternatives,
            close_location,
            ..
        } => alternatives
            .iter()
            .flatten()
            .map(|pattern| pattern_end(args, pattern))
            .max()
            .unwrap_or(0)
            .max(
                args.span_manager
                    .get_byterange(close_location)
                    .map_or(0, |range| range.end),
            ),
        PatternArgs::Byte(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.end),
        PatternArgs::ByteString(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.end),
        PatternArgs::Char(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.end),
        PatternArgs::String(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.end),
        PatternArgs::Minus { base, exclude } => {
            pattern_end(args, base).max(pattern_end(args, exclude))
        }
        PatternArgs::Sep {
            base,
            delimiter,
            location,
            ..
        } => pattern_end(args, base)
            .max(pattern_end(args, delimiter))
            .max(
                args.span_manager
                    .get_byterange(location)
                    .map_or(0, |range| range.end),
            ),
    }
}

fn pattern_start(args: &GrammarArgs, pattern: &PatternArgs) -> usize {
    match pattern {
        PatternArgs::Ident(ident) => args
            .span_manager
            .get_byterange(&ident.location())
            .map_or(0, |range| range.start),
        PatternArgs::Plus { base, .. }
        | PatternArgs::Counted { base, .. }
        | PatternArgs::Star { base, .. }
        | PatternArgs::Question { base, .. }
        | PatternArgs::Exclamation { base, .. } => pattern_start(args, base),
        PatternArgs::TerminalSet(set) => args
            .span_manager
            .get_byterange(&set.location())
            .map_or(0, |range| range.start),
        PatternArgs::Group { open_location, .. } => args
            .span_manager
            .get_byterange(open_location)
            .map_or(0, |range| range.start),
        PatternArgs::Byte(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.start),
        PatternArgs::ByteString(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.start),
        PatternArgs::Char(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.start),
        PatternArgs::String(lit) => args
            .span_manager
            .get_byterange(&lit.location())
            .map_or(0, |range| range.start),
        PatternArgs::Minus { base, .. } => pattern_start(args, base),
        PatternArgs::Sep { location, .. } => args
            .span_manager
            .get_byterange(location)
            .map_or(0, |range| range.start),
    }
}

fn token_stream_text(content: &str, stream: &TokenStream) -> Option<String> {
    let range = token_stream_range(stream)?;
    content
        .get(range.start.min(content.len())..range.end.min(content.len()))
        .map(str::trim)
        .filter(|text| !text.is_empty())
        .map(str::to_string)
}

fn token_stream_range(stream: &TokenStream) -> Option<std::ops::Range<usize>> {
    let mut start = usize::MAX;
    let mut end = 0;
    for token in stream.clone() {
        let range = token_tree_range(token);
        start = start.min(range.start);
        end = end.max(range.end);
    }
    if start == usize::MAX {
        None
    } else {
        Some(start..end)
    }
}

fn token_tree_range(token: TokenTree) -> std::ops::Range<usize> {
    match token {
        TokenTree::Group(group) => {
            let open = group.span_open().byte_range();
            let close = group.span_close().byte_range();
            let inner = token_stream_range(&group.stream());
            let start = inner
                .as_ref()
                .map_or(open.start, |range| range.start)
                .min(open.start);
            let end = inner
                .as_ref()
                .map_or(close.end, |range| range.end)
                .max(close.end);
            start..end
        }
        TokenTree::Ident(ident) => ident.span().byte_range(),
        TokenTree::Punct(punct) => punct.span().byte_range(),
        TokenTree::Literal(lit) => lit.span().byte_range(),
    }
}
