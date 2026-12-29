use lsp_types::TextEdit;
use proc_macro2::TokenTree;
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::{GrammarArgs, PatternArgs, RuleDefArgs, RuleLineArgs};
use std::ops::Range;

use super::position::Source;

#[cfg(test)]
mod tests;

const RULE_INDENT: &str = "    ";
const ACTION_INNER_INDENT: &str = "        ";

#[cfg(test)]
pub(super) fn formatting(content: &str) -> Vec<TextEdit> {
    formatting_in(&Source::new(content))
}

pub(super) fn formatting_in(source: &Source) -> Vec<TextEdit> {
    let Ok(input) = source.text().parse() else {
        return Vec::new();
    };
    let Ok((_, grammar)) = super::grammar::split_stream(input) else {
        return Vec::new();
    };
    let Ok(args) = Grammar::parse_args(grammar.clone()) else {
        return Vec::new();
    };
    let mut rules = args.rules.iter();
    let mut edits = Vec::new();
    let mut spans = Vec::new();
    for token in grammar {
        // Only top-level semicolons end declarations. A percent sign in
        // a string, a comment, an action or a rule modifier cannot start one.
        let terminator = matches!(&token, TokenTree::Punct(p) if p.as_char() == ';');
        collect_spans(token, &mut spans);
        if terminator {
            let rule = if &source.text()[spans[0].clone()] == "%" {
                None
            } else if let Some(rule) = rules.next() {
                Some(rule)
            } else {
                return Vec::new();
            };
            if let Some(edit) = statement_edit(source, &args, rule, &spans) {
                edits.push(edit);
            }
            spans.clear();
        }
    }
    edits
}

#[cfg(test)]
pub(super) fn directive_edits(content: &str) -> Vec<TextEdit> {
    formatting(content)
}

// Keep delimiters separate so we can also inspect whitespace inside groups.
// Literal spellings come directly from the source, never TokenStream::to_string.
fn collect_spans(token: TokenTree, spans: &mut Vec<Range<usize>>) {
    if let TokenTree::Group(group) = token {
        spans.push(group.span_open().byte_range());
        for inner in group.stream() {
            collect_spans(inner, spans);
        }
        spans.push(group.span_close().byte_range());
    } else {
        spans.push(token.span().byte_range());
    }
}

fn statement_edit(
    source: &Source,
    args: &GrammarArgs,
    rule: Option<&RuleDefArgs>,
    spans: &[Range<usize>],
) -> Option<TextEdit> {
    let content = source.text();
    let first = spans.first()?.start;
    let semi = spans.last()?;
    let start = source.line(source.line_number(first))?.start;
    if !content.get(start..first)?.trim().is_empty() {
        return None;
    }

    let mut comments = Vec::new();
    for pair in spans.windows(2) {
        // Comments, including nested blocks, occupy gaps between tokens.
        // Skip overlapping spans such as desugared documentation comments.
        let gap = pair[0].end..pair[1].start;
        if !content.get(gap.clone())?.trim().is_empty() {
            comments.push(gap);
        }
    }

    let end = source.line(source.line_number(semi.end))?.end;
    let (end, new_text) = if let Some(rule) = rule {
        let name = args.span_manager.get_byterange(&rule.name.location())?;
        if name.start != first || !content.get(semi.end..end)?.trim().is_empty() {
            return None;
        }
        (
            end,
            format_rule(source, args, rule, first..semi.start, spans, &comments)?,
        )
    } else {
        if !comments.is_empty() {
            return None;
        }
        // Never include a trailing comment or the next declaration in the edit.
        let end = if content[semi.end..end].trim().is_empty() {
            end
        } else {
            semi.end
        };
        let mut text = String::new();
        let mut previous = first;
        for span in spans {
            if span.start > previous && span != semi {
                text.push(' ');
            }
            text.push_str(content.get(span.clone())?);
            previous = span.end;
        }
        (end, text)
    };
    (new_text != content[start..end]).then(|| TextEdit {
        range: source.range(start..end),
        new_text,
    })
}

fn format_rule(
    source: &Source,
    args: &GrammarArgs,
    rule: &RuleDefArgs,
    body: Range<usize>,
    spans: &[Range<usize>],
    comments: &[Range<usize>],
) -> Option<String> {
    let content = source.text();
    let newline = source.line_ending();
    // Recovery can omit tokens that a reconstructed rule would overwrite.
    // Directives only change whitespace between original tokens.
    for error in &args.error_recovered {
        let range = args.span_manager.get_byterange(&error.location)?;
        if range.start <= body.end && range.end >= body.start {
            return None;
        }
    }
    let mut comments = comments.iter().peekable();
    let first_separator = args
        .span_manager
        .get_byterange(&rule.rule_lines.first()?.separator_location)?
        .start;
    let mut formatted = content.get(body.start..first_separator)?.trim().to_string();
    for (line_idx, line) in rule.rule_lines.iter().enumerate() {
        let action = if let Some(stream) = &line.reduce_action {
            // A reduce action is a single brace-delimited group.
            let mut trees = stream.clone().into_iter();
            match (trees.next(), trees.next()) {
                (Some(TokenTree::Group(group)), None) => Some(group.span().byte_range()),
                _ => return None,
            }
        } else {
            None
        };
        let end = if let Some(range) = &action {
            range.start
        } else if let Some(next) = rule.rule_lines.get(line_idx + 1) {
            args.span_manager
                .get_byterange(&next.separator_location)?
                .start
        } else {
            body.end
        };

        formatted.push_str(newline);
        formatted.push_str(RULE_INDENT);
        formatted.push(if line_idx == 0 { ':' } else { '|' });
        append_patterns_and_modifiers(&mut formatted, args, content, line, end)?;
        if let Some(range) = action {
            formatted.push(' ');
            let mut verbatim = false;
            while let Some(gap) = comments.next_if(|gap| gap.start < range.end) {
                if gap.start < range.start || gap.end > range.end {
                    return None;
                }
                // A bare CR is a line break in LSP but does not end a Rust
                // line comment. Normalizing it could expose commented code.
                let text = &content[gap.clone()];
                verbatim |= newline == "\r"
                    || text.lines().any(|line| line.contains('\r'))
                    || text.trim().contains(['\n', '\r']);
            }
            // Reindent only if no line break is part of a token or comment.
            let start = spans.partition_point(|span| span.start < range.start);
            let multiline = spans[start..]
                .iter()
                .take_while(|span| span.start < range.end)
                .any(|span| content[span.clone()].contains(['\r', '\n']));
            let action = content.get(range)?;
            if verbatim || multiline {
                formatted.push_str(action);
            } else {
                formatted.push_str(&format_reduce_action(action, newline));
            }
        }
    }
    // Rebuilding a rule from its AST would discard comments outside actions.
    if comments.next().is_some() {
        return None;
    }
    formatted.push_str(newline);
    formatted.push_str(RULE_INDENT);
    formatted.push(';');
    Some(formatted)
}

// The caller has checked that all line breaks are safe to normalize.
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
                line.to_string()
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

fn append_patterns_and_modifiers(
    formatted: &mut String,
    args: &GrammarArgs,
    content: &str,
    line: &RuleLineArgs,
    end: usize,
) -> Option<()> {
    let mut cursor = args
        .span_manager
        .get_byterange(&line.separator_location)?
        .end;
    for (mapped_name, pattern) in &line.tokens {
        let start = if let Some(name) = mapped_name {
            args.span_manager.get_byterange(&name.location())?.start
        } else {
            pattern_start(args, pattern)
        };
        // Never drop unaccounted source between two patterns.
        if !content.get(cursor..start)?.trim().is_empty() {
            return None;
        }
        cursor = pattern_end(args, pattern);
        formatted.push(' ');
        formatted.push_str(content.get(start..cursor)?.trim());
    }
    let modifiers = content.get(cursor..end)?.trim();
    if !modifiers.is_empty() {
        formatted.push(' ');
        formatted.push_str(modifiers);
    }
    Some(())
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
