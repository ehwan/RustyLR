use lsp_types::{InlayHint, InlayHintKind, InlayHintLabel, Range};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::{GrammarArgs, PatternArgs};

use super::position::{LineIndex, Source};
use crate::lsp::completion;
use crate::lsp::hover;

pub fn inlay_hints(content: &str, range: Range) -> Vec<InlayHint> {
    inlay_hints_in(LineIndex::default().source(content), range)
}

pub(super) fn inlay_hints_in(source: Source<'_>, range: Range) -> Vec<InlayHint> {
    let content = source.text;
    // Test the actual insertion point, not the span of the surrounding pattern.
    let visible = source.offset(range.start)..source.offset(range.end);
    if visible.is_empty() {
        return Vec::new();
    }
    let Ok(args) = super::grammar::parse_args(content) else {
        return Vec::new();
    };
    let Some(grammar) = super::grammar::resolve_grammar(&args) else {
        return Vec::new();
    };

    let mut hints = Vec::new();

    for (_, action) in &args.merges {
        let Some(proc_macro2::TokenTree::Group(group)) =
            action.as_ref().and_then(|ts| ts.clone().into_iter().next())
        else {
            continue;
        };
        let span = group.span().byte_range();
        if visible.contains(&span.start) {
            hints.push(InlayHint {
                position: source.position(span.start),
                label: InlayHintLabel::String("MergeAction".to_string()),
                kind: None,
                text_edits: None,
                tooltip: completion::keyword_documentation("%merge").map(|value| {
                    lsp_types::InlayHintTooltip::MarkupContent(lsp_types::MarkupContent {
                        kind: lsp_types::MarkupKind::Markdown,
                        value,
                    })
                }),
                padding_left: Some(true),
                padding_right: Some(true),
                data: None,
            });
        }
    }

    for rule in &args.rules {
        for line in &rule.rule_lines {
            for (_, pattern) in &line.tokens {
                let Some(pattern_range) = args.span_manager.get_byterange(&pattern.location())
                else {
                    continue;
                };
                if !visible.contains(&pattern_range.end) {
                    continue;
                }

                hints.push(pattern_inlay_hint(
                    &args,
                    &grammar,
                    source.position(pattern_range.end),
                    pattern,
                ));
            }

            if let Some(reduce_action) = &line.reduce_action
                && let Some(proc_macro2::TokenTree::Group(group)) =
                    reduce_action.clone().into_iter().next()
                && group.delimiter() == proc_macro2::Delimiter::Brace
            {
                let action_range = group.span().byte_range();
                if visible.contains(&action_range.start) {
                    let tooltip = lsp_types::MarkupContent {
                        kind: lsp_types::MarkupKind::Markdown,
                        value: format!(
                            "A block of Rust code executed when this production rule is reduced.\n\n[Reduce Actions]({}#reduceaction-optional)",
                            completion::SYNTAX_URL
                        ),
                    };
                    hints.push(InlayHint {
                        position: source.position(action_range.start),
                        label: InlayHintLabel::String("ReduceAction".to_string()),
                        kind: None,
                        text_edits: None,
                        tooltip: Some(lsp_types::InlayHintTooltip::MarkupContent(tooltip)),
                        padding_left: Some(true),
                        padding_right: Some(true),
                        data: None,
                    });
                }
            }
        }
    }

    hints
}

fn pattern_inlay_hint(
    args: &GrammarArgs,
    grammar: &Grammar,
    position: lsp_types::Position,
    pattern: &PatternArgs,
) -> InlayHint {
    let final_type = hover::pattern_final_type(args, grammar, pattern);
    InlayHint {
        position,
        label: InlayHintLabel::String(format!(": {final_type}")),
        kind: Some(InlayHintKind::TYPE),
        text_edits: None,
        tooltip: None,
        padding_left: Some(true),
        padding_right: None,
        data: None,
    }
}
