use lsp_types::{InlayHint, InlayHintKind, InlayHintLabel, Range};
use rusty_lr_parser::grammar::Grammar;
use rusty_lr_parser::{GrammarArgs, PatternArgs};

use crate::lsp::completion;
use crate::lsp::hover;
use crate::lsp::position::{offset_to_position, position_to_offset};

pub fn inlay_hints(content: &str, range: Range) -> Vec<InlayHint> {
    let Ok(args) = super::grammar::parse_args(content) else {
        return Vec::new();
    };
    let Ok(grammar) = Grammar::from_grammar_args(args.clone()) else {
        return Vec::new();
    };

    let range_start = position_to_offset(content, range.start);
    let range_end = position_to_offset(content, range.end);
    let mut hints = Vec::new();

    for (_, action) in &args.merges {
        let Some(proc_macro2::TokenTree::Group(group)) =
            action.as_ref().and_then(|ts| ts.clone().into_iter().next())
        else {
            continue;
        };
        let span = group.span().byte_range();
        if ranges_overlap(span.start, span.end, range_start, range_end) {
            hints.push(InlayHint {
                position: offset_to_position(content, span.start),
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
                if !ranges_overlap(
                    pattern_range.start,
                    pattern_range.end,
                    range_start,
                    range_end,
                ) {
                    continue;
                }

                hints.push(pattern_inlay_hint(&args, &grammar, content, pattern));
            }

            if let Some(reduce_action) = &line.reduce_action {
                if let Some(proc_macro2::TokenTree::Group(group)) =
                    reduce_action.clone().into_iter().next()
                {
                    if group.delimiter() == proc_macro2::Delimiter::Brace {
                        let action_range = group.span().byte_range();
                        if ranges_overlap(
                            action_range.start,
                            action_range.end,
                            range_start,
                            range_end,
                        ) {
                            hints.push(InlayHint {
                                position: offset_to_position(content, action_range.start),
                                label: InlayHintLabel::String("ReduceAction".to_string()),
                                kind: None,
                                text_edits: None,
                                tooltip: Some(lsp_types::InlayHintTooltip::MarkupContent(lsp_types::MarkupContent {
                                    kind: lsp_types::MarkupKind::Markdown,
                                    value: format!(
                                        "A block of Rust code executed when this production rule is reduced.\n\n[Reduce Actions]({}#reduceaction-optional)",
                                        completion::SYNTAX_URL
                                    ),
                                })),
                                padding_left: Some(true),
                                padding_right: Some(true),
                                data: None,
                            });
                        }
                    }
                }
            }
        }
    }

    hints
}

fn pattern_inlay_hint(
    args: &GrammarArgs,
    grammar: &Grammar,
    content: &str,
    pattern: &PatternArgs,
) -> InlayHint {
    let end = args
        .span_manager
        .get_byterange(&pattern.location())
        .map_or(0, |range| range.end);
    let final_type = hover::pattern_final_type(args, grammar, pattern);
    InlayHint {
        position: offset_to_position(content, end),
        label: InlayHintLabel::String(format!(": {final_type}")),
        kind: Some(InlayHintKind::TYPE),
        text_edits: None,
        tooltip: None,
        padding_left: Some(true),
        padding_right: None,
        data: None,
    }
}

fn ranges_overlap(start_a: usize, end_a: usize, start_b: usize, end_b: usize) -> bool {
    start_a <= end_b && start_b <= end_a
}
