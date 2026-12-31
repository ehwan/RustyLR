use super::analysis::Types;
use lsp_types::{InlayHint, InlayHintKind, InlayHintLabel, Range};
use rusty_lr_parser::PatternArgs;

use super::position::Source;
use crate::lsp::completion;
use crate::lsp::hover;

#[cfg(test)]
pub(super) fn inlay_hints(content: &str, range: Range) -> Vec<InlayHint> {
    inlay_hints_in(&Source::new(content), range)
}

pub(super) fn inlay_hints_in(source: &Source, range: Range) -> Vec<InlayHint> {
    // Test the actual insertion point, not the span of the surrounding pattern.
    let visible = source.offset(range.start)..source.offset(range.end);
    if visible.is_empty() {
        return Vec::new();
    }
    let Some(args) = source.analysis() else {
        return Vec::new();
    };
    let Some(grammar) = &args.types else {
        return Vec::new();
    };
    let mut hints = Vec::new();
    for merge in &args.merges {
        if let Some(start) = merge.start
            && visible.contains(&start)
        {
            hints.push(InlayHint {
                position: source.position(start),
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
            for token in &line.tokens {
                if !visible.contains(&token.range.end) {
                    continue;
                }
                hints.push(pattern_inlay_hint(
                    grammar,
                    source.position(token.range.end),
                    &token.pattern,
                ));
            }

            if let Some(action_range) = &line.braces
                && visible.contains(&action_range.start)
            {
                let tooltip = lsp_types::MarkupContent {
                    kind: lsp_types::MarkupKind::Markdown,
                    value: format!(
                        "Computes a value from the children and their locations or rejects this branch. Discarding a value still preserves rejection.\n\n[Reduce Actions]({}#reduceaction-optional)",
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

    hints
}

fn pattern_inlay_hint(
    grammar: &Types,
    position: lsp_types::Position,
    pattern: &PatternArgs,
) -> InlayHint {
    let final_type = hover::pattern_final_type(grammar, pattern);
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
