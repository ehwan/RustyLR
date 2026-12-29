use super::position::Source;
use lsp_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, Diagnostic, DocumentChanges, OneOf,
    OptionalVersionedTextDocumentIdentifier, Position, Range, TextDocumentEdit, TextEdit, Uri,
    WorkspaceEdit,
};
use std::collections::{HashMap, HashSet};

#[cfg(test)]
pub(super) fn code_actions(
    content: &str,
    uri: Uri,
    version: Option<i32>,
    diagnostics: Vec<Diagnostic>,
) -> Vec<CodeActionOrCommand> {
    let source = Source::new(content);
    // Synthetic diagnostics still need the separator from the analysis pass.
    super::diagnostics::compile_and_get_diagnostics_in(&source);
    code_actions_in(&source, uri, version, diagnostics)
}

pub(super) fn code_actions_in(
    source: &Source,
    uri: Uri,
    version: Option<i32>,
    diagnostics: Vec<Diagnostic>,
) -> Vec<CodeActionOrCommand> {
    let mut diagnostics = diagnostics
        .into_iter()
        .filter_map(|diag| allow_suggestion(&diag).map(|allow| (allow, diag)))
        .peekable();
    if diagnostics.peek().is_none() {
        return Vec::new();
    }
    let Some((insert_position, needs_newline)) = allow_insert_position(source) else {
        return Vec::new();
    };
    let newline = source.line_ending();
    let prefix = if needs_newline { newline } else { "" };
    let mut seen = HashSet::new();
    let mut actions = Vec::new();

    for (allow, diagnostic) in diagnostics {
        if !seen.insert(allow.clone()) {
            continue;
        }

        let edit = TextEdit::new(
            Range::new(insert_position, insert_position),
            format!("{prefix}{allow}{newline}"),
        );
        // A document can change between offering and applying the action.
        let workspace_edit = if let Some(version) = version {
            WorkspaceEdit {
                document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
                    text_document: OptionalVersionedTextDocumentIdentifier::new(
                        uri.clone(),
                        version,
                    ),
                    edits: vec![OneOf::Left(edit)],
                }])),
                ..Default::default()
            }
        } else {
            WorkspaceEdit::new(HashMap::from([(uri.clone(), vec![edit])]))
        };

        actions.push(CodeActionOrCommand::CodeAction(CodeAction {
            title: format!("Insert `{allow}`"),
            kind: Some(CodeActionKind::QUICKFIX),
            diagnostics: Some(vec![diagnostic]),
            edit: Some(workspace_edit),
            command: None,
            is_preferred: Some(true),
            disabled: None,
            data: None,
        }));
    }

    actions
}

fn allow_suggestion(diagnostic: &Diagnostic) -> Option<String> {
    diagnostic
        .data
        .as_ref()?
        .get("rustylr_allow")?
        .as_str()
        .filter(|suggestion| suggestion.starts_with("%allow "))
        .map(str::to_string)
}

fn allow_insert_position(source: &Source) -> Option<(Position, bool)> {
    let start = source.grammar_start()?;
    let number = source.line_number(start);
    let line = source.line(number)?;
    if source.text()[start..line.end].trim().is_empty()
        && let Some(next) = source.line(number + 1)
    {
        return Some((source.position(next.start), false));
    }
    // A separator at EOF or followed by grammar on the same line needs
    // a new line before the directive. Never insert into the Rust prelude.
    Some((source.position(start), true))
}
