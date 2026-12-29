use super::position::{LineIndex, Source, line_ending};
use lsp_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, Diagnostic, DocumentChanges, OneOf,
    OptionalVersionedTextDocumentIdentifier, Position, Range, TextDocumentEdit, TextEdit, Uri,
    WorkspaceEdit,
};
use std::collections::{HashMap, HashSet};

pub fn code_actions(
    content: &str,
    uri: Uri,
    version: Option<i32>,
    diagnostics: Vec<Diagnostic>,
) -> Vec<CodeActionOrCommand> {
    code_actions_in(LineIndex::default().source(content), uri, version, diagnostics)
}

pub(super) fn code_actions_in(
    source: Source<'_>,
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
    let newline = line_ending(source.text);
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

fn allow_insert_position(source: Source<'_>) -> Option<(Position, bool)> {
    let (separator, _) = super::grammar::split_stream(source.text.parse().ok()?).ok()?;
    let number = source.line_number(separator.end);
    let line = source.line(number)?;
    if source.text[separator.end..line.end].trim().is_empty()
        && let Some(next) = source.line(number + 1)
    {
        return Some((source.position(next.start), false));
    }
    // A separator at EOF or followed by grammar on the same line needs
    // a new line before the directive. Never insert into the Rust prelude.
    Some((source.position(separator.end), true))
}
