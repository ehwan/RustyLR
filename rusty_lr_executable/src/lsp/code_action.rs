use lsp_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, Diagnostic, Position, Range, TextEdit, Uri,
    WorkspaceEdit,
};
use std::collections::{HashMap, HashSet};

pub fn code_actions(
    content: &str,
    uri: Uri,
    diagnostics: Vec<Diagnostic>,
) -> Vec<CodeActionOrCommand> {
    let insert_position = allow_insert_position(content);
    let mut seen = HashSet::new();
    let mut actions = Vec::new();

    for diagnostic in diagnostics {
        let Some(allow) = allow_suggestion(&diagnostic) else {
            continue;
        };
        if !seen.insert(allow.clone()) {
            continue;
        }

        let mut changes = HashMap::new();
        changes.insert(
            uri.clone(),
            vec![TextEdit {
                range: Range::new(insert_position, insert_position),
                new_text: format!("{allow}\n"),
            }],
        );

        actions.push(CodeActionOrCommand::CodeAction(CodeAction {
            title: format!("Insert `{allow}`"),
            kind: Some(CodeActionKind::QUICKFIX),
            diagnostics: Some(vec![diagnostic]),
            edit: Some(WorkspaceEdit {
                changes: Some(changes),
                document_changes: None,
                change_annotations: None,
            }),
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

fn allow_insert_position(content: &str) -> Position {
    let line = content
        .lines()
        .position(|line| line.trim() == "%%")
        .map_or(0, |line| line + 1);
    Position::new(line as u32, 0)
}
