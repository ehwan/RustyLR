use super::position::Source;
use lsp_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, Diagnostic, NumberOrString, Position, Range,
    TextEdit, Uri,
};
use proc_macro2::{TokenStream, TokenTree};
use std::collections::HashSet;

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
    let mut actions = Vec::new();
    let mut seen_ranges = HashSet::new();
    let mut seen_allows = HashSet::new();
    let Some((position, needs_newline)) = allow_insert_position(source) else {
        return Vec::new();
    };
    let multiple = diagnostics.len() > 1;
    let newline = source.line_ending();
    let prefix = if needs_newline { newline } else { "" };

    for diagnostic in diagnostics {
        // Use the published warning code and span, never the rendered message.
        if let Some(NumberOrString::String(code)) = &diagnostic.code
            && code == "ambiguous_repetition"
            && seen_ranges.insert(diagnostic.range)
            && let Some(fixes) = repetition_fixes(source, diagnostic.range)
        {
            for (mut title, edit) in fixes {
                // Identical counts can occur even on the same line.
                if multiple {
                    let start = diagnostic.range.start;
                    title = format!("{title} at {}:{}", start.line + 1, start.character + 1);
                }
                actions.push(quick_fix(&uri, version, &diagnostic, title, edit, false));
            }
        }

        let list = matches!(&diagnostic.code, Some(NumberOrString::String(code)) if code == "list_allocator");
        if list
            && seen_ranges.insert(diagnostic.range)
            && let Some(name) = diagnostic
                .data
                .as_ref()
                .and_then(|d| d.get("rustylr_infer"))
                .and_then(|n| n.as_str())
        {
            let range = diagnostic.range;
            let bytes = source.offset(range.start)..source.offset(range.end);
            // Leave trivia outside the tokens intact. Don't delete comments
            // or line breaks between Vec and the closing angle bracket.
            if range.start.line == range.end.line
                && source.range(bytes.clone()) == range
                && let Some(ty) = source.text().get(bytes)
                && ty.starts_with("Vec")
                && ty.ends_with('>')
                && !ty.contains('/')
            {
                actions.push(quick_fix(
                    &uri,
                    version,
                    &diagnostic,
                    format!("Infer the list type with `{name}(_)`"),
                    TextEdit::new(range, "_".into()),
                    true,
                ));
            }
        }

        // Suppression targets a nonterminal and can cover several occurrences.
        if let Some(allow) = allow_suggestion(&diagnostic)
            && seen_allows.insert(allow.clone())
        {
            let edit = TextEdit::new(
                Range::new(position, position),
                format!("{prefix}{allow}{newline}"),
            );
            actions.push(quick_fix(
                &uri,
                version,
                &diagnostic,
                format!("Insert `{allow}`"),
                edit,
                !list,
            ));
        }
    }
    actions
}

fn repetition_fixes(source: &Source, range: Range) -> Option<[(String, TextEdit); 2]> {
    let bytes = source.offset(range.start)..source.offset(range.end);
    // Position conversion clamps invalid columns and surrogate interiors.
    // Never turn a rounded position into a different edit.
    if source.range(bytes.clone()) != range || bytes.start < source.grammar_start()? {
        return None;
    }
    let group = source.text().get(bytes.clone())?;
    let body = group.strip_prefix('{')?.strip_suffix('}')?;
    // The compiler already validated the count. Lex just this body to locate
    // the literal among comments, including nested comments and line breaks.
    let mut tokens = body.parse::<TokenStream>().ok()?.into_iter();
    let TokenTree::Literal(literal) = tokens.next()? else {
        return None;
    };
    let span = literal.span().byte_range();
    let digits = body.get(span.clone())?;
    if tokens.next().is_some() || !digits.bytes().all(|b| b.is_ascii_digit() || b == b'_') {
        return None;
    }
    let after = source.position(bytes.start + 1 + span.end);
    Some([
        (
            format!("Use `{{{{ {digits} }}}}` as a numeric reduce action"),
            TextEdit::new(range, format!("{{{group}}}")),
        ),
        (
            format!("Make fixed repetition explicit with `{{{digits},{digits}}}`"),
            TextEdit::new(Range::new(after, after), format!(",{digits}")),
        ),
    ])
}

fn quick_fix(
    uri: &Uri,
    version: Option<i32>,
    diagnostic: &Diagnostic,
    title: String,
    edit: TextEdit,
    preferred: bool,
) -> CodeActionOrCommand {
    CodeActionOrCommand::CodeAction(CodeAction {
        title,
        kind: Some(CodeActionKind::QUICKFIX),
        diagnostics: Some(vec![diagnostic.clone()]),
        edit: Some(super::workspace_edit(uri.clone(), version, vec![edit])),
        command: None,
        is_preferred: Some(preferred),
        disabled: None,
        data: None,
    })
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
