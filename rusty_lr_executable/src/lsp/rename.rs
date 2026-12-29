use super::documents::Documents;
use super::position::Source;
use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{
    Position, PrepareRenameResponse, TextEdit,
    request::{PrepareRenameRequest, Rename, Request as _},
};
use std::ops::Range;

pub(super) fn builtin(name: &str) -> bool {
    matches!(
        name,
        "tokentype"
            | "userdata"
            | "location"
            | "allocator"
            | "error"
            | "errortype"
            | "moduleprefix"
    )
}

fn valid_name(name: &str) -> bool {
    !builtin(name)
        && !matches!(name, "eof" | "Augmented" | "gen" | "data" | "lookahead")
        && !name.starts_with("__")
        && name.chars().all(unicode_ident::is_xid_continue)
        && syn::parse_str::<syn::Ident>(name).is_ok()
}

fn target(
    source: &Source,
    position: Position,
) -> Option<(Range<usize>, &str, impl Iterator<Item = Range<usize>>)> {
    let offset = source.offset(position);
    if source.position(offset) != position {
        return None;
    }
    let symbols = source.symbols();
    if !symbols.rename.complete {
        return None;
    }
    let (range, references) = symbols.references(offset)?;
    let name = source.text().get(range.clone())?;
    valid_name(name).then_some((range, name, references))
}

pub(super) fn edits(
    source: &Source,
    position: Position,
    new: &str,
) -> Result<Vec<TextEdit>, &'static str> {
    let (_, old, references) = target(source, position)
        .ok_or("Select a declared grammar symbol in a complete grammar.")?;
    if !valid_name(new) {
        return Err("Use a non-reserved Rust identifier.");
    }
    if old == new {
        return Ok(Vec::new());
    }
    let symbols = source.symbols();
    let info = &symbols.rename;
    let raw = format!("r#{new}");
    if symbols.nonterminals.contains(new)
        || symbols.terminals.contains(new)
        || symbols.nonterminals.contains(&raw)
        || symbols.terminals.contains(&raw)
        || info.unresolved.contains(new)
        || info
            .prec_bindings
            .get(old)
            .is_some_and(|names| names.contains(new))
    {
        return Err("This name would conflict with another symbol, binding or substitution.");
    }

    let mut edits = Vec::new();
    for range in references {
        if source.text().get(range.clone()) != Some(old) {
            return Err("Could not verify the source range of every reference.");
        }
        // Adjacent quotes can turn an identifier into a byte, raw or C
        // literal prefix. Do not change how the rest of the line lexes.
        if matches!(new, "b" | "r" | "br" | "c" | "cr")
            && source.text()[range.end..].starts_with(['\'', '"', '#'])
        {
            return Err("Separate this symbol from the following literal first.");
        }
        // Keep all Rust names and @locations intact, even inside macros
        // and format strings, and avoid capturing an unrelated Rust name.
        let mut replacement = new.to_owned();
        if let Some(&start) = info.bindings.get(&range.start) {
            let alias = format!("{old}=");
            if start == range.start {
                replacement.insert_str(0, &alias);
            } else {
                edits.push(TextEdit::new(source.range(start..start), alias));
            }
        }
        edits.push(TextEdit::new(source.range(range), replacement));
    }
    edits.sort_unstable_by_key(|edit| edit.range.start);
    Ok(edits)
}

pub(super) fn respond(req: Request, documents: &Documents, versioned: bool) -> Response {
    let id = req.id.clone();
    let parsed = if req.method == PrepareRenameRequest::METHOD {
        super::cast_request::<PrepareRenameRequest>(req).map(|(_, pos)| (pos, None))
    } else {
        super::cast_request::<Rename>(req)
            .map(|(_, p)| (p.text_document_position, Some(p.new_name)))
    };
    let Ok((params, new)) = parsed else {
        return Response::new_err(
            id,
            ErrorCode::InvalidParams as i32,
            "Invalid rename parameters.".into(),
        );
    };
    let uri = params.text_document.uri;
    let Some(doc) = documents.get(&uri) else {
        return Response::new_ok(id, serde_json::Value::Null);
    };
    // Rename is also a standalone request. Never reuse a previous prepare
    // result after a change or a close/open with the same client version.
    let source = &doc.source;
    let pos = params.position;
    match super::catch_lsp_panic(|| -> Result<_, &str> {
        if let Some(new) = new {
            let edits = edits(source, pos, &new)?;
            let edit = super::workspace_edit(uri, versioned.then_some(doc.version), edits);
            Ok(Response::new_ok(id.clone(), edit))
        } else {
            let result = target(source, pos).map(|(range, name, _)| {
                PrepareRenameResponse::RangeWithPlaceholder {
                    range: source.range(range),
                    placeholder: name.to_owned(),
                }
            });
            Ok(Response::new_ok(id.clone(), result))
        }
    }) {
        Ok(Ok(response)) => response,
        Ok(Err(message)) => {
            Response::new_err(id, ErrorCode::RequestFailed as i32, String::from(message))
        }
        Err(message) => Response::new_err(id, ErrorCode::InternalError as i32, message),
    }
}
