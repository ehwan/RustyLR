use super::documents::{Document, Documents};
use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{
    CallHierarchyIncomingCall, CallHierarchyItem, CallHierarchyOutgoingCall, Range, SymbolKind,
    Uri,
    request::{
        CallHierarchyIncomingCalls, CallHierarchyOutgoingCalls, CallHierarchyPrepare,
        Request as LspRequest,
    },
};
use std::collections::HashMap;

fn item(doc: &Document, uri: &Uri, symbol: usize) -> Option<CallHierarchyItem> {
    let source = &doc.source;
    let (range, name) = source.symbols().rule(symbol)?;
    Some(CallHierarchyItem {
        name: source.text().get(name.clone())?.to_owned(),
        kind: SymbolKind::FUNCTION,
        tags: None,
        detail: None,
        uri: uri.clone(),
        range: source.range(range),
        selection_range: source.range(name),
        data: Some(serde_json::json!({"revision": doc.revision, "symbol": symbol})),
    })
}

fn prepare(
    documents: &Documents,
    params: lsp_types::CallHierarchyPrepareParams,
) -> Option<Vec<CallHierarchyItem>> {
    let pos = params.text_document_position_params;
    let uri = pos.text_document.uri;
    let doc = documents.get(&uri)?;
    let offset = doc.source.offset(pos.position);
    let symbol = doc.source.symbols().rule_at(offset)?;
    Some(vec![item(doc, &uri, symbol)?])
}

enum Direction {
    Incoming,
    Outgoing,
}

fn expand<C>(
    documents: &Documents,
    root: CallHierarchyItem,
    direction: Direction,
    call: impl Fn(CallHierarchyItem, Vec<Range>) -> C,
) -> Option<Vec<C>> {
    let doc = documents.get(&root.uri)?;
    // Symbol IDs are local to one open revision. Even an identical name
    // and range can denote a new rule after an edit or a close and reopen.
    let data = root.data.as_ref()?;
    if data.get("revision")?.as_u64()? != doc.revision {
        return None;
    }
    let symbol = usize::try_from(data.get("symbol")?.as_u64()?).ok()?;
    let current = item(doc, &root.uri, symbol)?;
    if current.name != root.name
        || current.selection_range != root.selection_range
        || current.range != root.range
        || current.kind != root.kind
    {
        return None;
    }

    // Group by neighbor in first-use order. Both directions report the
    // identifiers in the caller, including every use across alternatives.
    let mut groups: Vec<(usize, Vec<Range>)> = Vec::new();
    let mut indices = HashMap::new();
    for (from, to, site) in doc.source.symbols().calls() {
        let neighbor = match direction {
            Direction::Incoming if to == symbol => from,
            Direction::Outgoing if from == symbol => to,
            _ => continue,
        };
        let index = *indices.entry(neighbor).or_insert(groups.len());
        if index == groups.len() {
            groups.push((neighbor, Vec::new()));
        }
        groups[index].1.push(doc.source.range(site));
    }
    // A recovered declaration may lack a complete outline range. Keep
    // every other neighbor navigable when that happens.
    Some(
        groups
            .into_iter()
            .filter_map(|(neighbor, sites)| Some(call(item(doc, &root.uri, neighbor)?, sites)))
            .collect(),
    )
}

fn handle<R: LspRequest>(req: Request, f: impl FnOnce(R::Params) -> R::Result) -> Response {
    let id = req.id.clone();
    let Ok((_, params)) = super::cast_request::<R>(req) else {
        return Response::new_err(
            id,
            ErrorCode::InvalidParams as i32,
            "Invalid call hierarchy parameters.".into(),
        );
    };
    match super::catch_lsp_panic(|| f(params)) {
        Ok(result) => Response::new_ok(id, result),
        Err(message) => Response::new_err(id, ErrorCode::InternalError as i32, message),
    }
}

pub(super) fn handles(method: &str) -> bool {
    matches!(
        method,
        CallHierarchyPrepare::METHOD
            | CallHierarchyIncomingCalls::METHOD
            | CallHierarchyOutgoingCalls::METHOD
    )
}

pub(super) fn respond(req: Request, documents: &Documents) -> Response {
    match req.method.as_str() {
        CallHierarchyPrepare::METHOD => {
            handle::<CallHierarchyPrepare>(req, |p| prepare(documents, p))
        }
        CallHierarchyIncomingCalls::METHOD => handle::<CallHierarchyIncomingCalls>(req, |p| {
            expand(
                documents,
                p.item,
                Direction::Incoming,
                |from, from_ranges| CallHierarchyIncomingCall { from, from_ranges },
            )
        }),
        CallHierarchyOutgoingCalls::METHOD => handle::<CallHierarchyOutgoingCalls>(req, |p| {
            expand(documents, p.item, Direction::Outgoing, |to, from_ranges| {
                CallHierarchyOutgoingCall { to, from_ranges }
            })
        }),
        _ => unreachable!(),
    }
}
