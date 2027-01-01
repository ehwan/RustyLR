use lsp_server::{Connection, Message, Notification, Request, RequestId, Response};
use lsp_types::{
    CodeActionKind, CodeActionOptions, CompletionOptions, Diagnostic, DiagnosticSeverity,
    GotoDefinitionResponse, Hover, HoverProviderCapability, InlayHint, InlayHintOptions,
    InlayHintServerCapabilities, Location, OneOf, Range, ServerCapabilities,
    TextDocumentSyncCapability, TextDocumentSyncKind, TextDocumentSyncOptions,
    notification::{
        DidChangeTextDocument, DidCloseTextDocument, DidOpenTextDocument, DidSaveTextDocument, Exit,
    },
    request::{
        CodeActionRequest, Completion, DocumentSymbolRequest, Formatting, GotoDefinition,
        HoverRequest, InlayHintRequest, PrepareRenameRequest, Rename, SemanticTokensFullRequest,
    },
};
use std::error::Error;
use std::panic::{AssertUnwindSafe, catch_unwind};
use std::time::Instant;

// Import the traits providing `METHOD` constant:
use lsp_types::notification::Notification as LspNotification;
use lsp_types::request::Request as LspRequest;

mod analysis;
mod call_hierarchy;
mod code_action;
mod completion;
mod diagnostics;
mod document_symbol;
mod documents;
mod explicit_type;
mod formatter;
mod goto_definition;
mod grammar;
mod hover;
mod inlay_hint;
mod position;
mod references;
mod rename;
mod rust_analyzer;
mod semantic_tokens;
mod worker;

use documents::Documents;
use position::Source;
use rust_analyzer::Query;
use worker::Worker;
type ServerError = Box<dyn Error + Send + Sync>;

pub fn run(grammar_sets: bool) -> Result<(), ServerError> {
    eprintln!("Starting RustyLR LSP server...");

    let (connection, io_threads) = Connection::stdio();
    let result = serve_with_documents(&connection, Documents::new(grammar_sets));

    // A clean shutdown consumes exit, so the reader will stop. After a fatal
    // error, join only if the input channel is already disconnected. Otherwise
    // the reader could block on stdin forever. No more requests will be served.
    if result.is_err()
        && !connection
            .receiver
            .try_recv()
            .is_err_and(|e| e.is_disconnected())
    {
        return result;
    }

    // Let the writer finish the last response before the process exits.
    drop(connection);
    if let Err(io_error) = io_threads.join() {
        return match result {
            Ok(()) => Err(io_error.into()),
            Err(error) => Err(format!("{error} ({io_error})").into()),
        };
    }
    result?;
    eprintln!("RustyLR LSP server stopped.");
    Ok(())
}

#[cfg(test)]
fn serve(connection: &Connection) -> Result<(), ServerError> {
    serve_with_documents(connection, Documents::default())
}

fn serve_with_documents(connection: &Connection, documents: Documents) -> Result<(), ServerError> {
    let server_capabilities = serde_json::to_value(&ServerCapabilities {
        text_document_sync: Some(TextDocumentSyncCapability::Options(
            TextDocumentSyncOptions {
                open_close: Some(true),
                change: Some(TextDocumentSyncKind::FULL),
                save: Some(true.into()),
                ..Default::default()
            },
        )),
        document_symbol_provider: Some(OneOf::Left(true)),
        definition_provider: Some(OneOf::Left(true)),
        references_provider: Some(OneOf::Left(true)),
        call_hierarchy_provider: Some(true.into()),
        rename_provider: Some(OneOf::Right(lsp_types::RenameOptions {
            prepare_provider: Some(true),
            work_done_progress_options: Default::default(),
        })),
        document_formatting_provider: Some(OneOf::Left(true)),
        code_action_provider: Some(lsp_types::CodeActionProviderCapability::Options(
            CodeActionOptions {
                code_action_kinds: Some(vec![
                    CodeActionKind::QUICKFIX,
                    CodeActionKind::REFACTOR_REWRITE,
                ]),
                resolve_provider: Some(false),
                ..Default::default()
            },
        )),
        hover_provider: Some(HoverProviderCapability::Simple(true)),
        inlay_hint_provider: Some(OneOf::Right(InlayHintServerCapabilities::Options(
            InlayHintOptions {
                resolve_provider: Some(false),
                ..Default::default()
            },
        ))),
        signature_help_provider: Some(lsp_types::SignatureHelpOptions {
            trigger_characters: Some(vec!["(".into(), ",".into()]),
            ..Default::default()
        }),
        completion_provider: Some(CompletionOptions {
            trigger_characters: Some(completion_trigger_characters()),
            ..Default::default()
        }),
        semantic_tokens_provider: Some(
            lsp_types::SemanticTokensServerCapabilities::SemanticTokensOptions(
                lsp_types::SemanticTokensOptions {
                    work_done_progress_options: lsp_types::WorkDoneProgressOptions {
                        work_done_progress: Some(false),
                    },
                    legend: lsp_types::SemanticTokensLegend {
                        token_types: vec![
                            lsp_types::SemanticTokenType::ENUM_MEMBER, // terminal
                            lsp_types::SemanticTokenType::TYPE,        // non-terminal
                            lsp_types::SemanticTokenType::KEYWORD,     // directive
                            lsp_types::SemanticTokenType::PARAMETER,   // binding
                            lsp_types::SemanticTokenType::VARIABLE,    // $var
                            lsp_types::SemanticTokenType::PROPERTY,    // @loc
                            lsp_types::SemanticTokenType::NUMBER,      // repetition bounds
                        ],
                        token_modifiers: vec![],
                    },
                    range: Some(false),
                    full: Some(lsp_types::SemanticTokensFullOptions::Bool(true)),
                },
            ),
        ),
        ..Default::default()
    })?;

    let init = match connection.initialize(server_capabilities) {
        Ok(params) => params,
        Err(error) if error.channel_is_disconnected() => {
            return Err("client disconnected before initialization completed".into());
        }
        Err(error) => return Err(error.into()),
    };
    let versioned_edits = init
        .pointer("/capabilities/workspace/workspaceEdit/documentChanges")
        .and_then(serde_json::Value::as_bool)
        .unwrap_or(false);
    let conflict_links = init
        .pointer("/capabilities/textDocument/publishDiagnostics/relatedInformation")
        .and_then(serde_json::Value::as_bool)
        .unwrap_or(false);
    let hierarchical_symbols = init
        .pointer("/capabilities/textDocument/documentSymbol/hierarchicalDocumentSymbolSupport")
        .and_then(serde_json::Value::as_bool)
        .unwrap_or(false);
    let mut worker = Worker::spawn(conflict_links)?;
    match rust_analyzer::Bridge::start(&init) {
        Ok(bridge) => worker.rust = bridge,
        Err(e) => eprintln!("RustyLR: embedded Rust disabled. Could not start the worker: {e}"),
    }
    drop(init);

    eprintln!("RustyLR LSP server initialized successfully.");

    event_loop(
        connection,
        worker,
        documents,
        versioned_edits,
        hierarchical_symbols,
    )
}

fn event_loop(
    connection: &Connection,
    worker: Worker,
    mut documents: Documents,
    versioned_edits: bool,
    hierarchical_symbols: bool,
) -> Result<(), ServerError> {
    let mut semantic_tokens_enabled = true;

    let mut disconnect_reason = "client disconnected before shutdown";
    while let Some(msg) = worker.next_message(connection, &mut documents)? {
        match msg {
            Message::Request(req) => {
                if connection
                    .handle_shutdown(&req)
                    .map_err(|e| format!("shutdown failed ({e})"))?
                {
                    return Ok(());
                }

                if req.method == DocumentSymbolRequest::METHOD {
                    let response = document_symbol::respond(req, &documents, hierarchical_symbols);
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == GotoDefinition::METHOD {
                    let (id, params) = match cast_request::<GotoDefinition>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting goto definition request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document_position_params.text_document.uri;
                    let position = params.text_document_position_params.position;

                    let mut response = Response::new_ok(id.clone(), serde_json::Value::Null);
                    if let Some(source) = documents.source(&uri) {
                        match catch_lsp_panic(|| {
                            goto_definition::find_definition_in(source, position)
                        }) {
                            Ok(Some(range)) => {
                                let loc = Location::new(uri.clone(), range);
                                response =
                                    Response::new_ok(id, GotoDefinitionResponse::Scalar(loc));
                            }
                            Ok(None) => {}
                            Err(message) => {
                                eprintln!("RustyLR goto-definition panicked: {message}");
                            }
                        }
                    }
                    if worker.rust.query(
                        documents.get(&uri),
                        Query::Definition,
                        position,
                        &response,
                    ) {
                        continue;
                    }
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == lsp_types::request::References::METHOD {
                    let (id, params) = match cast_request::<lsp_types::request::References>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting references request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document_position.text_document.uri;
                    let position = params.text_document_position.position;

                    let mut response = Response::new_ok(id.clone(), serde_json::Value::Null);
                    if let Some(source) = documents.source(&uri) {
                        match catch_lsp_panic(|| references::find_references_in(source, position)) {
                            Ok(Some(locations)) => {
                                let mapped_locations = locations
                                    .into_iter()
                                    .map(|range| Location::new(uri.clone(), range))
                                    .collect::<Vec<_>>();
                                response = Response::new_ok(id, mapped_locations);
                            }
                            Ok(None) => {
                                response = Response::new_ok(id, Vec::<Location>::new());
                            }
                            Err(message) => {
                                eprintln!("RustyLR references panicked: {message}");
                            }
                        }
                    }
                    if worker.rust.query(
                        documents.get(&uri),
                        Query::References(params.context.include_declaration),
                        position,
                        &response,
                    ) {
                        continue;
                    }
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == lsp_types::request::SignatureHelpRequest::METHOD {
                    let (id, params) =
                        match cast_request::<lsp_types::request::SignatureHelpRequest>(req) {
                            Ok(res) => res,
                            Err(_) => continue,
                        };
                    let params = params.text_document_position_params;
                    let response = Response::new_ok(id, serde_json::Value::Null);
                    if worker.rust.query(
                        documents.get(&params.text_document.uri),
                        Query::Signature,
                        params.position,
                        &response,
                    ) {
                        continue;
                    }
                    connection.sender.send(Message::Response(response))?;
                } else if matches!(
                    req.method.as_str(),
                    PrepareRenameRequest::METHOD | Rename::METHOD
                ) {
                    let response = rename::respond(req, &documents, versioned_edits);
                    connection.sender.send(Message::Response(response))?;
                } else if call_hierarchy::handles(&req.method) {
                    let response = call_hierarchy::respond(req, &documents);
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == Completion::METHOD {
                    let (id, params) = match cast_request::<Completion>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting completion request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document_position.text_document.uri;
                    let position = params.text_document_position.position;
                    let response = if let Some(source) = documents.source(&uri) {
                        match catch_lsp_panic(|| completion::completions_in(source, position)) {
                            Ok(completions) => Response::new_ok(id, completions),
                            Err(message) => {
                                eprintln!("RustyLR completion panicked: {message}");
                                Response::new_ok(
                                    id,
                                    lsp_types::CompletionResponse::Array(Vec::new()),
                                )
                            }
                        }
                    } else {
                        Response::new_ok(id, lsp_types::CompletionResponse::Array(Vec::new()))
                    };
                    if worker.rust.query(
                        documents.get(&uri),
                        Query::Completion,
                        position,
                        &response,
                    ) {
                        continue;
                    }
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == HoverRequest::METHOD {
                    let (id, params) = match cast_request::<HoverRequest>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting hover request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document_position_params.text_document.uri;
                    let position = params.text_document_position_params.position;
                    let response = if let Some(source) = documents.source(&uri) {
                        match catch_lsp_panic(|| hover::hover_in(source, position)) {
                            Ok(hover) => Response::new_ok(id, hover),
                            Err(message) => {
                                eprintln!("RustyLR hover panicked: {message}");
                                Response::new_ok(id, Option::<Hover>::None)
                            }
                        }
                    } else {
                        Response::new_ok(id, Option::<Hover>::None)
                    };
                    if worker
                        .rust
                        .query(documents.get(&uri), Query::Hover, position, &response)
                    {
                        continue;
                    }
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == InlayHintRequest::METHOD {
                    let (id, params) = match cast_request::<InlayHintRequest>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting inlay hint request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document.uri;
                    let range = params.range;
                    let response = if let Some(source) = documents.source(&uri) {
                        match catch_lsp_panic(|| inlay_hint::inlay_hints_in(source, range)) {
                            Ok(hints) => Response::new_ok(id, Some(hints)),
                            Err(message) => {
                                eprintln!("RustyLR inlay hint panicked: {message}");
                                Response::new_ok(id, Option::<Vec<InlayHint>>::None)
                            }
                        }
                    } else {
                        Response::new_ok(id, Option::<Vec<InlayHint>>::None)
                    };
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == CodeActionRequest::METHOD {
                    let (id, params) = match cast_request::<CodeActionRequest>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting code action request: {:?}", e);
                            continue;
                        }
                    };

                    let actions = documents
                        .get(&params.text_document.uri)
                        .map(|doc| code_actions_for(doc, params, versioned_edits));
                    connection
                        .sender
                        .send(Message::Response(Response::new_ok(id, actions)))?;
                } else if req.method == Formatting::METHOD {
                    let (id, params) = match cast_request::<Formatting>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting formatting request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document.uri;
                    let response = if let Some(source) = documents.source(&uri) {
                        match catch_lsp_panic(|| formatter::formatting_in(source)) {
                            Ok(edits) => Response::new_ok(id, Some(edits)),
                            Err(message) => {
                                eprintln!("RustyLR formatting panicked: {message}");
                                Response::new_ok(id, Option::<Vec<lsp_types::TextEdit>>::None)
                            }
                        }
                    } else {
                        Response::new_ok(id, Option::<Vec<lsp_types::TextEdit>>::None)
                    };
                    connection.sender.send(Message::Response(response))?;
                } else if req.method == SemanticTokensFullRequest::METHOD {
                    let (id, params) = match cast_request::<SemanticTokensFullRequest>(req) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting semantic tokens request: {:?}", e);
                            continue;
                        }
                    };

                    let uri = params.text_document.uri;
                    let response = if semantic_tokens_enabled {
                        if let Some(source) = documents.source(&uri) {
                            match catch_lsp_panic(|| semantic_tokens::semantic_tokens_in(source)) {
                                Ok(Some(tokens)) => Response::new_ok(
                                    id,
                                    Some(lsp_types::SemanticTokensResult::Tokens(tokens)),
                                ),
                                Ok(None) => Response::new_ok(
                                    id,
                                    Option::<lsp_types::SemanticTokensResult>::None,
                                ),
                                Err(message) => {
                                    eprintln!("RustyLR semantic tokens panicked: {message}");
                                    Response::new_ok(
                                        id,
                                        Option::<lsp_types::SemanticTokensResult>::None,
                                    )
                                }
                            }
                        } else {
                            Response::new_ok(id, Option::<lsp_types::SemanticTokensResult>::None)
                        }
                    } else {
                        Response::new_ok(id, Option::<lsp_types::SemanticTokensResult>::None)
                    };
                    connection.sender.send(Message::Response(response))?;
                }
            }
            Message::Response(_resp) => {}
            Message::Notification(not) if not.method == Exit::METHOD => {
                // handle_shutdown consumes a normal exit. The stdio reader closes
                // its channel after forwarding this premature exit.
                disconnect_reason = "received exit before shutdown";
            }
            Message::Notification(not) => {
                if not.method == DidOpenTextDocument::METHOD {
                    let params = match cast_notification::<DidOpenTextDocument>(not) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting didOpen notification: {:?}", e);
                            continue;
                        }
                    };
                    let clear = documents.open(params.text_document, Instant::now());
                    publish_diagnostics(connection, clear)?;
                } else if not.method == DidChangeTextDocument::METHOD {
                    let params = match cast_notification::<DidChangeTextDocument>(not) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting didChange notification: {:?}", e);
                            continue;
                        }
                    };
                    // Each FULL change replaces the whole document. An
                    // incremental patch cannot be used as a snapshot.
                    let Some(change) = params.content_changes.into_iter().next_back() else {
                        continue;
                    };
                    if change.range.is_some() {
                        eprintln!(
                            "Ignoring a ranged change under full document sync for {}",
                            params.text_document.uri.as_str()
                        );
                        continue;
                    }
                    let clear = documents.change(params.text_document, change.text, Instant::now());
                    publish_diagnostics(connection, clear)?;
                } else if not.method == DidSaveTextDocument::METHOD {
                    let params = match cast_notification::<DidSaveTextDocument>(not) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting didSave notification: {:?}", e);
                            continue;
                        }
                    };
                    documents.save(&params.text_document.uri, Instant::now());
                } else if not.method == DidCloseTextDocument::METHOD {
                    let params = match cast_notification::<DidCloseTextDocument>(not) {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!("Error extracting didClose notification: {:?}", e);
                            continue;
                        }
                    };
                    worker.rust.close(&params.text_document.uri);
                    publish_diagnostics(connection, documents.close(params.text_document.uri))?;
                } else if not.method == lsp_types::notification::DidChangeConfiguration::METHOD {
                    let params = match cast_notification::<
                        lsp_types::notification::DidChangeConfiguration,
                    >(not)
                    {
                        Ok(res) => res,
                        Err(e) => {
                            eprintln!(
                                "Error extracting didChangeConfiguration notification: {:?}",
                                e
                            );
                            continue;
                        }
                    };
                    let mut enabled = None;
                    if let Some(rustylr) = params.settings.get("rustylr") {
                        if let Some(sem_toks) = rustylr.get("semanticTokens") {
                            if let Some(val) = sem_toks.get("enabled").and_then(|v| v.as_bool()) {
                                enabled = Some(val);
                            }
                        }
                    }
                    if enabled.is_none() {
                        if let Some(val) = params
                            .settings
                            .get("rustylr.semanticTokens.enabled")
                            .and_then(|v| v.as_bool())
                        {
                            enabled = Some(val);
                        }
                    }
                    if let Some(val) = enabled {
                        semantic_tokens_enabled = val;
                    }
                }
            }
        }
    }

    Err(disconnect_reason.into())
}

pub(super) fn completion_trigger_characters() -> Vec<String> {
    "%@$_(.: abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
        .chars()
        .map(|ch| ch.to_string())
        .collect()
}

#[cfg(test)]
mod tests;

fn publish_diagnostics(
    connection: &Connection,
    notification: Option<Notification>,
) -> Result<(), ServerError> {
    if let Some(notification) = notification {
        connection
            .sender
            .send(notification.into())
            .map_err(|_| "client disconnected while publishing diagnostics")?;
    }
    Ok(())
}

fn compile_diagnostics(
    source: &Source,
    conflict_links: bool,
    current: impl Fn() -> bool,
) -> Option<Vec<Diagnostic>> {
    match catch_lsp_panic(|| diagnostics::compile_if_current(source, conflict_links, current)) {
        Ok(diags) => diags,
        Err(message) => Some(vec![Diagnostic {
            range: Range::default(),
            severity: Some(DiagnosticSeverity::ERROR),
            code: None,
            code_description: None,
            source: Some("rusty_lr".to_string()),
            message: format!("RustyLR compiler panicked: {message}"),
            related_information: None,
            tags: None,
            data: None,
        }]),
    }
}

fn code_actions_for(
    doc: &documents::Document,
    params: lsp_types::CodeActionParams,
    versioned: bool,
) -> lsp_types::CodeActionResponse {
    // A filter also includes its descendants, e.g. refactor.rewrite for refactor.
    let requested = |kind: CodeActionKind| {
        params.context.only.as_ref().is_none_or(|only| {
            only.iter().any(|filter| {
                let filter = filter.as_str();
                filter.is_empty()
                    || kind
                        .as_str()
                        .strip_prefix(filter)
                        .is_some_and(|rest| rest.is_empty() || rest.starts_with('.'))
            })
        })
    };
    // Keep published fixes available even if foreground type analysis panics.
    let mut actions = Vec::new();
    if requested(CodeActionKind::QUICKFIX) && !params.context.diagnostics.is_empty() {
        match catch_lsp_panic(|| {
            let current = doc.current_diagnostics(params.context.diagnostics);
            code_action::code_actions_in(
                &doc.source,
                params.text_document.uri,
                versioned.then_some(doc.version),
                params.range,
                current,
            )
        }) {
            Ok(fixes) => actions = fixes,
            Err(message) => eprintln!("RustyLR quick fix panicked: {message}"),
        }
    }
    if versioned && requested(CodeActionKind::REFACTOR_REWRITE) {
        match catch_lsp_panic(|| explicit_type::action(doc, params.range)) {
            Ok(Some(action)) => actions.push(action.into()),
            Ok(None) => {}
            Err(message) => eprintln!("RustyLR type refactoring panicked: {message}"),
        }
    }
    actions
}

fn workspace_edit(
    uri: lsp_types::Uri,
    version: Option<i32>,
    edits: Vec<lsp_types::TextEdit>,
) -> lsp_types::WorkspaceEdit {
    use lsp_types::{
        DocumentChanges, OptionalVersionedTextDocumentIdentifier, TextDocumentEdit, WorkspaceEdit,
    };
    use std::collections::HashMap;
    // A document can change between offering and applying the action.
    if let Some(version) = version {
        WorkspaceEdit {
            document_changes: Some(DocumentChanges::Edits(vec![TextDocumentEdit {
                text_document: OptionalVersionedTextDocumentIdentifier::new(uri, version),
                edits: edits.into_iter().map(OneOf::Left).collect(),
            }])),
            ..Default::default()
        }
    } else {
        WorkspaceEdit::new(HashMap::from([(uri, edits)]))
    }
}

fn catch_lsp_panic<T: Send>(f: impl FnOnce() -> T) -> Result<T, String> {
    // The panic hook is process-wide. Leave it alone while requests and
    // diagnostics run concurrently. The default hook writes to stderr.
    let result = catch_unwind(AssertUnwindSafe(f)).map_err(panic_message);
    // Span locations retain every source in thread-local storage. Neither
    // the owned LSP result nor the document cache contains live spans.
    proc_macro2::extra::invalidate_current_thread_spans();
    result
}

fn panic_message(payload: Box<dyn std::any::Any + Send>) -> String {
    if let Some(message) = payload.downcast_ref::<&str>() {
        (*message).to_string()
    } else if let Some(message) = payload.downcast_ref::<String>() {
        message.clone()
    } else {
        "unknown panic payload".to_string()
    }
}

fn cast_request<R>(
    req: Request,
) -> Result<(RequestId, R::Params), lsp_server::ExtractError<Request>>
where
    R: lsp_types::request::Request,
    R::Params: serde::de::DeserializeOwned,
{
    req.extract(R::METHOD)
}

fn cast_notification<N>(
    not: Notification,
) -> Result<N::Params, lsp_server::ExtractError<Notification>>
where
    N: lsp_types::notification::Notification,
    N::Params: serde::de::DeserializeOwned,
{
    not.extract(N::METHOD)
}
