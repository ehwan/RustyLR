use super::super::position::Source;
use super::super::{Worker, event_loop, serve};
use crossbeam_channel::bounded;
use lsp_server::{Connection, Message, Notification, Request};
use lsp_types::PublishDiagnosticsParams;
use serde_json::{Value, json};
use std::thread;
use std::time::Duration;

mod call_hierarchy;

const TIMEOUT: Duration = Duration::from_secs(10);
const URI: &str = "file:///lifecycle.rustylr";
const VALID: &str = "%%\n%tokentype char;\n%start S;\nS: 'x';";
const CONFLICT: &str = include_str!("../../../../example/diagnostics/targets.rustylr");

fn compile_diagnostics(source: &Source) -> Vec<lsp_types::Diagnostic> {
    super::super::compile_diagnostics(source, true, || true).unwrap()
}

fn notify(client: &Connection, method: &str, params: Value) {
    let msg = Notification::new(method.into(), params);
    client.sender.send(msg.into()).unwrap();
}

fn open(client: &Connection, text: &str) {
    notify(
        client,
        "textDocument/didOpen",
        json!({
            "textDocument": {"uri":URI, "version":1, "text":text, "languageId":"rustylr"}
        }),
    );
}

fn change(client: &Connection, version: i32, changes: Value) {
    notify(
        client,
        "textDocument/didChange",
        json!({
            "textDocument": {"uri":URI, "version":version}, "contentChanges":changes
        }),
    );
}

fn request(client: &Connection, method: &str, params: Value) -> Value {
    let req = Request::new(1.into(), method.into(), params);
    client.sender.send(req.into()).unwrap();
    let message = client.receiver.recv_timeout(TIMEOUT).unwrap();
    let Message::Response(response) = message else {
        panic!("expected response, got {message:?}")
    };
    assert_eq!(response.id, 1.into());
    assert!(response.error.is_none(), "{response:?}");
    response.result.unwrap_or(Value::Null)
}

fn published(client: &Connection, version: Option<i32>) -> Vec<lsp_types::Diagnostic> {
    let message = client.receiver.recv_timeout(TIMEOUT).unwrap();
    let Message::Notification(notification) = message else {
        panic!("expected diagnostics, got {message:?}")
    };
    let params: PublishDiagnosticsParams = notification
        .extract("textDocument/publishDiagnostics")
        .unwrap();
    assert_eq!(params.uri.as_str(), URI);
    assert_eq!(params.version, version);
    params.diagnostics
}

fn actions(client: &Connection, diagnostic: &lsp_types::Diagnostic) -> Value {
    request(
        client,
        "textDocument/codeAction",
        json!({
            "textDocument":{"uri":URI}, "range":diagnostic.range,
            "context":{"diagnostics":[diagnostic]}
        }),
    )
}

fn shutdown(client: &Connection) {
    request(client, "shutdown", Value::Null);
    notify(client, "exit", Value::Null);
}

#[test]
fn delayed_results_cannot_overwrite_a_change_or_reopened_document() {
    let (client, server) = Connection::memory();
    // Hold each result until the server has acknowledged the next document
    // state. This tests the race without relying on compilation time.
    let (jobs, input) = bounded(1);
    let (output, results) = bounded(1);
    let worker = Worker::new(jobs, results);
    let session =
        thread::spawn(move || event_loop(&server, worker, Default::default(), false, false));
    let doc = json!({"textDocument":{"uri":URI}});
    let definition = || {
        request(
            &client,
            "textDocument/definition",
            json!({
                "textDocument":{"uri":URI}, "position":{"line":2,"character":7}
            }),
        )
    };

    open(&client, CONFLICT);
    let original = input.recv_timeout(TIMEOUT).unwrap();
    assert_eq!(original.text(), CONFLICT);
    assert!(!original.is_indexed());
    let tokens = request(&client, "textDocument/semanticTokens/full", doc.clone());
    assert!(!tokens["data"].as_array().unwrap().is_empty());
    assert!(!original.is_indexed());
    assert_eq!(definition()["range"]["start"]["line"], 3);
    assert!(original.is_indexed());
    change(&client, 4, json!([{"text":"broken"}, {"text":VALID}]));
    change(&client, 3, json!([{"text":"older"}]));
    change(&client, 4, json!([{"text":"duplicate"}]));
    change(
        &client,
        5,
        json!([{"text":"partial", "range":lsp_types::Range::default()}]),
    );
    notify(&client, "textDocument/didSave", doc.clone());
    assert_eq!(definition()["range"]["start"]["line"], 3);
    assert_eq!(original.grammar_start(), None);
    output.send(Some(compile_diagnostics(&original))).unwrap();
    assert_eq!(original.grammar_start(), Some(2));
    let edited = input.recv_timeout(TIMEOUT).unwrap();
    assert_eq!(edited.text(), VALID);
    assert!(edited.is_indexed());
    assert_eq!(edited.grammar_start(), None);

    notify(&client, "textDocument/didClose", doc.clone());
    assert!(published(&client, None).is_empty());
    change(&client, 6, json!([{"text":VALID}]));
    notify(&client, "textDocument/didSave", doc.clone());
    assert!(definition().is_null());
    open(&client, CONFLICT);
    change(&client, 4, json!([{"text":CONFLICT}]));
    notify(&client, "textDocument/didSave", doc.clone());
    assert_eq!(definition()["range"]["start"]["line"], 3);
    // Both jobs are for the same URI and client version 4.
    output.send(Some(Vec::new())).unwrap();
    let reopened = input.recv_timeout(TIMEOUT).unwrap();
    assert_eq!(reopened.text(), CONFLICT);
    assert!(reopened.is_indexed());
    assert!(!std::sync::Arc::ptr_eq(&original, &reopened));
    output.send(Some(compile_diagnostics(&reopened))).unwrap();
    let current = published(&client, Some(4));
    assert_eq!(current.len(), 2);
    assert!(current.iter().all(|d| d.related_information.is_some()));

    change(&client, 5, json!([{"text":VALID}]));
    assert!(published(&client, Some(5)).is_empty());
    notify(&client, "textDocument/didSave", doc);
    assert_eq!(input.recv_timeout(TIMEOUT).unwrap().text(), VALID);
    // An edit invalidates the publication before the next result arrives.
    assert_eq!(actions(&client, &current[0]), json!([]));
    // Shutdown must finish even if the last job never answers.
    shutdown(&client);
    session.join().unwrap().unwrap();
    assert!(output.send(Some(Vec::new())).is_err());
}

#[test]
fn only_current_published_quick_fixes_are_accepted() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    let init = request(
        &client,
        "initialize",
        json!({"capabilities":{"workspace":{"workspaceEdit":{"documentChanges":true}}}}),
    );
    let sync = &init["capabilities"]["textDocumentSync"];
    assert_eq!(sync["openClose"], true);
    assert_eq!(sync["change"], 1);
    assert_eq!(sync["save"], true);
    notify(&client, "initialized", json!({}));
    let crlf = format!("/* 한😀 */\r\n{}", CONFLICT.replace('\n', "\r\n"));
    open(&client, &crlf);
    let old = published(&client, Some(1)).remove(0);
    let fixes = actions(&client, &old);
    assert_eq!(fixes.as_array().unwrap().len(), 1);
    assert_eq!(fixes[0]["isPreferred"], false);
    assert_eq!(
        fixes[0]["title"],
        "Hide part of 1 conflict group, including confirmed ambiguity — `%allow reduce_reduce_conflict('c');`"
    );
    assert_eq!(
        fixes[0]["edit"]["documentChanges"][0]["textDocument"],
        json!({"uri":URI, "version":1})
    );
    let edit = &fixes[0]["edit"]["documentChanges"][0]["edits"][0];
    assert_eq!(edit["range"]["start"], json!({"line":2,"character":0}));
    assert_eq!(edit["range"]["end"], edit["range"]["start"]);
    assert!(edit["newText"].as_str().unwrap().ends_with("\r\n"));
    notify(
        &client,
        "textDocument/didClose",
        json!({"textDocument":{"uri":URI}}),
    );
    assert!(published(&client, None).is_empty());
    open(&client, &crlf);
    let mut current = published(&client, Some(1)).remove(0);
    assert_eq!(actions(&client, &old), json!([]));
    assert_eq!(actions(&client, &current).as_array().unwrap().len(), 1);
    let mut forged = current.clone();
    forged.data.as_mut().unwrap()["rustylr_impact"] = json!("safe");
    assert_eq!(actions(&client, &forged), json!([]));
    current.data.as_mut().unwrap()["rustylr_allow"] = json!("%allow unused_terminals;");
    assert_eq!(actions(&client, &current), json!([]));

    change(&client, 2, json!([{"text":VALID}]));
    assert!(published(&client, Some(2)).is_empty());
    // The timer must wake an idle connection and publish the clean result.
    assert!(published(&client, Some(2)).is_empty());
    assert_eq!(actions(&client, &old), json!([]));
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn parsing_recovers_after_an_unwind_on_the_same_thread() {
    let result = super::super::catch_lsp_panic(|| {
        let _tokens = "let x = 42;".parse::<proc_macro2::TokenStream>().unwrap();
        panic!("simulated analysis failure")
    });
    assert_eq!(result, Err("simulated analysis failure".to_owned()));
    assert!(compile_diagnostics(&Source::new(VALID)).is_empty());
    assert_eq!(compile_diagnostics(&Source::new(CONFLICT)).len(), 1);
}

#[test]
fn simple_edits_and_duplicate_opens_preserve_diagnostic_ownership() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    request(
        &client,
        "initialize",
        json!({"capabilities":{"workspace":{"workspaceEdit":{"documentChanges":false}}}}),
    );
    notify(&client, "initialized", json!({}));
    open(&client, CONFLICT);
    let old = published(&client, Some(1)).remove(0);
    assert!(old.related_information.is_none());
    let fixes = actions(&client, &old);
    let edit = &fixes[0]["edit"];
    assert!(edit["changes"][URI].is_array());
    assert!(edit.get("documentChanges").is_none());

    // A nonconforming client might skip close. Retire the previous
    // publication before sending replacement diagnostics for that URI.
    open(&client, CONFLICT);
    assert!(published(&client, Some(1)).is_empty());
    assert_eq!(published(&client, Some(1)).len(), 1);
    assert_eq!(actions(&client, &old), json!([]));
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn repetition_fixes_require_the_current_published_range_and_version() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    request(
        &client,
        "initialize",
        json!({"capabilities":{"workspace":{"workspaceEdit":{"documentChanges":true}}}}),
    );
    notify(&client, "initialized", json!({}));
    let src = "%%\r\n%tokentype char; %start S;\r\nS: 'a' /*😀*/ { 8 };";
    open(&client, src);
    let old = published(&client, Some(1)).remove(0);
    change(&client, 4, json!([{"text":src.replace('8', "9")}]));
    assert!(published(&client, Some(4)).is_empty());
    notify(
        &client,
        "textDocument/didSave",
        json!({"textDocument":{"uri":URI}}),
    );
    let current = published(&client, Some(4)).remove(0);
    assert_eq!(current.range, old.range);
    assert_eq!(actions(&client, &old), json!([]));

    let mut bad = current.clone();
    bad.range.start.character = 10; // between the emoji's surrogate halves
    assert_eq!(actions(&client, &bad), json!([]));
    bad.range = lsp_types::Range::new(current.range.end, current.range.start);
    assert_eq!(actions(&client, &bad), json!([]));
    bad.range.end.line = u32::MAX;
    assert_eq!(actions(&client, &bad), json!([]));

    let fixes = actions(&client, &current);
    let fixes = fixes.as_array().unwrap();
    assert_eq!(fixes.len(), 3);
    for fix in fixes {
        assert_eq!(
            fix["edit"]["documentChanges"][0]["textDocument"],
            json!({"uri":URI, "version":4})
        );
    }
    assert_eq!(
        fixes[0]["edit"]["documentChanges"][0]["edits"][0]["newText"],
        "{{ 9 }}"
    );
    assert_eq!(
        fixes[1]["edit"]["documentChanges"][0]["edits"][0]["newText"],
        ",9"
    );
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn symbols_survive_span_invalidation_but_not_edits_or_reopens() {
    use super::super::documents::{Documents, NextAnalysis};
    use super::super::{catch_lsp_panic, goto_definition, references, semantic_tokens};
    use lsp_types::{Position, TextDocumentItem, Uri, VersionedTextDocumentIdentifier};
    use std::sync::Arc;
    use std::time::Instant;

    let mut docs = Documents::default();
    let now = Instant::now();
    let uri: Uri = URI.parse().unwrap();
    let item = |text: &str| TextDocumentItem::new(uri.clone(), "rustylr".into(), 1, text.into());
    let start = Position::new(2, 7);
    docs.open(item(VALID), now);
    let NextAnalysis::Start(original) = docs.next_analysis(now) else {
        panic!("expected diagnostics");
    };
    // Finish the old job after an edit of exactly the same length.
    docs.change(
        VersionedTextDocumentIdentifier::new(uri.clone(), 2),
        VALID.replace("S:", "T:"),
        now,
    );
    let job = original.clone();
    let diagnostics = thread::spawn(move || compile_diagnostics(&job))
        .join()
        .unwrap();
    assert!(docs.finish(Some(diagnostics)).is_none());
    original.symbols_with(|| panic!("diagnostics should populate the index"));
    let decl = goto_definition::find_definition_in(&original, start).unwrap();
    assert_eq!(decl.start, Position::new(3, 0));
    let edited = docs.source(&uri).unwrap();
    assert_eq!(
        catch_lsp_panic(|| goto_definition::find_definition_in(edited, start)).unwrap(),
        None
    );
    edited.symbols_with(|| panic!("navigation should populate the index"));
    assert_eq!(references::find_references_in(edited, start), None);

    let weak = Arc::downgrade(&docs.get(&uri).unwrap().source);
    docs.close(uri.clone());
    assert!(weak.upgrade().is_none());
    let reopened = VALID.replace("S:", "  S:");
    docs.open(item(&reopened), now);
    let source = docs.source(&uri).unwrap();
    catch_lsp_panic(|| semantic_tokens::semantic_tokens_in(source))
        .unwrap()
        .unwrap();
    source.symbols_with(|| panic!("semantic tokens should populate the index"));
    let refs = references::find_references_in(source, start).unwrap();
    assert_eq!(refs.len(), 2);
    assert_eq!(refs[1].start, Position::new(3, 2));
}

#[test]
fn cached_partial_grammars_keep_lexical_highlighting_and_recovered_symbols() {
    use super::super::{catch_lsp_panic, goto_definition, semantic_tokens};
    use lsp_types::Position;

    let start = Position::new(2, 7);
    for (text, navigable) in [
        (format!("{VALID}\n%start ;"), true),
        (format!("{VALID}\nUnfinished:"), false),
        (VALID.replace("%%", ""), false),
        (format!("{VALID}\n{{"), false),
    ] {
        let src = Source::new(text);
        assert!(!compile_diagnostics(&src).is_empty());
        src.symbols_with(|| panic!("reuse the result even on failure"));
        let tokens = catch_lsp_panic(|| semantic_tokens::semantic_tokens_in(&src)).unwrap();
        assert_eq!(tokens, semantic_tokens::semantic_tokens(src.text()));
        if !src.text().ends_with('{') {
            assert!(!tokens.unwrap().data.is_empty());
        }
        assert_eq!(
            goto_definition::find_definition_in(&src, start).is_some(),
            navigable,
            "{}",
            src.text()
        );
    }
}

#[test]
fn rename_uses_current_utf16_ranges_and_negotiated_document_versions() {
    for versioned in [true, false] {
        let (client, server) = Connection::memory();
        let session = thread::spawn(move || serve(&server));
        let init = request(
            &client,
            "initialize",
            json!({
                "capabilities": {"workspace": {"workspaceEdit": {"documentChanges": versioned}},
                "textDocument": {"rename": {"prepareSupport": true}}}
            }),
        );
        assert_eq!(
            init["capabilities"]["renameProvider"]["prepareProvider"],
            true
        );
        notify(&client, "initialized", json!({}));
        let text =
            "%%\r\n%tokentype char;\r\n%start S;\r\nS(char): /*😀*/ 값 { 값 };\r\n값(char): 'x';";
        let prepare = |col| {
            request(
                &client,
                "textDocument/prepareRename",
                json!({
                    "textDocument":{"uri":URI}, "position":{"line":3,"character":col}
                }),
            )
        };
        let rename = |version| {
            let result = request(
                &client,
                "textDocument/rename",
                json!({
                    "textDocument":{"uri":URI}, "position":{"line":3,"character":16}, "newName":"항"
                }),
            );
            if versioned {
                assert!(result.get("changes").is_none());
                let doc = &result["documentChanges"][0];
                assert_eq!(doc["textDocument"], json!({"uri":URI, "version":version}));
                doc["edits"].clone()
            } else {
                assert!(result.get("documentChanges").is_none());
                result["changes"][URI].clone()
            }
        };
        open(&client, text);
        published(&client, Some(1));
        assert_eq!(
            prepare(16),
            json!({"placeholder":"값","range":{
                "start":{"line":3,"character":16}, "end":{"line":3,"character":17}
            }})
        );
        assert!(prepare(20).is_null()); // plain Rust
        let edits = rename(1);
        assert_eq!(edits.as_array().unwrap().len(), 2);
        assert_eq!(edits[0]["newText"], "값=항");
        assert_eq!(edits[0]["range"], prepare(16)["range"]);
        assert_eq!(edits[1]["range"]["start"], json!({"line":4,"character":0}));

        let changed = text.replace('값', "Item");
        change(&client, 4, json!([{"text":changed}]));
        change(&client, 3, json!([{"text":text}]));
        notify(
            &client,
            "textDocument/didSave",
            json!({"textDocument":{"uri":URI}}),
        );
        published(&client, Some(4));
        assert_eq!(rename(4)[0]["newText"], "Item=항");
        assert_eq!(prepare(17)["placeholder"], "Item");
        notify(
            &client,
            "textDocument/didClose",
            json!({"textDocument":{"uri":URI}}),
        );
        published(&client, None);
        assert!(prepare(16).is_null());
        open(&client, &text.replace('값', "Term"));
        published(&client, Some(1));
        assert_eq!(rename(1)[0]["newText"], "Term=항");
        shutdown(&client);
        session.join().unwrap().unwrap();
    }
}

#[test]
fn stopping_after_the_separator_skips_symbol_analysis_and_keeps_the_thread_usable() {
    let source = Source::new(CONFLICT);
    let result =
        super::super::compile_diagnostics(&source, true, || source.grammar_start().is_none());
    assert!(result.is_none());
    assert_eq!(source.grammar_start(), Some(2));
    let mut built = false;
    source.symbols_with(|| {
        built = true;
        None
    });
    assert!(built);
    assert_eq!(compile_diagnostics(&Source::new(CONFLICT)).len(), 1);
}

#[test]
fn list_fix_requires_the_current_publication() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    request(
        &client,
        "initialize",
        json!({"capabilities":{"workspace":{"workspaceEdit":{"documentChanges":true}}}}),
    );
    notify(&client, "initialized", json!({}));
    let src = "%%\r\n%tokentype char; %start S;\r\n/*😀*/ S(Vec<char>): 'a'+;";
    open(&client, src);
    let old = published(&client, Some(1)).remove(0);
    change(&client, 4, json!([{"text":src.replace('+', "*")}]));
    assert!(published(&client, Some(4)).is_empty());
    notify(
        &client,
        "textDocument/didSave",
        json!({"textDocument":{"uri":URI}}),
    );
    let current = published(&client, Some(4)).remove(0);
    assert_eq!(current.range, old.range);
    assert_eq!(actions(&client, &old), json!([]));
    let fixes = actions(&client, &current);
    let edit = &fixes[0]["edit"]["documentChanges"][0];
    assert_eq!(edit["textDocument"], json!({"uri":URI, "version":4}));
    assert_eq!(edit["edits"][0]["newText"], "_");
    assert_eq!(edit["edits"][0]["range"], json!(current.range));
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn explicit_type_uses_current_version_and_honors_code_action_filters() {
    for versioned in [true, false] {
        let (client, server) = Connection::memory();
        let session = thread::spawn(move || serve(&server));
        let init = request(
            &client,
            "initialize",
            json!({"capabilities":{"workspace":{"workspaceEdit":{"documentChanges":versioned}}}}),
        );
        assert_eq!(
            init["capabilities"]["codeActionProvider"]["codeActionKinds"],
            json!(["quickfix", "refactor.rewrite"])
        );
        notify(&client, "initialized", json!({}));
        let text = "%%\r\n%tokentype char; %start S;\r\n/*😀*/ S(_): 'a' { 8 };";
        let range = json!({"start":{"line":2,"character":9}, "end":{"line":2,"character":10}});
        let actions = |only: Value, diagnostics: Value| {
            request(
                &client,
                "textDocument/codeAction",
                json!({"textDocument":{"uri":URI}, "range":range,
                    "context":{"only":only,"diagnostics":diagnostics}}),
            )
        };
        let check = |only, diagnostics, version, ty| {
            let result = actions(only, diagnostics);
            if !versioned {
                assert_eq!(result, json!([]));
                return;
            }
            assert_eq!(result.as_array().unwrap().len(), 1);
            assert_eq!(result[0]["kind"], "refactor.rewrite");
            assert_eq!(
                result[0]["edit"]["documentChanges"],
                json!([{
                    "textDocument":{"uri":URI, "version":version},
                    "edits":[{"newText":ty, "range":range}]
                }])
            );
        };
        open(&client, text);
        let warnings = published(&client, Some(1));
        assert_eq!(warnings.len(), 1);
        check(
            json!(["refactor"]),
            json!(warnings),
            1,
            "Vec<char, $allocator>",
        );
        check(
            json!(["refactor.rewrite"]),
            json!([]),
            1,
            "Vec<char, $allocator>",
        );
        assert_eq!(actions(json!(["refactor.extract"]), json!([])), json!([]));
        let all = actions(Value::Null, json!(warnings));
        assert_eq!(all.as_array().unwrap().len(), if versioned { 4 } else { 3 });
        let fixes = actions(json!(["quickfix"]), json!(warnings));
        assert_eq!(fixes.as_array().unwrap().len(), 3);
        assert!(
            fixes
                .as_array()
                .unwrap()
                .iter()
                .all(|fix| fix["kind"] == "quickfix")
        );

        change(&client, 4, json!([{"text":text.replace(" { 8 }", "")}]));
        assert!(published(&client, Some(4)).is_empty());
        notify(
            &client,
            "textDocument/didSave",
            json!({"textDocument":{"uri":URI}}),
        );
        assert!(published(&client, Some(4)).is_empty());
        check(Value::Null, json!([]), 4, "char");
        notify(
            &client,
            "textDocument/didClose",
            json!({"textDocument":{"uri":URI}}),
        );
        published(&client, None);
        assert!(actions(Value::Null, json!([])).is_null());
        open(&client, &text.replace(" { 8 }", "?"));
        published(&client, Some(1));
        check(Value::Null, json!([]), 1, "Option<char>");
        shutdown(&client);
        session.join().unwrap().unwrap();
    }
}

#[test]
fn inference_error_links_to_values_and_actions_in_utf16() {
    let uri: lsp_types::Uri = URI.parse().unwrap();
    for (rules, primary, expected) in [
        (
            "S(_) : '('! Name ')' | Name ; Name(char): 'a';",
            "S(_)",
            &["Name ')'", "Name"][..],
        ),
        (
            "S(_) : 'a' 'b' | 'c' { convert($1) };",
            "S(_)",
            &["'a' 'b'", "{ convert($1) }"],
        ),
        (
            "S(_) : A; A(_) : 'a' 'b' | 'a';",
            "A(_)",
            &["A", "'a' 'b'", "'a'"],
        ),
        (
            "A(_) : 'a' 'b' | 'a'; S(_) : A;",
            "A(_)",
            &["'a' 'b'", "'a'"],
        ),
        (
            "%left 'x'; S(_) : 'x' %prec 'x' %dprec 2 { ($1,) } | { f() };",
            "S(_)",
            &["{ ($1,) }", "{ f() }"],
        ),
    ] {
        let text = format!("%%\r\n%tokentype char; %start S;\r\n/*🦀*/ {rules}");
        let source = Source::document(uri.clone(), text);
        let diagnostics = compile_diagnostics(&source);
        assert_eq!(diagnostics.len(), 1, "{diagnostics:?}");
        let diagnostic = &diagnostics[0];
        let slice = |range: lsp_types::Range| {
            &source.text()[source.offset(range.start)..source.offset(range.end)]
        };
        let start = source.text().find(primary).unwrap() + 1;
        assert_eq!(diagnostic.range, source.range(start..start + 3));
        let standalone = compile_diagnostics(&Source::new(source.text()));
        assert_eq!(standalone[0].message, diagnostic.message);
        assert!(standalone[0].related_information.is_none());
        let related = diagnostic.related_information.as_ref().unwrap();
        assert_eq!(related.len(), expected.len());
        for (info, &fragment) in related.iter().zip(expected) {
            assert_eq!(info.location.uri, uri);
            assert_eq!(slice(info.location.range), fragment);
        }
        assert!(diagnostic.data.is_none());
        assert!(
            super::super::code_action::code_actions_in(
                &source,
                uri.clone(),
                Some(1),
                diagnostic.range,
                diagnostics
            )
            .is_empty()
        );
    }
}

#[test]
fn conflict_links_are_bidirectional_and_keep_the_original_quick_fix() {
    for (rules, first, second, first_role, second_role) in [
        (
            "S: A 'b' | 'a' 'b';\r\n/*한😀*/ A: 'a';",
            (3, 9, 14),
            (2, 17, 26),
            "Finish `A` here",
            "Read 'b' here",
        ),
        (
            "S: A | B;\r\n/*한😀*/ A: 'a';\r\n/*한😀*/ B: 'a';",
            (3, 9, 14),
            (4, 9, 14),
            "1. Reduce to `A`",
            "2. Reduce to `B`",
        ),
    ] {
        let text = format!("%%\r\n%tokentype char; %start S; %optimize none;\r\n/*한😀*/ {rules}");
        let standalone = compile_diagnostics(&Source::new(&text));
        for enabled in [false, true] {
            let (client, server) = Connection::memory();
            let session = thread::spawn(move || serve(&server));
            request(
                &client,
                "initialize",
                json!({"capabilities":{"textDocument":{"publishDiagnostics":{"relatedInformation":enabled}}}}),
            );
            notify(&client, "initialized", json!({}));
            open(&client, &text);
            let diags = published(&client, Some(1));
            assert_eq!(diags.len(), if enabled { 2 } else { 1 }, "{diags:?}");
            let primary = &diags[0];
            assert_eq!(primary.range, standalone[0].range);
            assert_eq!(primary.message, standalone[0].message);
            assert_eq!(primary.severity, standalone[0].severity);
            assert_eq!(primary.code, standalone[0].code);
            let allow = &standalone[0].data.as_ref().unwrap()["rustylr_allow"];
            assert_eq!(&primary.data.as_ref().unwrap()["rustylr_allow"], allow);
            let fixes = actions(&client, primary);
            assert_eq!(
                fixes[0]["edit"]["changes"][URI][0]["newText"],
                format!("{}\r\n", allow.as_str().unwrap())
            );
            if enabled {
                let range = |(line, start, end)| {
                    lsp_types::Range::new(
                        lsp_types::Position::new(line, start),
                        lsp_types::Position::new(line, end),
                    )
                };
                assert_eq!(primary.range, range(first));
                assert_eq!(diags[1].range, range(second));
                assert_eq!(diags[1].severity, Some(lsp_types::DiagnosticSeverity::HINT));
                assert_eq!(diags[1].message, second_role);
                assert!(diags[1].data.is_none());
                for (d, target, role) in [
                    (primary, second, second_role),
                    (&diags[1], first, first_role),
                ] {
                    let links = d.related_information.as_ref().unwrap();
                    assert_eq!(links.len(), 1);
                    assert_eq!(links[0].location.uri.as_str(), URI);
                    assert_eq!(links[0].location.range, range(target));
                    assert_eq!(links[0].message, role);
                }
            } else {
                assert!(primary.related_information.is_none());
            }
            change(&client, 2, json!([{"text":VALID}]));
            assert!(published(&client, Some(2)).is_empty());
            assert_eq!(actions(&client, primary), json!([]));
            shutdown(&client);
            session.join().unwrap().unwrap();
        }
    }
}

#[test]
fn a_recursive_conflict_has_no_self_link() {
    let source = Source::document(
        URI.parse().unwrap(),
        "%%\n%tokentype char; %start E; E: E '+' E | 'n';".into(),
    );
    let diagnostics = compile_diagnostics(&source);
    assert_eq!(diagnostics.len(), 1);
    assert!(diagnostics[0].related_information.is_none());
}

#[test]
fn reductions_share_backlinks_across_lookaheads_but_keep_separate_fixes() {
    let check =
        |text: &str| compile_diagnostics(&Source::document(URI.parse().unwrap(), text.into()));
    let three = check(include_str!(
        "../../../../example/diagnostics/three.rustylr"
    ));
    assert_eq!(three.len(), 3);
    let links = three[0].related_information.as_ref().unwrap();
    assert_eq!(links.len(), 2);
    for (link, hint) in links.iter().zip(&three[1..]) {
        assert_eq!(link.location.range, hint.range);
        assert_eq!(link.message, hint.message);
        let back = hint.related_information.as_ref().unwrap();
        assert_eq!(back.len(), 1);
        assert_eq!(back[0].location.range, three[0].range);
    }

    let contexts = check(include_str!(
        "../../../../example/diagnostics/contexts.rustylr"
    ));
    assert_eq!(contexts.len(), 3);
    assert_ne!(contexts[0].data, contexts[1].data);
    assert_eq!(
        contexts[0].related_information,
        contexts[1].related_information
    );
    assert_eq!(contexts[2].related_information.as_ref().unwrap().len(), 1);
    assert_eq!(contexts[2].message, "2. Reduce to `B`");

    let order = check(include_str!(
        "../../../../example/diagnostics/order.rustylr"
    ));
    assert_eq!(order.len(), 2);
    assert!(order.iter().all(|d| d.related_information.is_none()));
}

#[test]
fn substitution_fix_edits_one_current_occurrence_and_rechecks_scope() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    request(
        &client,
        "initialize",
        json!({"capabilities":{"workspace":{"workspaceEdit":{"documentChanges":true}}}}),
    );
    notify(&client, "initialized", json!({}));
    let src = "%%\r\n%tokentype char; %start Expr;\r\nExpr(char): 'a' { /*🌱*/ let _: ($Exrp, $Exrp) = ($1, $1); $1 };";
    open(&client, src);
    let warnings = published(&client, Some(1));
    let [first, second] = warnings.as_slice() else {
        panic!("{warnings:?}")
    };
    let at = |range, diagnostics: Value| {
        request(
            &client,
            "textDocument/codeAction",
            json!({
                "textDocument":{"uri":URI}, "range":range, "context":{"diagnostics":diagnostics}
            }),
        )
    };
    let both = lsp_types::Range::new(first.range.start, second.range.end);
    let fixes = at(both, json!([first, second, first]));
    assert_eq!(fixes.as_array().unwrap().len(), 3);
    assert_ne!(fixes[0]["title"], fixes[2]["title"]);
    assert_eq!(fixes[1]["isPreferred"], false);
    assert_eq!(
        fixes[1]["edit"]["documentChanges"][0]["edits"][0]["newText"],
        "%allow substitution_typo(Exrp);\r\n"
    );
    for (i, warning) in [(0, first), (2, second)] {
        assert_eq!(fixes[i]["kind"], "quickfix");
        assert_eq!(fixes[i]["isPreferred"], true);
        assert_eq!(fixes[i]["diagnostics"], json!([warning]));
        assert_eq!(
            fixes[i]["edit"]["documentChanges"],
            json!([{
                "textDocument":{"uri":URI,"version":1},
                "edits":[{"range":warning.range,"newText":"$Expr"}]
            }])
        );
    }

    let mut echo = second.clone();
    echo.message = "translated".into();
    for cursor in [second.range.start, second.range.end] {
        let fixes = at(
            lsp_types::Range::new(cursor, cursor),
            json!([second, first]),
        );
        assert_eq!(fixes.as_array().unwrap().len(), 2);
        assert_eq!(fixes[0]["diagnostics"], json!([second]));
    }
    let middle =
        lsp_types::Position::new(second.range.start.line, second.range.start.character + 2);
    assert_eq!(
        at(
            lsp_types::Range::new(middle, second.range.end),
            json!([second])
        )[0]["isPreferred"],
        true
    );
    for range in [
        first.range,
        lsp_types::Range::new(first.range.end, second.range.start),
        lsp_types::Range::new(both.end, both.start),
    ] {
        let fixes = at(range, json!([second]));
        assert_eq!(fixes.as_array().unwrap().len(), 1);
        assert_eq!(fixes[0]["isPreferred"], false);
    }
    let fixes = at(second.range, json!([echo]));
    assert_eq!(fixes.as_array().unwrap().len(), 2);
    assert_eq!(fixes[0]["title"], "Replace `$Exrp` with `$Expr`");
    let edit = &fixes[0]["edit"]["documentChanges"][0]["edits"][0];
    let range: lsp_types::Range = serde_json::from_value(edit["range"].clone()).unwrap();
    let start = src.rfind("$Exrp").unwrap();
    assert_eq!(range, super::range_to_lsp_range(src, start..start + 5));
    let mut text = src.to_owned();
    text.replace_range(
        super::position_to_offset(src, range.start)..super::position_to_offset(src, range.end),
        edit["newText"].as_str().unwrap(),
    );
    assert!(text.contains("($Exrp, $Expr)"));

    for field in ["candidate", "name"] {
        let mut bad = echo.clone();
        bad.data.as_mut().unwrap()["rustylr_substitution"][field] = json!("other");
        assert_eq!(actions(&client, &bad), json!([]));
    }
    for field in ["rustylr_revision", "rustylr_index"] {
        let mut bad = echo.clone();
        bad.data.as_mut().unwrap()[field] = json!(99);
        assert_eq!(actions(&client, &bad), json!([]));
    }
    let mut no_source = second.clone();
    no_source.source = None;
    echo.code = None;
    for incomplete in [no_source, echo] {
        let fixes = actions(&client, &incomplete);
        assert_eq!(fixes.as_array().unwrap().len(), 1);
        assert_eq!(fixes[0]["isPreferred"], false);
    }
    echo = second.clone();
    echo.range = first.range;
    assert_eq!(actions(&client, &echo), json!([]));

    let recheck = |version, text: &str| {
        change(&client, version, json!([{"text":text}]));
        assert!(published(&client, Some(version)).is_empty());
        notify(
            &client,
            "textDocument/didSave",
            json!({"textDocument":{"uri":URI}}),
        );
        published(&client, Some(version))
    };
    let remaining = recheck(2, &text);
    assert_eq!(remaining.len(), 1);
    assert_eq!(remaining[0].range, first.range);
    assert_eq!(actions(&client, first), json!([]));
    // Same unknown name and span, different provider in the new grammar.
    let changed = recheck(3, &text.replace("Expr", "Expp"));
    assert_eq!(changed.len(), 1);
    assert_eq!(changed[0].range, first.range);
    assert_eq!(actions(&client, &remaining[0]), json!([]));
    let fixes = actions(&client, &changed[0]);
    let doc = &fixes[0]["edit"]["documentChanges"][0];
    assert_eq!(doc["textDocument"]["version"], 3);
    assert_eq!(doc["edits"][0]["newText"], "$Expp");
    assert!(recheck(4, &text.replace("$Exrp", "$Expr")).is_empty());
    assert_eq!(actions(&client, &changed[0]), json!([]));
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn unversioned_substitution_actions_keep_only_current_suppression() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    request(&client, "initialize", json!({"capabilities":{}}));
    notify(&client, "initialized", json!({}));
    let src = "%%\n%tokentype char; %start Expr; Expr: 'a' { let _: $Exrp = (); };";
    open(&client, src);
    let old = published(&client, Some(1)).remove(0);
    notify(
        &client,
        "textDocument/didClose",
        json!({"textDocument":{"uri":URI}}),
    );
    assert!(published(&client, None).is_empty());
    open(&client, src);
    let current = published(&client, Some(1)).remove(0);
    assert_eq!(actions(&client, &old), json!([]));
    let fixes = actions(&client, &current);
    assert_eq!(fixes.as_array().unwrap().len(), 1);
    assert_eq!(fixes[0]["isPreferred"], false);
    assert_eq!(
        fixes[0]["edit"]["changes"][URI][0]["newText"],
        "%allow substitution_typo(Exrp);\n"
    );
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn interactive_requests_share_one_parse_and_type_resolution_per_revision() {
    use super::super::{catch_lsp_panic, completion, grammar, hover, inlay_hint};
    use lsp_types::{Position, Range};
    let text = "%%\n%tokentype char;\n%start S;\nS(char): x='a' { x };";
    let source = Source::new(text);
    let binding = source.position(text.rfind("x }").unwrap());
    let pattern = source.position(text.find("'a'").unwrap());
    let full = Range::new(Position::default(), source.position(text.len()));
    let counts = || {
        (
            grammar::REQUEST_PARSES.get(),
            grammar::REQUEST_RESOLUTIONS.get(),
        )
    };
    let (parses, resolutions) = counts();
    let empty = Range::new(pattern, pattern);
    assert!(inlay_hint::inlay_hints_in(&source, empty).is_empty());
    assert_eq!(counts(), (parses, resolutions));
    for _ in 0..2 {
        for pos in [pattern, binding] {
            assert!(
                catch_lsp_panic(|| hover::hover_in(&source, pos))
                    .unwrap()
                    .is_some()
            );
            catch_lsp_panic(|| completion::completions_in(&source, pos)).unwrap();
            let hints =
                catch_lsp_panic(|| inlay_hint::inlay_hints_in(&source, Range::new(pos, full.end)))
                    .unwrap();
            assert_eq!(hints.len(), if pos == pattern { 2 } else { 0 });
        }
    }
    source.symbols_with(|| panic!("reuse the interactive parse for navigation"));
    assert_eq!(counts(), (parses + 1, resolutions + 1));
}

#[test]
fn interactive_results_follow_edits_recovery_and_reused_client_versions() {
    use super::super::documents::Documents;
    use super::super::{catch_lsp_panic, completion, grammar, hover, inlay_hint};
    use lsp_types::{
        CompletionResponse, HoverContents, InlayHintLabel, Position, Range, TextDocumentItem, Uri,
        VersionedTextDocumentIdentifier,
    };
    use std::sync::Arc;
    use std::time::Instant;

    let mut docs = Documents::default();
    let now = Instant::now();
    let uri: Uri = URI.parse().unwrap();
    let text = |ty| format!("%%\n%tokentype {ty};\n%token a A;\n%start S;\nS: x=a {{ x }};");
    let item = |ty| TextDocumentItem::new(uri.clone(), "rustylr".into(), 1, text(ty));
    let check = |source: &Source, ty: &str| {
        let pos = source.position(source.text().rfind("x }").unwrap());
        let info = catch_lsp_panic(|| hover::hover_in(source, pos))
            .unwrap()
            .unwrap();
        let HoverContents::Markup(markup) = info.contents else {
            panic!()
        };
        let expected = format!("x: {ty}");
        assert!(markup.value.contains(&expected), "{}", markup.value);
        let CompletionResponse::Array(items) =
            catch_lsp_panic(|| completion::completions_in(source, pos)).unwrap()
        else {
            panic!()
        };
        assert!(items.iter().any(|i| i.detail.as_ref() == Some(&expected)));
        let hints = catch_lsp_panic(|| {
            inlay_hint::inlay_hints_in(source, Range::new(Position::default(), pos))
        })
        .unwrap();
        assert!(
            matches!(&hints[0].label, InlayHintLabel::String(name) if *name == format!(": {ty}"))
        );
    };

    docs.open(item("Old"), now);
    let original = docs.source(&uri).unwrap();
    compile_diagnostics(original);
    let parses = grammar::REQUEST_PARSES.get();
    check(original, "Old");
    docs.save(&uri, now);
    docs.change(
        VersionedTextDocumentIdentifier::new(uri.clone(), 1),
        text("Ignored"),
        now,
    );
    check(docs.source(&uri).unwrap(), "Old");
    assert_eq!(grammar::REQUEST_PARSES.get(), parses + 1);

    let previous = Arc::downgrade(&docs.get(&uri).unwrap().source);
    for (version, suffix) in [(2, "{"), (3, "Bad:"), (4, "%start ;"), (5, "")] {
        let id = VersionedTextDocumentIdentifier::new(uri.clone(), version);
        docs.change(id, format!("{}\n{suffix}", text("New")), now);
        assert!(previous.upgrade().is_none());
        let source = docs.source(&uri).unwrap();
        let before = grammar::REQUEST_PARSES.get();
        if version < 4 {
            let pos = source.position(source.text().rfind("x }").unwrap());
            assert!(
                catch_lsp_panic(|| hover::hover_in(source, pos))
                    .unwrap()
                    .is_none()
            );
            let hints = catch_lsp_panic(|| {
                inlay_hint::inlay_hints_in(source, Range::new(Position::default(), pos))
            })
            .unwrap();
            assert!(hints.is_empty());
            let CompletionResponse::Array(items) =
                catch_lsp_panic(|| completion::completions_in(source, pos)).unwrap()
            else {
                panic!()
            };
            assert!(!items.iter().any(|i| i.label == "x"));
        } else {
            check(source, "New");
        }
        assert_eq!(grammar::REQUEST_PARSES.get(), before + 1);
    }
    let last = Arc::downgrade(&docs.get(&uri).unwrap().source);
    docs.close(uri.clone());
    assert!(last.upgrade().is_none());
    docs.open(item("End"), now);
    check(docs.source(&uri).unwrap(), "End");
}

#[test]
fn an_unresolved_grammar_keeps_syntax_without_repeating_type_resolution() {
    use super::super::{catch_lsp_panic, completion, grammar, hover, inlay_hint};
    use lsp_types::{CompletionResponse, HoverContents, Position, Range};

    let text = "%%\n%tokentype char;\n%start Missing;\nS: 's';";
    let source = Source::new(text);
    let before = grammar::REQUEST_RESOLUTIONS.get();
    let start = Position::new(3, 0);
    let end = source.position(text.len());
    let info = catch_lsp_panic(|| hover::hover_in(&source, start))
        .unwrap()
        .unwrap();
    let HoverContents::Markup(doc) = info.contents else {
        panic!()
    };
    assert!(doc.value.contains("Final type: unavailable"));
    let CompletionResponse::Array(items) =
        catch_lsp_panic(|| completion::completions_in(&source, Position::new(2, 7))).unwrap()
    else {
        panic!()
    };
    assert!(items.iter().any(|i| i.label == "S"));
    assert!(inlay_hint::inlay_hints_in(&source, Range::new(start, end)).is_empty());
    assert_eq!(grammar::REQUEST_RESOLUTIONS.get(), before + 1);
}

#[test]
fn document_symbols_negotiate_hierarchy_and_track_the_open_document() {
    for hierarchical in [true, false] {
        let (client, server) = Connection::memory();
        let session = thread::spawn(move || serve(&server));
        let capabilities = if hierarchical {
            json!({"textDocument":{"documentSymbol":{"hierarchicalDocumentSymbolSupport":true}}})
        } else {
            json!({})
        };
        let init = request(&client, "initialize", json!({"capabilities":capabilities}));
        assert_eq!(init["capabilities"]["documentSymbolProvider"], true);
        notify(&client, "initialized", json!({}));
        let doc = json!({"textDocument":{"uri":URI}});
        let outline = || request(&client, "textDocument/documentSymbol", doc.clone());
        open(
            &client,
            "%%\r\n%tokentype char;\r\n/*😀*/ %start 식;\r\n식: '😀' | 'x';",
        );
        assert!(published(&client, Some(1)).is_empty());
        let items = outline();
        assert_eq!(items[0]["name"], "%start 식");
        assert_eq!(items[1]["name"], "식");
        let start = json!({"start":{"line":2,"character":14},"end":{"line":2,"character":15}});
        let second = json!({"start":{"line":3,"character":10},"end":{"line":3,"character":13}});
        if hierarchical {
            assert_eq!(items.as_array().unwrap().len(), 2);
            assert_eq!(items[0]["selectionRange"], start);
            assert_eq!(items[1]["children"][1]["selectionRange"], second);
            assert_eq!(items[1]["children"][1]["name"], "2. 'x'");
        } else {
            assert_eq!(items.as_array().unwrap().len(), 4);
            assert_eq!(items[0]["location"], json!({"uri":URI,"range":start}));
            assert_eq!(items[3]["location"], json!({"uri":URI,"range":second}));
            assert_eq!(items[3]["name"], "2. 'x'");
            assert_eq!(items[3]["containerName"], "식");
        }
        change(
            &client,
            2,
            json!([{"text":"%%\n%start ;\n%merge Missing;\nS: 'a';"}]),
        );
        assert!(!published(&client, Some(2)).is_empty());
        let items = outline();
        assert_eq!(items[0]["name"], "%merge Missing");
        assert_eq!(items[1]["name"], "S");
        change(&client, 3, json!([{"text":"%%\nS: ("}]));
        assert!(published(&client, Some(3)).is_empty());
        assert!(!published(&client, Some(3)).is_empty());
        assert_eq!(outline(), json!([]));
        notify(&client, "textDocument/didClose", doc.clone());
        assert!(published(&client, None).is_empty());
        assert!(outline().is_null());
        open(&client, VALID);
        assert!(published(&client, Some(1)).is_empty());
        assert_eq!(outline()[0]["name"], "%start S");
        shutdown(&client);
        session.join().unwrap().unwrap();
    }
}

#[test]
fn document_symbols_use_the_shared_index_without_resolving_types() {
    use super::super::{document_symbol, grammar};
    use lsp_types::DocumentSymbolResponse;
    let src = r#"const TEXT: &str = "%% %token fake X;";
%%
%tokentype Token;
% /* ; */ token a Token::Value(";");
%start S;
S(i32): item=(a | ';') // trailing comment
        { let s = "; |"; 1 }
      | { 2 + 2 }
      | a /* ; */ %prec ';'
      | a
         "x  y";
%merge S { let t = lhs; t };
%start T;
T: S;
S: a;
%token a Token::Other;
%merge S;
"#;
    let source = Source::new(src);
    let parses = grammar::REQUEST_PARSES.get();
    let resolutions = grammar::REQUEST_RESOLUTIONS.get();
    let outline = || document_symbol::symbols(&source, URI.parse().unwrap(), true);
    let DocumentSymbolResponse::Nested(items) = outline() else {
        panic!()
    };
    source.symbols_with(|| panic!("outline should populate the navigation index"));
    assert_eq!(outline(), DocumentSymbolResponse::Nested(items.clone()));
    assert_eq!(grammar::REQUEST_PARSES.get(), parses + 1);
    assert_eq!(grammar::REQUEST_RESOLUTIONS.get(), resolutions);
    let names = items.iter().map(|s| s.name.as_str()).collect::<Vec<_>>();
    assert_eq!(
        names,
        [
            "%token a", "%start S", "S", "%merge S", "%start T", "T", "S", "%token a", "%merge S"
        ]
    );
    let text = |range: lsp_types::Range| &src[source.offset(range.start)..source.offset(range.end)];
    assert_eq!(
        text(items[0].range),
        r#"% /* ; */ token a Token::Value(";");"#
    );
    assert_eq!(text(items[0].selection_range), "a");
    assert_eq!(
        text(items[2].range),
        &src[src.find("S(i32)").unwrap()..src.find("\n%merge").unwrap()]
    );
    assert_eq!(text(items[3].range), "%merge S { let t = lhs; t };");
    assert_eq!(text(items[6].range), "S: a;");
    assert!(items[6].children.is_none());
    let children = items[2].children.as_ref().unwrap();
    assert_eq!(children.len(), 4);
    assert_eq!(children[0].name, "1. item=(a | ';')");
    assert_eq!(
        text(children[0].range),
        r#": item=(a | ';') // trailing comment
        { let s = "; |"; 1 }"#
    );
    assert_eq!(text(children[0].selection_range), "item=(a | ';')");
    assert_eq!(children[1].name, "2. ε");
    assert_eq!(text(children[1].selection_range), "|");
    assert_eq!(text(children[2].range), "| a /* ; */ %prec ';'");
    assert_eq!(children[3].name, r#"4. a "x  y""#);
    for child in children {
        assert!(items[2].range.start <= child.range.start && child.range.end <= items[2].range.end);
        assert!(
            child.range.start <= child.selection_range.start
                && child.selection_range.end <= child.range.end
        );
    }
}

#[test]
fn document_symbols_bound_recovered_alternatives_at_top_level_pipes() {
    use super::super::document_symbol;
    let src = "%% S: a | (x ; z) | x= | a <<< | b; T: a;";
    let source = Source::new(src);
    let lsp_types::DocumentSymbolResponse::Nested(items) =
        document_symbol::symbols(&source, URI.parse().unwrap(), true)
    else {
        panic!()
    };
    let text = |range: lsp_types::Range| &src[source.offset(range.start)..source.offset(range.end)];
    assert_eq!(text(items[0].range), "S: a | (x ; z) | x= | a <<< | b;");
    let children = items[0].children.as_ref().unwrap();
    assert_eq!(children[1].name, "2. (x ; z)");
    assert_eq!(children[2].name, "3. x=");
    assert_eq!(text(children[3].range), "| a <<<");
    assert_eq!(items[1].name, "T");
}
