use super::super::{Worker, compile_diagnostics, event_loop, serve};
use crossbeam_channel::bounded;
use lsp_server::{Connection, Message, Notification, Request};
use lsp_types::PublishDiagnosticsParams;
use serde_json::{Value, json};
use std::thread;
use std::time::Duration;

const TIMEOUT: Duration = Duration::from_secs(10);
const URI: &str = "file:///lifecycle.rustylr";
const VALID: &str = "%%\n%tokentype char;\n%start S;\nS: 'x';";
const CONFLICT: &str = include_str!("../../../../example/diagnostics/targets.rustylr");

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
    let session = thread::spawn(move || event_loop(&server, worker, false));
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
    assert_eq!(&*input.recv_timeout(TIMEOUT).unwrap(), CONFLICT);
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
    output.send(compile_diagnostics(CONFLICT)).unwrap();
    assert_eq!(&*input.recv_timeout(TIMEOUT).unwrap(), VALID);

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
    output.send(Vec::new()).unwrap();
    assert_eq!(&*input.recv_timeout(TIMEOUT).unwrap(), CONFLICT);
    output.send(compile_diagnostics(CONFLICT)).unwrap();
    assert_eq!(published(&client, Some(4)).len(), 1);

    change(&client, 5, json!([{"text":VALID}]));
    assert!(published(&client, Some(5)).is_empty());
    notify(&client, "textDocument/didSave", doc);
    assert_eq!(&*input.recv_timeout(TIMEOUT).unwrap(), VALID);
    // Shutdown must finish even if the last job never answers.
    shutdown(&client);
    session.join().unwrap().unwrap();
    assert!(output.send(Vec::new()).is_err());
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
    open(&client, CONFLICT);
    let old = published(&client, Some(1)).remove(0);
    let fixes = actions(&client, &old);
    assert_eq!(fixes.as_array().unwrap().len(), 1);
    assert_eq!(
        fixes[0]["edit"]["documentChanges"][0]["textDocument"],
        json!({"uri":URI, "version":1})
    );
    notify(
        &client,
        "textDocument/didClose",
        json!({"textDocument":{"uri":URI}}),
    );
    assert!(published(&client, None).is_empty());
    open(&client, CONFLICT);
    let mut current = published(&client, Some(1)).remove(0);
    assert_eq!(actions(&client, &old), json!([]));
    assert_eq!(actions(&client, &current).as_array().unwrap().len(), 1);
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
    assert!(compile_diagnostics(VALID).is_empty());
    assert_eq!(compile_diagnostics(CONFLICT).len(), 1);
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
