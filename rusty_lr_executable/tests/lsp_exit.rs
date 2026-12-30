use lsp_server::{Message, Notification, Request};
use serde_json::json;
use std::io::Read;
use std::process::{Command, Output, Stdio};
use std::thread;
use std::time::{Duration, Instant};

const COMMANDS: [&[&str]; 2] = [&["lsp", "--stdio"], &["lsp"]];

fn session() -> [Message; 4] {
    [
        Request::new(1.into(), "initialize".into(), json!({"capabilities": {}})).into(),
        Notification::new("initialized".into(), json!({})).into(),
        Request::new(2.into(), "shutdown".into(), ()).into(),
        Notification::new("exit".into(), ()).into(),
    ]
}

fn drain(mut pipe: impl Read + Send + 'static) -> thread::JoinHandle<Vec<u8>> {
    thread::spawn(move || {
        let mut data = Vec::new();
        pipe.read_to_end(&mut data).unwrap();
        data
    })
}

fn run(args: &[&str], messages: &[Message], close_stdin: bool) -> Output {
    let mut child = Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .args(args)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .unwrap();
    let stdout = drain(child.stdout.take().unwrap());
    let stderr = drain(child.stderr.take().unwrap());
    let mut stdin = child.stdin.take().unwrap();
    for msg in messages {
        msg.write(&mut stdin).unwrap();
    }
    if close_stdin {
        drop(stdin);
    }

    // Keep stdin open for clients that wait for the server to exit first.
    let deadline = Instant::now() + Duration::from_secs(10);
    let status = loop {
        if let Some(status) = child.try_wait().unwrap() {
            break status;
        }
        if Instant::now() >= deadline {
            let _ = child.kill();
            let _ = child.wait();
            panic!("server hung after {messages:?}");
        }
        thread::sleep(Duration::from_millis(10));
    };
    Output {
        status,
        stdout: stdout.join().unwrap(),
        stderr: stderr.join().unwrap(),
    }
}

fn assert_responses(output: &Output, expected: &[i32]) {
    let mut stdout = output.stdout.as_slice();
    for &id in expected {
        let Some(Message::Response(response)) = Message::read(&mut stdout).unwrap() else {
            panic!("expected response {id}: {output:?}");
        };
        assert_eq!(response.id, id.into());
        assert!(response.error.is_none(), "{response:?}");
    }
    assert!(stdout.is_empty(), "unexpected stdout: {stdout:?}");
}

#[test]
fn eof_before_initialization_is_a_failure() {
    for args in COMMANDS {
        let output = run(args, &[], true);
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        assert!(output.stdout.is_empty(), "{output:?}");
        let stderr = String::from_utf8_lossy(&output.stderr);
        assert!(stderr.contains("RustyLR language server error"), "{stderr}");
        assert!(stderr.contains("before initialization"), "{stderr}");
    }
}

#[test]
fn shutdown_and_exit_flush_both_responses_without_waiting_for_eof() {
    for args in COMMANDS {
        let output = run(args, &session(), false);
        assert_eq!(output.status.code(), Some(0), "{output:?}");
        assert_responses(&output, &[1, 2]);
        assert!(!String::from_utf8_lossy(&output.stderr).contains("RustyLR language server error"));
    }
}

#[test]
fn eof_during_the_session_fails_without_losing_replies() {
    let messages = session();
    for (count, diagnostic) in [
        (1, "before initialization"),
        (2, "before shutdown"),
        (3, "shutdown failed"),
    ] {
        for args in COMMANDS {
            let output = run(args, &messages[..count], true);
            assert_eq!(output.status.code(), Some(1), "{output:?}");
            assert!(
                String::from_utf8_lossy(&output.stderr).contains(diagnostic),
                "{output:?}"
            );
            assert_responses(&output, if count == 3 { &[1, 2] } else { &[1] });
        }
    }
}

#[test]
fn exit_without_shutdown_fails() {
    let [initialize, initialized, _, exit] = session();
    let messages = [initialize, initialized, exit];
    for args in COMMANDS {
        let output = run(args, &messages, false);
        assert_eq!(output.status.code(), Some(1), "{output:?}");
        assert!(String::from_utf8_lossy(&output.stderr).contains("exit before shutdown"));
        assert_responses(&output, &[1]);
    }
}

#[test]
fn exit_before_initialize_is_a_protocol_error() {
    let [_, _, _, exit] = session();
    let output = run(&["lsp", "--stdio"], &[exit], false);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(output.stdout.is_empty());
    let stderr = String::from_utf8_lossy(&output.stderr);
    assert!(stderr.contains("RustyLR language server error"), "{stderr}");
    assert!(!stderr.contains("client disconnected"), "{stderr}");
}

#[test]
fn invalid_handshake_does_not_wait_for_more_input() {
    // The peer remains connected after a fatal protocol error. The server
    // must be able to exit even if it cannot finish sending the first reply.
    let [initialize, _, shutdown, _] = session();
    let output = run(&["lsp", "--stdio"], &[initialize, shutdown], false);
    assert_eq!(output.status.code(), Some(1), "{output:?}");
    assert!(String::from_utf8_lossy(&output.stderr).contains("RustyLR language server error"));
}

#[test]
fn close_clears_diagnostics_before_shutdown_flushes_the_last_reply() {
    let uri = "file:///close.rustylr";
    let [initialize, initialized, shutdown, exit] = session();
    let open = Notification::new(
        "textDocument/didOpen".into(),
        json!({
            "textDocument": {"uri":uri, "version":1, "languageId":"rustylr", "text":"missing separator"}
        }),
    );
    let close = Notification::new(
        "textDocument/didClose".into(),
        json!({
            "textDocument": {"uri":uri}
        }),
    );
    let messages = [
        initialize,
        initialized,
        open.into(),
        close.into(),
        shutdown,
        exit,
    ];
    for args in COMMANDS {
        let output = run(args, &messages, false);
        assert_eq!(output.status.code(), Some(0), "{output:?}");
        let mut stdout = output.stdout.as_slice();
        let mut replies = Vec::new();
        let mut cleared = false;
        while let Some(message) = Message::read(&mut stdout).unwrap() {
            match message {
                Message::Response(response) => {
                    assert!(response.error.is_none());
                    if response.id == 2.into() {
                        assert!(cleared, "shutdown before clearing diagnostics");
                    }
                    replies.push(response.id);
                }
                Message::Notification(notification) => {
                    // The open analysis might finish before close is received.
                    assert!(!cleared, "diagnostics after close");
                    assert_eq!(notification.method, "textDocument/publishDiagnostics");
                    assert_eq!(notification.params["uri"], uri);
                    if notification.params.get("version").is_none() {
                        assert_eq!(notification.params["diagnostics"], json!([]));
                        cleared = true;
                    } else {
                        assert_eq!(notification.params["version"], 1);
                    }
                }
                Message::Request(req) => panic!("unexpected request {req:?}"),
            }
        }
        assert_eq!(replies, [1.into(), 2.into()]);
    }
}

#[test]
fn grammar_set_hovers_require_the_flag_and_follow_edits() {
    let [initialize, initialized, shutdown, exit] = session();
    let uri = "file:///sets.rustylr";
    let hover = |id: i32| {
        Request::new(
            id.into(),
            "textDocument/hover".into(),
            json!({
                "textDocument":{"uri":uri}, "position":{"line":2,"character":7}
            }),
        )
        .into()
    };
    let grammar = |token| format!("%%\n%tokentype char;\n%start S;\nS: '{token}';");
    let messages = [
        initialize,
        initialized,
        Notification::new(
            "textDocument/didOpen".into(),
            json!({
                "textDocument":{"uri":uri,"languageId":"rustylr","version":1,"text":grammar('a')}
            }),
        )
        .into(),
        hover(3),
        Notification::new(
            "textDocument/didChange".into(),
            json!({
                "textDocument":{"uri":uri,"version":2}, "contentChanges":[{"text":grammar('b')}]
            }),
        )
        .into(),
        hover(4),
        shutdown,
        exit,
    ];
    for enabled in [false, true] {
        let mut args = vec!["lsp", "--stdio"];
        if enabled {
            args.push("--grammar-sets");
        }
        let output = run(&args, &messages, false);
        assert!(output.status.success(), "{output:?}");
        let mut stdout = output.stdout.as_slice();
        let mut hovers = Vec::new();
        while let Some(message) = Message::read(&mut stdout).unwrap() {
            if let Message::Response(response) = message
                && (response.id == 3.into() || response.id == 4.into())
            {
                let value = response.result.unwrap();
                hovers.push(value["contents"]["value"].as_str().unwrap().to_owned());
            }
        }
        assert_eq!(hovers.len(), 2);
        for (doc, token) in hovers.iter().zip(['a', 'b']) {
            assert!(doc.contains("Start symbol `S`"));
            assert_eq!(doc.contains("FIRST"), enabled);
            if enabled {
                assert!(doc.contains(&format!("FIRST = `'{token}'`\n")), "{doc}");
            }
        }
    }
}
