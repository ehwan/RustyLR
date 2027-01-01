use super::*;
use lsp_server::{Connection, Notification, Request};
use lsp_types::{Range, TextDocumentItem};
use std::{
    fs,
    time::{Duration, Instant},
};

const GRAMMAR: &str = "use super::{State, Value};
pub fn helper(item: &State) -> Value { /*🍏*/ item.touch() }
%%
%tokentype char;
%start S;
S(Value): child=Item { /*🦀*/ child.touch() };
Item(State): 'x' { State };";

fn span(src: &Source, needle: &str) -> Range {
    let i = src.text().find(needle).unwrap();
    src.range(i..i + needle.len())
}

#[test]
fn maps_only_copied_sections_and_binding_definitions() {
    let text = GRAMMAR
        .replace("child.touch()", r#"let _ = ("$1", @child, @0); $1.touch()"#)
        .replace('\n', "\r\n");
    let src = Source::new(&text);
    let view = Projection::new(&text).unwrap();
    let rust = &view.rust;
    assert!(
        rust.text()
            .contains(r#"("$1", __rustylr_loc1, __rustylr_loc0); child.touch()"#),
        "{}",
        rust.text()
    );
    let prelude = span(&src, "item.touch");
    assert_eq!(
        view.range(&src, span(rust, "item.touch"), false),
        Some(prelude)
    );
    assert_eq!(
        view.position(&src, prelude.start),
        Some(span(rust, "item.touch").start)
    );
    assert_eq!(
        view.range(&src, span(rust, "child"), true),
        Some(span(&src, "child"))
    );
    assert_eq!(view.range(&src, span(rust, "child"), false), None);
    assert_eq!(view.range(&src, span(rust, "child.touch"), false), None);
    assert_eq!(view.position(&src, span(&src, "%start").start), None);
    assert_eq!(view.range(&src, span(rust, "__rustylr_loc0"), false), None);
    assert_eq!(
        view.range(
            &src,
            Range::new(Position::new(0, 0), Position::new(0, 9999)),
            false
        ),
        None
    );
}

#[test]
fn parent_is_a_navigation_target_but_never_a_grammar_diagnostic() {
    let src = Source::new(GRAMMAR);
    let mut view = Projection::new(GRAMMAR).unwrap();
    view.embed("mod __rustylr_editor {}\r\npub struct State; // 🦀");
    let parent = span(&view.rust, "State");
    let generated = span(&view.rust, "mod __rustylr_editor_ {");
    let action = span(&view.rust, "child.touch");
    let map = Mapping {
        projection: &view,
        source: &src,
        target: &file_uri(&std::env::temp_dir().join("lib.rs")).unwrap(),
    };
    let definitions = map
        .response(
            Query::Definition,
            json!([
                {"uri":map.target, "range":parent},
                {"uri":map.target, "range":generated}
            ]),
            Position::default(),
            &Value::Null,
        )
        .unwrap();
    assert_eq!(definitions, json!([{"uri":map.target,"range":parent}]));
    let diagnostics = map.diagnostics(json!({"items":[
        {"range":parent,"message":"parent"},
        {"range":generated,"message":"wrapper"},
        {"range":action,"message":"action"}
    ]}));
    assert_eq!(diagnostics.len(), 1);
    assert_eq!(diagnostics[0].range, span(&src, "child.touch"));
}

#[test]
fn unmatched_call_keeps_other_section_and_original_text() {
    for (which, other) in [("item", "child"), ("child", "item")] {
        let call = format!("{which}.touch(");
        let text = GRAMMAR.replace(&format!("{call})"), &call);
        let view = Projection::new(&text).unwrap();
        assert!(view.rust.text().contains(&format!("{call} }}")));
        let src = Source::new(text);
        assert!(
            view.position(&src, span(&src, &format!("{other}.touch")).start)
                .is_some()
        );
    }
}

#[test]
fn explicit_owner_wins_and_ambiguous_files_are_not_guessed() {
    let root = tempfile::tempdir().unwrap();
    let grammar = root.path().join("a #🦀.rustylr");
    let uri: Uri = file_uri(&grammar).unwrap().parse().unwrap();
    assert_eq!(file_path(&uri).unwrap(), grammar);
    let mut cfg = Config {
        root: root.path().into(),
        command: PathBuf::new(),
        owners: HashMap::new(),
        parents: HashMap::new(),
    };
    fs::write(root.path().join("Cargo.toml"), "").unwrap();
    let expanded = grammar.with_file_name("a #🦀_expanded.rs");
    fs::write(&expanded, "").unwrap();
    assert_eq!(cfg.context(&grammar, false).file, expanded);
    assert!(cfg.context(&grammar, false).automatic_owner);
    fs::write(grammar.with_extension("rs"), "").unwrap();
    assert!(
        cfg.context(&grammar, false)
            .hint
            .unwrap()
            .contains("owners")
    );
    cfg.owners
        .insert("a #🦀.rustylr".into(), "a #🦀_expanded.rs".into());
    assert_eq!(cfg.context(&grammar, true).file, expanded);
    assert!(!cfg.context(&grammar, false).automatic_owner);
}

#[test]
fn selects_a_unique_parent_or_suggests_an_explicit_choice() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    let src = root.join("src");
    fs::create_dir(&src).unwrap();
    fs::write(root.join("Cargo.toml"), "").unwrap();
    let grammar = src.join("p.rustylr");
    let mut cfg = Config::parse(&json!({"rootUri":file_uri(root).unwrap(),
        "initializationOptions":{"rustAnalyzer":{"enabled":true,"command":std::env::current_exe().unwrap()}}
    })).unwrap();
    fs::write(src.join("main.rs"), "fn main() {}").unwrap();
    assert_eq!(
        cfg.context(&grammar, false).parent.as_deref(),
        Some("fn main() {}")
    );
    fs::write(src.join("lib.rs"), "pub struct A;").unwrap();
    let ambiguous = cfg.context(&grammar, false);
    assert!(ambiguous.manifest.is_none());
    assert!(ambiguous.hint.unwrap().contains("parents"));
    cfg.parents
        .insert("src/p.rustylr".into(), "src/lib.rs".into());
    assert_eq!(
        cfg.context(&grammar, false).parent.as_deref(),
        Some("pub struct A;")
    );
    cfg.parents
        .insert("src/p.rustylr".into(), "../lib.rs".into());
    assert!(cfg.context(&grammar, false).manifest.is_none());
}

#[test]
fn only_local_workspace_files_select_a_project() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path().join("project");
    fs::create_dir(&root).unwrap();
    let grammar = root.join("a.rustylr");
    let module = root.join("a.rs");
    fs::write(&module, "").unwrap();
    fs::write(tmp.path().join("Cargo.toml"), "").unwrap();
    let cfg = Config {
        root: root.clone(),
        command: PathBuf::new(),
        owners: HashMap::new(),
        parents: HashMap::new(),
    };
    assert!(cfg.contains(&grammar));
    assert_eq!(cfg.manifest(&module), None);
    assert!(!cfg.contains(&root.join("../a.rustylr")));
    for invalid in ["../a.rs", module.to_str().unwrap()] {
        assert!(cfg.configured_file(invalid).is_none());
    }
    for uri in [
        "file://remote/project/a.rustylr",
        "file:///project/%2E%2E/a.rustylr",
    ] {
        assert!(file_path(&uri.parse().unwrap()).is_none());
    }
    assert_eq!(executable("./rust-analyzer"), None);
    #[cfg(unix)]
    {
        use std::os::unix::fs::symlink;
        symlink(tmp.path().join("Cargo.toml"), root.join("Cargo.toml")).unwrap();
        assert_eq!(cfg.manifest(&module), None);
        symlink(tmp.path().join("Cargo.toml"), root.join("linked.rs")).unwrap();
        assert!(cfg.configured_file("linked.rs").is_none());
        symlink(tmp.path().join("missing"), &grammar).unwrap();
        assert!(!cfg.contains(&grammar));
    }
}

#[test]
fn valid_diagnostics_survive_malformed_items_and_side_effects_are_dropped() {
    let src = Source::new(GRAMMAR);
    let view = Projection::new(GRAMMAR).unwrap();
    let map = Mapping {
        projection: &view,
        source: &src,
        target: "file:///overlay.rs",
    };
    let range = span(&view.rust, "item.touch");
    let original = span(&src, "item.touch");
    let ds = map.diagnostics(json!({"items":[
        {"message":"missing range"},
        {"message":"valid","range":range,"data":123,
         "relatedInformation":[{"location":{"uri":map.target,"range":range},"message":"generated"}]}
    ]}));
    assert_eq!(ds.len(), 1);
    assert_eq!(ds[0].range, original);
    assert!(ds[0].related_information.is_none() && ds[0].data.is_none());

    let edit = json!({"range":range,"newText":"touch"});
    let result = map.response(Query::Completion, json!([
        {"label":"touch","textEdit":edit,"data":123,
         "command":{"title":"secondary command","command":"example"}},
        {"label":"extra import","textEdit":edit,"additionalTextEdits":[edit]},
        {"label":"elsewhere","textEdit":{"range":span(&view.rust,"helper"),"newText":"other"}}
    ]), original.end, &Value::Null).unwrap();
    assert_eq!(result.as_array().unwrap().len(), 1);
    assert_eq!(result[0]["textEdit"]["range"], json!(original));
    assert!(result[0].get("command").is_none() && result[0].get("data").is_none());
}

#[test]
fn old_overlay_cannot_publish_after_reopen_even_with_same_version() {
    let uri: Uri = "file:///example.rustylr".parse().unwrap();
    let mut docs = Documents::default();
    let item = TextDocumentItem::new(uri.clone(), "rustylr".into(), 1, GRAMMAR.into());
    docs.open(item.clone(), Instant::now());
    let mut reply = Reply {
        uri: uri.clone(),
        revision: docs.get(&uri).unwrap().revision,
        response: None,
        diagnostics: vec![Diagnostic::default()],
    };
    docs.close(uri.clone());
    docs.open(item, Instant::now());
    reply.response = Some(Response::new_ok(9.into(), "old"));
    let revision = reply.revision;
    let Some(Message::Response(response)) = reply.finish(&mut docs) else {
        panic!()
    };
    assert_eq!(response.error.unwrap().code, -32801);
    let stale = Reply {
        uri,
        revision,
        response: None,
        diagnostics: vec![Diagnostic::default()],
    };
    assert!(stale.finish(&mut docs).is_none());
}

fn receive(client: &Connection) -> Message {
    client
        .receiver
        .recv_timeout(Duration::from_secs(45))
        .unwrap()
}

fn request(client: &Connection, method: &str, params: Value) -> Value {
    let req = Request::new(1.into(), method.into(), params);
    client.sender.send(req.into()).unwrap();
    loop {
        match receive(client) {
            Message::Response(r) => {
                assert!(r.error.is_none(), "{r:?}");
                return r.result.unwrap_or_default();
            }
            Message::Notification(n) => {
                assert!(n.params["uri"].as_str().unwrap().ends_with(".rustylr"))
            }
            _ => panic!(),
        }
    }
}

fn notify(client: &Connection, method: &str, params: Value) {
    client
        .sender
        .send(Notification::new(method.into(), params).into())
        .unwrap();
}

fn grammar_fallback(root: &Path, command: &Path) {
    let (client, server) = Connection::memory();
    let handle = thread::spawn(move || super::super::serve(&server).unwrap());
    request(
        &client,
        "initialize",
        json!({
            "rootUri":file_uri(root).unwrap(), "capabilities":{},
            "initializationOptions":{"rustAnalyzer":{"enabled":true, "command":command}}
        }),
    );
    notify(&client, "initialized", json!({}));
    let uri = file_uri(&root.join("parser.rustylr")).unwrap();
    let doc = json!({"uri":uri});
    notify(
        &client,
        "textDocument/didOpen",
        json!({
            "textDocument":{"uri":uri,"languageId":"rustylr","version":1,"text":GRAMMAR}
        }),
    );
    for line in [1, 5, 1] {
        let pos = if line == 1 { 57 } else { 42 };
        let result = request(
            &client,
            "textDocument/signatureHelp",
            json!({
                "textDocument":doc, "position":Position::new(line,pos)
            }),
        );
        assert!(result.is_null());
    }
    let definition = request(
        &client,
        "textDocument/definition",
        json!({
            "textDocument":doc, "position":Position::new(5,17)
        }),
    );
    assert_eq!(definition["uri"], uri);
    assert_eq!(definition["range"]["start"]["line"], 6);
    notify(
        &client,
        "textDocument/didChange",
        json!({
            "textDocument":{"uri":uri,"version":2},
            "contentChanges":[{"text":GRAMMAR.replace("child=Item", "child=Missing")}]
        }),
    );
    loop {
        let Message::Notification(n) = receive(&client) else {
            panic!()
        };
        assert_eq!(n.params["uri"], uri);
        if n.params["version"] == 2 && !n.params["diagnostics"].as_array().unwrap().is_empty() {
            assert!(
                n.params["diagnostics"]
                    .as_array()
                    .unwrap()
                    .iter()
                    .all(|d| d["source"] == "rusty_lr")
            );
            break;
        }
    }
    request(&client, "shutdown", Value::Null);
    notify(&client, "exit", Value::Null);
    handle.join().unwrap();
}

#[test]
fn missing_server_preserves_grammar_navigation_and_diagnostics() {
    let dir = tempfile::tempdir().unwrap();
    grammar_fallback(dir.path(), &dir.path().join("missing-server"));
    assert_eq!(fs::read_dir(dir.path()).unwrap().count(), 0);
}

#[cfg(unix)]
#[test]
fn broken_proxy_is_not_restarted_on_each_request() {
    use std::os::unix::fs::PermissionsExt;
    let dir = tempfile::tempdir().unwrap();
    let proxy = dir.path().join("rust-analyzer");
    fs::write(&proxy, "#!/bin/sh\necho started >> \"$0.log\"\nexit 1\n").unwrap();
    fs::set_permissions(&proxy, fs::Permissions::from_mode(0o700)).unwrap();
    grammar_fallback(dir.path(), &proxy);
    assert_eq!(
        fs::read_to_string(proxy.with_extension("log")).unwrap(),
        "started\n"
    );
}

#[test]
#[ignore = "needs rust-analyzer and rust-src, set RA to the server executable"]
fn detached_first_hover_uses_the_standard_library_without_creating_files() {
    let tmp = tempfile::tempdir().unwrap();
    let root = tmp.path();
    let (client, server) = Connection::memory();
    let handle = thread::spawn(move || super::super::serve(&server).unwrap());
    request(
        &client,
        "initialize",
        json!({
            "rootUri":file_uri(root).unwrap(),"capabilities":{},
            "initializationOptions":{"rustAnalyzer":{"enabled":true,"command":std::env::var("RA").unwrap_or_default()}}
        }),
    );
    notify(&client, "initialized", json!({}));
    let uri = file_uri(&root.join("parser.rustylr")).unwrap();
    let text = "fn f(s: &str) -> usize { s.len() }\n%%\n%tokentype char;\n%start S;\nS: 'a';";
    notify(
        &client,
        "textDocument/didOpen",
        json!({
            "textDocument":{"uri":uri,"languageId":"rustylr","version":1,"text":text}
        }),
    );
    let hover = request(
        &client,
        "textDocument/hover",
        json!({
            "textDocument":{"uri":uri},"position":Position::new(0, text.find("len").unwrap() as u32 + 1)
        }),
    );
    assert!(
        hover["contents"]["value"]
            .as_str()
            .is_some_and(|s| s.contains("fn len")),
        "{hover}"
    );
    assert_eq!(fs::read_dir(root).unwrap().count(), 0);
    request(&client, "shutdown", Value::Null);
    notify(&client, "exit", Value::Null);
    handle.join().unwrap();
    assert_eq!(fs::read_dir(root).unwrap().count(), 0);
}

#[test]
#[ignore = "needs rust-analyzer and rust-src, set RA to the server executable"]
fn two_modules_over_real_stdio() {
    real_session(false, false);
    real_session(true, false);
    real_session(false, true);
}

fn real_session(stale: bool, inline: bool) {
    let tmp = tempfile::Builder::new()
        .prefix("rustylr editor ")
        .tempdir()
        .unwrap();
    let root = tmp.path();
    fs::write(
        root.join("Cargo.toml"),
        "[package]\nname='driver'\nversion='0.1.0'\nedition='2024'\n[workspace]\n",
    )
    .unwrap();
    fs::write(
        root.join("build.rs"),
        r#"fn main() { std::fs::write("build-ran", "ran").unwrap(); }"#,
    )
    .unwrap();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        let wrapper = root.join("wrapper");
        fs::write(&wrapper, "#!/bin/sh\ntouch \"$0-ran\"\nexec \"$@\"\n").unwrap();
        fs::set_permissions(&wrapper, fs::Permissions::from_mode(0o700)).unwrap();
        fs::create_dir(root.join(".cargo")).unwrap();
        fs::write(
            root.join(".cargo/config.toml"),
            "[build]\nrustc-wrapper = './wrapper'\nrustc-workspace-wrapper = './wrapper'\n",
        )
        .unwrap();
    }
    let lock = "version = 4\n[[package]]\nname = 'driver'\nversion = '0.0.1'\n";
    if stale {
        fs::write(root.join("Cargo.lock"), lock).unwrap();
    }
    let src = root.join("src");
    fs::create_dir(&src).unwrap();
    fs::write(src.join("lib.rs"), "pub mod left; pub mod right;").unwrap();
    let mut saved = Vec::new();
    for (owner, ty, value) in [("left", "u8", "1"), ("right", "bool", "true")] {
        fs::create_dir(src.join(owner)).unwrap();
        let mut parent = format!(
            "pub type Value = {ty}; pub struct State; impl State {{ pub fn touch(&self) -> {ty} {{ {value} }} }}"
        );
        if inline {
            // The parent can already contain an inline parser and even an
            // unrelated item matching the private wrapper's preferred name.
            parent.push_str(" pub mod parser {} mod __rustylr_editor {}");
            if owner == "right" {
                let stray = src.join(owner).join("parser.rs");
                fs::write(&stray, "// not linked").unwrap();
                saved.push((stray, "// not linked".to_string()));
            }
        } else if owner == "left" {
            fs::write(src.join(owner).join("parser.rs"), "// saved module").unwrap();
            parent.push_str(" pub mod parser;");
        } else {
            let wrapper = src.join(owner).join("parser_expanded.rs");
            let include = r#"include!(concat!(env!("OUT_DIR"), "/parser.rs"));"#;
            fs::write(&wrapper, include).unwrap();
            saved.push((wrapper, include.to_string()));
            parent.push_str(" pub mod parser_expanded;");
        }
        let path = src.join(format!("{owner}.rs"));
        fs::write(&path, &parent).unwrap();
        saved.push((path, parent));
    }
    let (client, server) = Connection::memory();
    let handle = thread::spawn(move || super::super::serve(&server).unwrap());
    request(
        &client,
        "initialize",
        json!({"rootUri":file_uri(root).unwrap(),"capabilities":{},
        "initializationOptions":{"rustAnalyzer":{"enabled":true,"command":std::env::var("RA").unwrap_or_default()}}}),
    );
    notify(&client, "initialized", json!({}));
    for (owner, ty) in [("left", "u8"), ("right", "bool")] {
        let uri = file_uri(&src.join(owner).join("parser.rustylr")).unwrap();
        let document = json!({"uri":uri});
        notify(
            &client,
            "textDocument/didOpen",
            json!({"textDocument":{"uri":uri,"languageId":"rustylr","version":1,"text":GRAMMAR}}),
        );
        for (line, col) in [(1, 51), (5, 36)] {
            let params = json!({"textDocument":document,"position":Position::new(line,col+1)});
            let hover = request(&client, "textDocument/hover", params.clone());
            assert!(
                hover["contents"]["value"]
                    .as_str()
                    .unwrap()
                    .contains(&format!("-> {ty}")),
                "{hover}"
            );
            assert_eq!(hover["range"]["start"], json!(Position::new(line, col)));
            let defs = request(&client, "textDocument/definition", params);
            assert_eq!(
                defs[0]["uri"],
                file_uri(&src.join(format!("{owner}.rs"))).unwrap()
            );
        }
        let refs = request(
            &client,
            "textDocument/references",
            json!({
                "textDocument":document,"position":Position::new(5,38),"context":{"includeDeclaration":false}
            }),
        );
        for (line, col) in [(1, 51), (5, 36)] {
            assert!(
                refs.as_array()
                    .unwrap()
                    .iter()
                    .any(|r| r["uri"] == uri
                        && r["range"]["start"] == json!(Position::new(line, col))),
                "{refs}"
            );
        }
        let help = request(
            &client,
            "textDocument/signatureHelp",
            json!({
                "textDocument":document,"position":Position::new(5,42)
            }),
        );
        assert!(
            help["signatures"][0]["label"]
                .as_str()
                .is_some_and(|s| s.contains("touch")),
            "{help}"
        );
        let defs = request(
            &client,
            "textDocument/definition",
            json!({"textDocument":document,"position":Position::new(5,31)}),
        );
        assert_eq!(defs[0]["uri"], uri);
        assert_eq!(defs[0]["range"]["start"], json!(Position::new(5, 10)));
        let edit = |version: i32, text: String| {
            notify(
                &client,
                "textDocument/didChange",
                json!({"textDocument":{"uri":uri,"version":version},"contentChanges":[{"text":text}]}),
            )
        };
        edit(2, GRAMMAR.replace("touch()", "to"));
        for (line, col) in [(1, 51), (5, 36)] {
            let items = request(
                &client,
                "textDocument/completion",
                json!({"textDocument":document,"position":Position::new(line,col+2)}),
            );
            let method = items
                .as_array()
                .unwrap()
                .iter()
                .find(|i| i["label"] == "touch")
                .unwrap();
            assert_eq!(
                method["textEdit"]["range"],
                json!(Range::new(
                    Position::new(line, col),
                    Position::new(line, col + 2)
                ))
            );
        }
        edit(3, GRAMMAR.replace("touch()", "bogus()"));
        loop {
            let Message::Notification(n) = receive(&client) else {
                panic!()
            };
            assert_eq!(n.params["uri"], uri);
            if n.params["version"] != 3 {
                continue;
            }
            let ds = n.params["diagnostics"].as_array().unwrap();
            if ds.iter().any(|d| d["code"] == "E0599") {
                let rust = ds
                    .iter()
                    .filter(|d| d["source"] == "rust-analyzer")
                    .collect::<Vec<_>>();
                assert_eq!(
                    rust.iter().filter(|d| d["code"] == "E0599").count(),
                    2,
                    "{ds:?}"
                );
                assert!(
                    !rust
                        .iter()
                        .any(|d| matches!(d["code"].as_str(), Some("E0428" | "E0252" | "E0583"))),
                    "{ds:?}"
                );
                for (line, col) in [(1, 51), (5, 36)] {
                    assert!(
                        ds.iter().any(|d| d["code"] == "E0599"
                            && d["range"]["start"] == json!(Position::new(line, col))),
                        "{ds:?}"
                    );
                }
                break;
            }
        }
        // One unclosed action keeps diagnostics from both sources.
        edit(4, GRAMMAR.replace("child.touch()", "child.touch("));
        loop {
            let Message::Notification(n) = receive(&client) else {
                panic!()
            };
            assert_eq!(n.params["uri"], uri);
            let ds = n.params["diagnostics"].as_array().unwrap();
            if n.params["version"] == 4 && ds.iter().any(|d| d["source"] == "rust-analyzer") {
                assert!(ds.iter().any(|d| d["source"] == "rusty_lr"));
                assert!(!ds.iter().any(|d| d["code"] == "E0599"));
                break;
            }
        }
        let module = src.join(owner).join("parser.rs");
        if inline && owner == "right" {
            assert_eq!(fs::read_to_string(module).unwrap(), "// not linked");
        } else if inline || owner == "right" {
            assert!(!module.exists());
        } else {
            assert_eq!(fs::read_to_string(module).unwrap(), "// saved module");
        }
    }
    request(&client, "shutdown", Value::Null);
    notify(&client, "exit", Value::Null);
    handle.join().unwrap();
    for (path, original) in saved {
        assert_eq!(fs::read_to_string(path).unwrap(), original);
    }
    if stale {
        assert_eq!(fs::read_to_string(root.join("Cargo.lock")).unwrap(), lock);
    } else {
        assert!(!root.join("Cargo.lock").exists());
    }
    assert!(!root.join("target").exists());
    assert!(!root.join("build-ran").exists());
    assert!(!root.join("wrapper-ran").exists());
}
