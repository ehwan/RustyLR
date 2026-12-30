use super::*;
use crate::lsp::{catch_lsp_panic, grammar, references};
use lsp_types::{Position, Range, SymbolKind};

const PREPARE: &str = "textDocument/prepareCallHierarchy";
const INCOMING: &str = "callHierarchy/incomingCalls";
const OUTGOING: &str = "callHierarchy/outgoingCalls";

fn span(line: u32, start: u32, end: u32) -> Range {
    Range::new(Position::new(line, start), Position::new(line, end))
}

#[test]
fn call_hierarchy_groups_sites_in_the_caller_and_expires_old_items() {
    let (client, server) = Connection::memory();
    let session = thread::spawn(move || serve(&server));
    let init = request(
        &client,
        "initialize",
        json!({"capabilities":{"textDocument":{"callHierarchy":{"dynamicRegistration":false}}}}),
    );
    assert_eq!(init["capabilities"]["callHierarchyProvider"], true);
    notify(&client, "initialized", json!({}));
    let prepare = |line, character| {
        request(
            &client,
            PREPARE,
            json!({
                "textDocument":{"uri":URI}, "position":{"line":line, "character":character}
            }),
        )
    };
    let expand = |method, item: &Value| request(&client, method, json!({"item":item}));
    let text = "%%\r\n%tokentype char;\r\n%start S;\r\nS: /*😀*/ 값\r\n  | 값 '+' S;\r\n값: 'x' | '(' S ')';";
    open(&client, text);
    published(&client, Some(1));
    let root = prepare(3, 0)[0].clone();
    assert!(prepare(2, 7).is_null()); // %start is metadata.
    assert_eq!(root["name"], "S");
    assert_eq!(root["kind"], json!(SymbolKind::FUNCTION));
    assert_eq!(root["uri"], URI);
    assert_eq!(root["selectionRange"], json!(span(3, 0, 1)));
    assert_eq!(
        root["range"],
        json!(Range::new(Position::new(3, 0), Position::new(4, 12)))
    );
    let outline = request(
        &client,
        "textDocument/documentSymbol",
        json!({"textDocument":{"uri":URI}}),
    );
    let rule = outline
        .as_array()
        .unwrap()
        .iter()
        .find(|item| item["name"] == "S")
        .unwrap();
    assert_eq!(rule["location"]["range"], root["selectionRange"]);
    let child = prepare(3, 10)[0].clone();
    assert_eq!(child["name"], "값");
    assert_eq!(child["selectionRange"], json!(span(5, 0, 1)));
    assert_eq!(prepare(5, 0), json!([child]));
    let sites = [span(3, 10, 11), span(4, 4, 5)];
    let outgoing = expand(OUTGOING, &root);
    assert_eq!(
        outgoing,
        json!([
            {"to":child, "fromRanges":sites},
            {"to":root, "fromRanges":[span(4, 10, 11)]}
        ])
    );
    assert_eq!(
        expand(INCOMING, &outgoing[0]["to"]),
        json!([
            {"from":root, "fromRanges":sites}
        ])
    );
    assert_eq!(
        expand(INCOMING, &root),
        json!([
            {"from":root,"fromRanges":[span(4, 10, 11)]},
            {"from":child,"fromRanges":[span(5, 13, 14)]}
        ])
    );
    for field in ["name", "selectionRange", "range", "data"] {
        let mut changed = root.clone();
        changed[field] = child[field].clone();
        assert!(expand(INCOMING, &changed).is_null());
    }
    let mut missing = root.clone();
    missing.as_object_mut().unwrap().remove("data");
    assert!(expand(OUTGOING, &missing).is_null());

    let doc = json!({"textDocument":{"uri":URI}});
    change(
        &client,
        2,
        json!([{"text":text.replace("값 '+' S", "값 '+' 값")}]),
    );
    notify(&client, "textDocument/didSave", doc.clone());
    published(&client, Some(2));
    assert!(expand(OUTGOING, &root).is_null());
    assert_eq!(
        expand(OUTGOING, &prepare(3, 0)[0])[0]["fromRanges"]
            .as_array()
            .unwrap()
            .len(),
        3
    );
    notify(&client, "textDocument/didClose", doc.clone());
    published(&client, None);
    assert!(prepare(3, 0).is_null());
    assert!(expand(INCOMING, &child).is_null());
    open(&client, text);
    published(&client, Some(1));
    assert!(expand(INCOMING, &child).is_null());
    assert_eq!(
        expand(INCOMING, &prepare(5, 0)[0])[0]["fromRanges"],
        json!(sites)
    );
    change(&client, 2, json!([{"text":VALID}]));
    notify(&client, "textDocument/didSave", doc);
    published(&client, Some(2));
    let leaf = prepare(3, 0)[0].clone();
    assert_eq!(expand(INCOMING, &leaf), json!([]));
    assert_eq!(expand(OUTGOING, &leaf), json!([]));
    shutdown(&client);
    session.join().unwrap().unwrap();
}

#[test]
fn call_hierarchy_shares_references_without_turning_metadata_into_calls() {
    let text = r#"fn Term() {}
%%
%tokentype char;
%start Term;
%token num 'n';
%merge Term { $Term };
%allow unused_nonterminal(Term);
%precedence Term;
S($Term): Term=num /* Term ; */ %prec Term { let _ = "Term"; $Term }
        | [Term] | Term-num | "Term" | error | Missing
        | xs=$sep((Term? | Term!), Gap, +) Term{1,2} ';' { let t = Term; t };
Term: 'x';
Gap: ' ';
"#;
    let source = Source::new(text);
    let pos = |needle: &str| source.position(text.find(needle).unwrap());
    let parses = grammar::REQUEST_PARSES.get();
    let resolutions = grammar::REQUEST_RESOLUTIONS.get();
    let refs = catch_lsp_panic(|| references::find_references_in(&source, pos("Term:")))
        .unwrap()
        .unwrap();
    assert!(refs.iter().any(|r| r.start == pos("Term;")));
    assert!(refs.iter().any(|r| r.start == pos("Term):")));
    let index = source.symbols();
    let root = index.rule_at(text.find("S(").unwrap()).unwrap();
    let term = index.rule_at(text.find("Term:").unwrap()).unwrap();
    let gap = index.rule_at(text.find("Gap:").unwrap()).unwrap();
    let calls: Vec<_> = index
        .calls()
        .map(|(from, to, site)| (from, to, source.position(site.start)))
        .collect();
    assert_eq!(
        calls,
        [
            (root, term, pos("Term?")),
            (root, term, pos("Term!")),
            (root, gap, pos("Gap,")),
            (root, term, pos("Term{")),
        ]
    );
    for (offset, _) in text.match_indices("Term") {
        let is_rule = text[offset + 4..].starts_with(['?', '!', '{', ':']);
        assert_eq!(
            index.rule_at(offset),
            is_rule.then_some(term),
            "at byte {offset}"
        );
    }
    for needle in ["num", "num /*", "error", "Missing", "xs="] {
        assert!(index.rule_at(text.find(needle).unwrap()).is_none());
    }
    let (range, _) = index.rule(root).unwrap();
    assert!(text[range].ends_with("{ let t = Term; t };"));
    assert_eq!(grammar::REQUEST_PARSES.get(), parses + 1);
    assert_eq!(grammar::REQUEST_RESOLUTIONS.get(), resolutions);
}

#[test]
fn call_hierarchy_skips_ambiguous_rules_and_keeps_recovered_neighbors() {
    for extra in ["B: C;", "%token B 'b';", "%start ; B: C;"] {
        let text = format!("%%\n%tokentype char; %start A; A: B C; B: C; {extra} C: 'c';");
        let source = Source::new(&text);
        let index = source.symbols();
        let a = index.rule_at(text.find("A:").unwrap()).unwrap();
        let c = index.rule_at(text.find("C:").unwrap()).unwrap();
        for (offset, _) in text.match_indices('B') {
            assert_eq!(index.rule_at(offset), None);
        }
        let site = text.find("C;").unwrap();
        assert_eq!(index.calls().collect::<Vec<_>>(), [(a, c, site..site + 1)]);
    }
    for text in ["%% A: B; B: {", "%% A: B; B:", "A: B; B: 'x';"] {
        let source = Source::new(text);
        assert!(source.symbols().rule_at(text.find('A').unwrap()).is_none());
    }
}
