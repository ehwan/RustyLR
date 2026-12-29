use super::super::position::Source;
use super::super::{
    code_action, completion, diagnostics, formatter, goto_definition, hover, inlay_hint,
    references, semantic_tokens,
};
use lsp_types::{
    CodeActionOrCommand, CompletionResponse, CompletionTextEdit, Diagnostic, HoverContents,
    Position, Range,
};
use serde_json::json;

fn range(line: u32, start: u32, end: u32) -> Range {
    Range::new(Position::new(line, start), Position::new(line, end))
}

#[test]
fn line_index_clamps_within_the_requested_line() {
    let src = &Source::new("한😀\r\n끝\ra\n\n");
    for (byte, line, col) in [
        (0, 0, 0),
        (3, 0, 1),
        (7, 0, 3),
        (9, 1, 0),
        (12, 1, 1),
        (13, 2, 0),
        (14, 2, 1),
        (15, 3, 0),
        (16, 4, 0),
    ] {
        let p = Position::new(line, col);
        assert_eq!(src.position(byte), p);
        assert_eq!(src.offset(p), byte);
    }
    for (line, end) in [(0, 7), (1, 12), (2, 14), (3, 15), (4, 16), (5, 16)] {
        assert_eq!(src.offset(Position::new(line, u32::MAX)), end);
    }
    assert_eq!(src.offset(Position::new(0, 4)), 7);
    assert_eq!(src.offset(Position::new(0, 2)), 7);
    assert_eq!(src.position(2), Position::new(0, 0));
    assert_eq!(src.position(6), Position::new(0, 1));
    assert_eq!(src.position(8), Position::new(0, 3));
    assert_eq!(src.position(usize::MAX), Position::new(4, 0));
    assert_eq!(Source::new("").position(1), Position::default());
    assert_eq!(Source::new("끝").offset(Position::new(0, 2)), 3);
}

#[test]
fn sequential_token_positions_match_the_index_across_line_endings() {
    let text = "\u{feff}/*한😀*/%%\r\n%tokentype char;\r%start 식;\n식: /*😀*/ 'x' { $1 };\r";
    let src = Source::new(text);
    let tokens = semantic_tokens::semantic_tokens(text).unwrap();
    let mut pos = Position::default();
    let mut words = ["%tokentype", "%start", "식", "식", "$1"].into_iter();
    let mut next = 0;
    for token in tokens.data {
        pos.line += token.delta_line;
        if token.delta_line > 0 {
            pos.character = 0;
        }
        pos.character += token.delta_start;
        let word = words.next().unwrap();
        let byte = next + text[next..].find(word).unwrap();
        next = byte + word.len();
        assert_eq!(pos, src.position(byte));
        assert_eq!(pos.character + token.length, src.position(next).character);
    }
    assert!(words.next().is_none());
    assert_eq!(src.position(text.len()), Position::new(4, 0));
    assert_eq!(Source::new("한😀").offset(Position::new(0, 2)), 7);
}

// Decode against UTF-16 slices independently of the server's position helpers.
pub(super) fn decode(content: &str) -> Vec<(String, u32)> {
    let normalized = content.replace("\r\n", "\n").replace('\r', "\n");
    let lines: Vec<Vec<_>> = normalized
        .split('\n')
        .map(|s| s.encode_utf16().collect())
        .collect();
    let tokens = semantic_tokens::semantic_tokens(content).unwrap();
    let (mut line, mut col, mut end) = (0, 0, 0);
    let mut result = Vec::new();
    for token in tokens.data {
        if token.delta_line > 0 {
            line += token.delta_line as usize;
            col = 0;
            end = 0;
        }
        col += token.delta_start as usize;
        assert!(col >= end && token.length > 0);
        end = col + token.length as usize;
        result.push((
            String::from_utf16(&lines[line][col..end]).unwrap(),
            token.token_type,
        ));
    }
    result
}

#[test]
fn semantic_tokens_split_gaps_and_count_utf16_units() {
    for gap in [" ", " /*😀*/ ", "\n", "\r", "\r\n"] {
        let text = format!(
            "/*한😀*/ %%\r\n      %{gap}start 식;\r식: 'x' {{ ${gap}1 @{gap}값 ${gap}$ @{gap}$ $값 @값 $$ @$ }};"
        );
        let tokens = decode(&text);
        let expected = [
            ("%", 2),
            ("start", 2),
            ("식", 1),
            ("식", 1),
            ("$", 4),
            ("1", 4),
            ("@", 5),
            ("값", 5),
            ("$", 4),
            ("$", 4),
            ("@", 5),
            ("$", 5),
            ("$값", 4),
            ("@값", 5),
            ("$$", 4),
            ("@$", 5),
        ];
        assert_eq!(tokens, expected.map(|(s, t)| (s.to_owned(), t)), "{gap:?}");
    }
    let source = "%%\n%tokentype char;\n      %\nstart S;\nS: 'x';";
    assert!(diagnostics::compile_and_get_diagnostics(source).is_empty());
    assert_eq!(decode(source)[1..3], [("%".into(), 2), ("start".into(), 2)]);
}

#[test]
fn semantic_tokens_preserve_adjacent_directives_and_long_unicode_lines() {
    let text = format!(
        "/*😀*/ %% %optimize none; %deny conflicts; %start 𐐀; 𐐀: {};",
        "𐐀 ".repeat(1000)
    );
    let tokens = decode(&text);
    assert_eq!(
        tokens[..5],
        [
            ("%optimize".into(), 2),
            ("none".into(), 2),
            ("%deny".into(), 2),
            ("conflicts".into(), 2),
            ("%start".into(), 2)
        ]
    );
    assert_eq!(tokens.len(), 1007);
    assert!(tokens[5..].iter().all(|(word, ty)| word == "𐐀" && *ty == 1));
}

#[test]
fn doc_comments_are_not_bindings() {
    assert_eq!(decode("%%\n/// 설명\n식: 'x';"), [("식".into(), 1)]);
}

#[test]
fn reuse_index_across_navigation_hover_diagnostics_and_completion() {
    let text = "enum Token { Num } /*😀*/\r\n%%\r\n%tokentype Token;\r\n%start 식;\r\n%token 수 Token::Num;\r\n식: /*😀*/ 값=수 { let _ = 값; };";
    let src = &Source::new(text);
    assert!(!decode(text).iter().any(|(word, _)| word == "Token"));
    let cursor = Position::new(5, 12);
    let decl = range(4, 7, 8);
    assert_eq!(goto_definition::find_definition_in(src, cursor), Some(decl));
    assert_eq!(
        references::find_references_in(src, cursor),
        Some(vec![decl, range(5, 12, 13)])
    );
    assert!(diagnostics::compile_and_get_diagnostics_in(src).is_empty());
    let HoverContents::Markup(doc) = hover::hover_in(src, Position::new(5, 24)).unwrap().contents
    else {
        panic!()
    };
    assert!(
        doc.value.contains("References RHS symbol #1"),
        "{}",
        doc.value
    );
    let CompletionResponse::Array(items) = completion::completions_in(src, Position::new(5, 13))
    else {
        panic!()
    };
    let item = items.iter().find(|it| it.label == "수").unwrap();
    let Some(CompletionTextEdit::Edit(edit)) = &item.text_edit else {
        panic!()
    };
    assert_eq!(edit.range, range(5, 12, 13));

    let edited = text.replace("값=수", "값=없는이름");
    let diagnostics = diagnostics::compile_and_get_diagnostics(&edited);
    assert_eq!(diagnostics[0].range, range(5, 12, 16));
}

#[test]
fn completion_respects_line_ends_and_unicode_prefixes_even_while_typing() {
    let text = "%%\r%sta\r%start Other;";
    let CompletionResponse::Array(items) = completion::completions(text, Position::new(1, 99))
    else {
        panic!()
    };
    let item = items.iter().find(|it| it.label == "%start").unwrap();
    let Some(CompletionTextEdit::Edit(edit)) = &item.text_edit else {
        panic!()
    };
    assert_eq!(edit.range, range(1, 0, 4));
    // Unmatched group forces text-based name collection.
    let text = "%%\r%token 단어 Token::Word;\r표현식: ($단";
    let CompletionResponse::Array(items) = completion::completions(text, Position::new(2, 8))
    else {
        panic!()
    };
    for name in ["$단어", "$표현식"] {
        assert!(items.iter().any(|i| i.label == name), "{name}");
    }
    let word = "  @e\u{301}한";
    assert_eq!(completion::current_prefix_start(word, word.len(), true), 2);
}

#[test]
fn inlay_hints_use_half_open_insertion_positions() {
    let text = "%%\n%tokentype char;\n%start S;\nS: 'a' 'b' {{ 0 }};";
    let src = &Source::new(text);
    let hints = |start, end| {
        inlay_hint::inlay_hints_in(src, range(3, start, end))
            .into_iter()
            .map(|hint| hint.position.character)
            .collect::<Vec<_>>()
    };
    assert!(hints(3, 3).is_empty());
    assert!(hints(0, 6).is_empty());
    assert!(hints(10, 6).is_empty());
    assert_eq!(hints(6, 10), [6]);
    assert_eq!(hints(10, 11), [10]);
    assert_eq!(hints(11, 12), [11]);
    assert!(hints(12, u32::MAX).is_empty());
    assert!(inlay_hint::inlay_hints_in(src, range(0, 0, 99)).is_empty());
}

fn quick_fix(content: &str) -> lsp_types::TextEdit {
    let diag = Diagnostic {
        data: Some(json!({"rustylr_allow":"%allow unused_terminals(x);"})),
        ..Default::default()
    };
    let uri: lsp_types::Uri = "file:///test.rustylr".parse().unwrap();
    let actions = code_action::code_actions(content, uri.clone(), None, vec![diag]);
    let CodeActionOrCommand::CodeAction(action) = &actions[0] else {
        panic!()
    };
    action.edit.as_ref().unwrap().changes.as_ref().unwrap()[&uri][0].clone()
}

#[test]
fn formatting_and_quick_fixes_respect_line_endings() {
    for eol in ["\n", "\r\n", "\r"] {
        let text = ["%%", "%tokentype char;", "%start S;", "S: 'a';", ""].join(eol);
        let src = &Source::new(&text);
        let edits = formatter::formatting_in(src);
        assert_eq!(edits.len(), 1);
        assert_eq!(edits[0].range, range(3, 0, 7));
        assert_eq!(edits[0].new_text, ["S", "    : 'a'", "    ;"].join(eol));
        let formatted = text.replace("S: 'a';", &edits[0].new_text);
        assert!(formatter::formatting(&formatted).is_empty());
        let edit = quick_fix(&text);
        assert_eq!(edit.range.start, Position::new(1, 0));
        assert_eq!(edit.new_text, format!("%allow unused_terminals(x);{eol}"));
    }
}

#[test]
fn mixed_line_endings_in_actions() {
    let src = "%%\r\n%tokentype char;\r\n%start S;\r\nS: 'a' {\r\n  foo();\n  bar();\r};";
    assert_eq!(
        formatter::formatting(src)[0].new_text,
        "S\r\n    : 'a' {\r\n        foo();\r\n        bar();\r\n    }\r\n    ;"
    );
}

#[test]
fn quick_fixes_use_the_real_separator_even_at_eof() {
    for (text, at, expected) in [
        (
            "/*\n%%\n*/\n%%\n%start S;",
            Position::new(4, 0),
            "%allow unused_terminals(x);\n",
        ),
        (
            "\u{feff}%%",
            Position::new(0, 3),
            "\n%allow unused_terminals(x);\n",
        ),
        ("%%", Position::new(0, 2), "\n%allow unused_terminals(x);\n"),
        ("%%\r", Position::new(1, 0), "%allow unused_terminals(x);\r"),
        (
            "%% %start S;",
            Position::new(0, 2),
            "\n%allow unused_terminals(x);\n",
        ),
    ] {
        let edit = quick_fix(text);
        assert_eq!(edit.range, Range::new(at, at));
        assert_eq!(edit.new_text, expected);
    }
}

#[test]
fn partial_document_without_token_type_still_supports_editor_requests() {
    let text = "%%\n%start S;\nS: 'a';";
    let args = super::super::grammar::parse_args(text).unwrap();
    assert!(args.token_typename.is_empty());
    let CompletionResponse::Array(items) = completion::completions(text, Position::new(1, 7))
    else {
        panic!()
    };
    assert!(items.iter().any(|item| item.label == "S"));
    let result = hover::hover(text, Position::new(2, 0)).unwrap();
    let HoverContents::Markup(doc) = result.contents else {
        panic!()
    };
    assert!(doc.value.contains("**Non-terminal ") && doc.value.contains("S\n : 'a'"));
    assert_eq!(result.range, Some(range(2, 0, 1)));
    assert!(inlay_hint::inlay_hints(text, range(2, 0, 7)).is_empty());
}

#[test]
fn formatter_respects_rust_line_comments_across_bare_cr() {
    let text = "%%\n%tokentype char;\n// note\r%start   Extra;\n%start S;\nS: 'x';";
    assert!(!decode(text).iter().any(|(name, _)| name == "Extra"));
    assert!(
        !formatter::formatting(text)
            .iter()
            .any(|e| e.range.start.line == 3)
    );
}

#[test]
fn formatting_does_not_overwrite_another_rule_on_the_same_line() {
    let text = "%%\r\n%tokentype char;\r\n%start S;\r\nS: A; A: 'a';";
    let edits = formatter::formatting(text);
    assert!(edits.is_empty(), "{edits:?}");
}
