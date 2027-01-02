use super::{Source, edit, grammar};
use crate::lsp::{catch_lsp_panic, hover};
use lsp_types::{Position, Range};

fn replacement(text: &str) -> Option<String> {
    let source = Source::new(text);
    let start = text.find("(_)").unwrap() + 1;
    let (_, edit) = edit(&source, source.range(start..start + 1))?;
    Some(edit.new_text)
}

#[test]
fn call_keeps_the_allocator_tuple_spelling_and_action() {
    let text = r#"%%
%tokentype char;
%start Call;

Call(_) : name=Word '(' args=$sep(Word, ',') ')' ';' { (name, args) };
Word(String) : letters=['a'-'z']+ { letters.into_iter().collect() };"#;
    let ty = replacement(text).unwrap();
    assert_eq!(ty, "(String, Vec<String, $allocator>,)");
    let edited = text.replacen('_', &ty, 1);
    assert!(crate::lsp::diagnostics::compile_and_get_diagnostics(&edited).is_empty());
}

#[test]
fn only_the_placeholder_token_is_selected_and_replaced() {
    let text = "%%\r\n%tokentype char; %start 이름;\r\n/*🦀*/ 이름(box /* _ */ _ // _\r\n): 'a'; B(_): 'b'; C: 'c' { let _ = $1; };";
    let source = Source::new(text);
    let offset = text.find("_ //").unwrap();
    let range = source.range(offset..offset + 1);
    assert_eq!(range.start, Position::new(2, 22));
    for selection in [
        source.range(offset..offset),
        source.range(offset + 1..offset + 1),
        range,
        source.range(text.find("이름(").unwrap()..text.find("):").unwrap() + 1),
    ] {
        let (name, proposal) = edit(&source, selection).unwrap();
        assert_eq!(name, "이름");
        assert_eq!(proposal.range, range);
        assert_eq!(proposal.new_text, "char");
    }
    for selection in [
        source.range(offset - 1..offset),
        source.range(offset + 1..offset + 2),
        Range::new(range.end, range.start),
        source.range(0..text.len()),
        Range::new(Position::new(2, 3), range.end),
    ] {
        assert!(edit(&source, selection).is_none(), "{selection:?}");
    }
    for token in ["_ */", "_\r", "_ ="] {
        let index = text.find(token).unwrap();
        assert!(edit(&source, source.range(index..index + 1)).is_none());
    }
}

#[test]
fn keeps_qualified_names_and_distinguishes_the_allocator_from_user_types() {
    for (rules, expected) in [
        ("S(_): 'a'?;", "Option<char>"),
        (
            "S(_): 'a' { ::core::option::Option::Some($1) };",
            "::core::option::Option<char>",
        ),
        ("S(_): 'a' { ($1,) };", "(char,)"),
        (
            "S(_): 'a' { [true,false] };",
            "[::core::primitive::bool; 2]",
        ),
        (
            "S(_): 'a' { b\"ok\" };",
            "&'static [::core::primitive::u8; 2]",
        ),
        (
            "S(_): xs='a'+ { let n = xs.len(); n };",
            "::core::primitive::usize",
        ),
        (
            "S(_): A+; A(box crate::A): 'a' { f() };",
            "Vec<crate::A, $allocator>",
        ),
        ("S(_): A; A(&'static str): 'a' { f() };", "&'static str"),
        (
            "S(_): A; A(My__RustyLRAllocator): 'a' { f() };",
            "My__RustyLRAllocator",
        ),
        ("S(_): ('a'+)?;", "Option<Vec<char, $allocator>>"),
    ] {
        let text = format!("type Option = (); %% %tokentype char; %start S; {rules}");
        assert_eq!(replacement(&text).as_deref(), Some(expected), "{rules}");
    }
}

#[test]
fn skips_unverified_or_semantically_different_rewrites() {
    for rules in [
        "S(_): 'a' 'b';",
        "S(_): 'a' | 'a' 'b';",
        "S(_): 'a' { convert($1) };",
        "S(_): 'a'; %start ;",
        "S(_): 'a'; %start S;",
        "S(_): 'a'; S(char): 'b';",
        "S(_): Missing;",
        "S(_): 'a'; Bad:",
        "S(_): A; A($unknown): 'a' { f() };",
        "S(_): A; A(type_of!(A)): 'a' { f() };",
        "S(_): A; A([char; N + 1]): 'a' { f() };",
        "S(_): A; A(Option<_>): 'a' { f() };",
        "S(_): A; A(impl Clone): 'a' { f() };",
        "S(_): A; A(i32 u32): 'a' { f() };",
        "S(_): 'a'; Alias($S): 'b';",
        "S(_): A; A(Item): 'a' { f() }; B: 'b' { type Item = (); use_type!($S) };",
        // Before the edit, B supplies the first available seed of T. Giving
        // S a concrete type would make its earlier alternative win instead.
        "S(_): A; A(_): X; X(usize): 'x' { 0usize }; T(_): S | B; B(_): 'b';",
    ] {
        let text = format!("%% %tokentype char; %start S; {rules}");
        assert_eq!(replacement(&text), None, "{rules}");
    }
    for text in ["%% %tokentype char; S(_): 'a';", "%% %start S; S(_): 'a';"] {
        assert_eq!(replacement(text), None);
    }
}

#[test]
fn shares_analysis_with_hover_and_caches_each_probe() {
    let text = "%% %tokentype char; %start S; S(_): 'x'; Pair(_): 'x' 'y';";
    let source = Source::new(text);
    let counts = || {
        (
            grammar::REQUEST_PARSES.get(),
            grammar::REQUEST_RESOLUTIONS.get(),
        )
    };
    let (parses, resolutions) = counts();
    assert!(edit(&source, Range::default()).is_none());
    assert_eq!(counts(), (parses, resolutions));
    catch_lsp_panic(|| hover::hover_in(&source, source.position(text.find("S(").unwrap())))
        .unwrap();
    assert_eq!(counts(), (parses + 1, resolutions + 1));
    for _ in 0..2 {
        for (i, (offset, _)) in text.match_indices('_').enumerate() {
            let selection = source.range(offset..offset + 1);
            let proposal = catch_lsp_panic(|| edit(&source, selection)).unwrap();
            assert_eq!(proposal.is_some(), i == 0);
        }
        assert_eq!(counts(), (parses + 3, resolutions + 3));
    }
}
