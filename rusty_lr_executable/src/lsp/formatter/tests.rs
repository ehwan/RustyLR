use super::{Source, formatting, formatting_in};
use lsp_types::{Position, Range, TextEdit};

fn check_edits(input: &str, expected: &str) -> Vec<TextEdit> {
    let source = Source::new(input);
    let edits = formatting_in(&source);
    let mut output = String::new();
    let mut cursor = 0;
    for edit in &edits {
        let start = source.offset(edit.range.start);
        let end = source.offset(edit.range.end);
        assert_eq!(source.range(start..end), edit.range);
        assert!(cursor <= start && start <= end);
        output.push_str(&input[cursor..start]);
        output.push_str(&edit.new_text);
        cursor = end;
    }
    output.push_str(&input[cursor..]);
    assert_eq!(output, expected);
    assert!(super::super::grammar::parse_args(&output).is_ok());
    assert!(formatting(&output).is_empty(), "{output}");
    edits
}

#[test]
fn multiline_literals_keep_their_bytes_inside_nested_actions() {
    for literal in [
        "\"a\nb\"",
        "r#\"a\nb\"#",
        "\"a\\\"\n \t\n  b\"",
        "r##\"a\"#; //\r\n%start   Fake;\n  b\"##",
        "b\"a\\\n   b\"",
        "br\"a\nb\"",
        "c\"a\n b\"",
        "cr#\"a\n b\"#",
    ] {
        let action = format!("{{\r\n    consume!({literal})\r\n}}");
        let input = format!("%%\r\nRoot: 'x' {action} | 'y' {{\r\n  ok()\r\n}};\r\n");
        let expected = format!(
            "%%\r\nRoot\r\n    : 'x' {action}\r\n    | 'y' {{\r\n        ok()\r\n    }}\r\n    ;\r\n"
        );
        assert_eq!(check_edits(&input, &expected).len(), 1);
    }
}

#[test]
fn directives_use_token_boundaries_and_utf16_columns() {
    let literal = "r##\"a\"#;  /*\r\n%start   Fake; 🦀\"##";
    let directive = format!("  %token    crab    Token::Text({literal})  ;");
    let input = format!("%%\r\n{directive} // keep  \r\n%start    Root;\r\n");
    let expected =
        format!("%%\r\n%token crab Token::Text({literal}); // keep  \r\n%start Root;\r\n");
    let edits = check_edits(&input, &expected);
    assert_eq!(edits.len(), 2);
    let column = "%start   Fake; 🦀\"##)  ;".encode_utf16().count() as u32;
    assert_eq!(
        edits[0].range,
        Range::new(Position::new(1, 0), Position::new(2, column))
    );
}

#[test]
fn comments_and_embedded_percent_signs_are_not_directives() {
    let comment = "/* a /* nested */\n%start    Fake;\n  still here */";
    let prefix = format!("%%\n{comment}\n%tokentype  {comment} char;\nS: 'x' {comment} ;\n");
    let action = format!("{{\n    {comment}\n    one()\n}}");
    let input = format!("{prefix}T: 'y' {action};\n");
    let expected = format!("{prefix}T\n    : 'y' {action}\n    ;\n");
    assert_eq!(check_edits(&input, &expected).len(), 1);
}

#[test]
fn line_comments_keep_trailing_spaces_and_bare_cr() {
    let input = "%%\nS: 'a' { // keep  \n  one()\n} | 'b' {\n // note\r%start   Fake;\n  two()\n};";
    let expected = "%%\nS\n    : 'a' { // keep  \n        one()\n    }\n    | 'b' {\n // note\r%start   Fake;\n  two()\n}\n    ;";
    check_edits(input, expected);
}

#[test]
fn a_recovered_rule_cannot_lose_tokens() {
    let input = "%%\n%start   Root;\nRoot: 'x' { one() } unexpected;\n";
    check_edits(input, "%%\n%start Root;\nRoot: 'x' { one() } unexpected;\n");
}

#[test]
fn a_semicolon_in_a_precedence_literal_cannot_end_the_rule() {
    let input = "%%\nS: 'x'\n  %prec ';' ;\nT: 'y';";
    let expected = "%%\nS\n    : 'x' %prec ';'\n    ;\nT\n    : 'y'\n    ;";
    assert_eq!(check_edits(input, expected).len(), 2);
}
