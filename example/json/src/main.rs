mod parser_expanded;

use std::time::Instant;

use parser_expanded as parser;
use rusty_lr::parser::Parser;
use rusty_lr::parser::table::ParserTables;

const TEST_JSON: &'static str = r#"
{
    "user": {
        "id": 12345,
        "name": "Anonymous",
        "active": true,
        "roles": ["engineer", "researcher"],
        "profile": {
            "email": "anonymous@example.com",
            "location": "Seoul",
            "social": {
                "github": "https://github.com/anonymous",
                "twitter": null
            }
        }
    },
    "projects": [
        {
            "id": "proj_001",
            "name": "High-Speed Simulation Engine",
            "description": "A tool used by scientists to simulate how air flows over objects like airplane wings or car bodies.",
            aa
            "technologies": ["High-performance computing", "Graphics cards"],
            "team_size": 5
        },
        {
            "id": "proj_002",
            "name": "Smart Investment Assistant",
            "description": "An automated system that studies price movements and suggests when to buy or sell stocks.",
            "technologies": ["Artificial Intelligence", "Data Analysis"],
            "team_size": 1,
            "status": "experimental"
        }
    ],
    "timestamp": "2025-04-18T16:00:00+09:00",
    "metadata": null
}
"#;

fn tokens(input: &str) -> impl Iterator<Item = (char, std::ops::Range<usize>)> {
    input
        .char_indices()
        .map(|(start, ch)| (ch, start..start + ch.len_utf8()))
}

fn main() {
    println!("#rules: {}", parser::Parser::get_tables().rule_count());
    println!("#states: {}", parser::Parser::get_tables().state_count());

    let start = Instant::now();
    for _ in 0..1000 {
        let mut context = parser::JsonContext::new(Vec::new()).unwrap();
        context
            .parse_with_locations(tokens(TEST_JSON))
            .expect("Failed to parse JSON");
    }
    let duration = start.elapsed();
    println!("Parsed 1000 times in {:?}", duration);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_json_parse_success() {
        let mut context = parser::JsonContext::new(Vec::new()).unwrap();
        let input = r#"{"name": "test", "active": true}"#;

        let (_, userdata) = context.parse_with_locations(tokens(input)).unwrap();
        assert!(userdata.is_empty());
    }

    #[test]
    fn test_json_error_recovery_exact_location() {
        let mut context = parser::JsonContext::new(Vec::new()).unwrap();

        // "invalid" causes syntax error inside { }
        let input = r#"{"name": "test", invalid}"#;

        let (_, userdata) = context.parse_with_locations(tokens(input)).unwrap();
        // The error production spans the entire unwound region between the braces.
        assert_eq!(userdata, [1..24]);
    }

    #[test]
    fn test_unclosed_object_eof_location() {
        let mut context = parser::JsonContext::new(Vec::new()).unwrap();
        let input = r#"{"name": "test""#; // unclosed {

        let error = context
            .parse_with_locations(tokens(input))
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(error.location, input.len()..input.len());
    }
}
