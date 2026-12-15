use lsp_types::{Diagnostic, DiagnosticSeverity, NumberOrString, Range};
use proc_macro2::{Spacing, TokenStream, TokenTree};
use rusty_lr_core::builder::ConflictCounterexample;
use rusty_lr_parser::error::{Info, ParseError};
use rusty_lr_parser::grammar::Grammar;
use serde_json::json;
use std::str::FromStr;

use crate::lsp::position::range_to_lsp_range;

/// Splits a TokenStream by the `%%` separator.
pub fn split_stream(token_stream: TokenStream) -> Result<(TokenStream, TokenStream), ()> {
    let mut token_stream = token_stream.into_iter().peekable();
    let mut output_stream = TokenStream::new();

    while let Some(token) = token_stream.next() {
        if let TokenTree::Punct(token) = &token {
            if token.as_char() == '%' && token.spacing() == Spacing::Joint {
                if let Some(TokenTree::Punct(next)) = token_stream.peek() {
                    if next.as_char() == '%' && next.spacing() == Spacing::Alone {
                        token_stream.next();
                        let macro_stream: TokenStream = token_stream.collect();
                        return Ok((output_stream, macro_stream));
                    }
                }
            }
        }
        output_stream.extend(std::iter::once(token));
    }
    Err(())
}

/// Runs the compiler's parser/builder pipeline on the given file content and gathers all diagnostics.
pub fn compile_and_get_diagnostics(content: &str) -> Vec<Diagnostic> {
    // 1. Parse TokenStream from content
    let token_stream = match TokenStream::from_str(content) {
        Ok(ts) => ts,
        Err(e) => {
            let range = e.span().byte_range();
            return vec![Diagnostic {
                range: range_to_lsp_range(content, range),
                severity: Some(DiagnosticSeverity::ERROR),
                code: None,
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: format!("Lexing/parsing error: {}", e),
                related_information: None,
                tags: None,
                data: None,
            }];
        }
    };

    // 2. Split into Rust code and grammar sections
    let (_, macro_stream) = match split_stream(token_stream) {
        Ok(res) => res,
        Err(_) => {
            return vec![Diagnostic {
                range: Range::default(),
                severity: Some(DiagnosticSeverity::WARNING),
                code: None,
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: "Cannot find `%%` to separate the Rust code and the grammar parts"
                    .to_string(),
                related_information: None,
                tags: None,
                data: None,
            }];
        }
    };

    // 3. Parse grammar arguments
    let grammar_args = match Grammar::parse_args(macro_stream) {
        Ok(args) => args,
        Err((e, sm)) => {
            let location = e.location();
            let range = sm.get_byterange(&location).unwrap_or(0..0);
            return vec![Diagnostic {
                range: range_to_lsp_range(content, range),
                severity: Some(DiagnosticSeverity::ERROR),
                code: None,
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: e.short_message(),
                related_information: None,
                tags: None,
                data: None,
            }];
        }
    };

    // 4. Collect recovered parser errors
    let mut diagnostics = Vec::new();
    for error in &grammar_args.error_recovered {
        let range = grammar_args
            .span_manager
            .get_byterange(&error.location)
            .unwrap_or(0..0);
        diagnostics.push(Diagnostic {
            range: range_to_lsp_range(content, range),
            severity: Some(DiagnosticSeverity::ERROR),
            code: None,
            code_description: None,
            source: Some("rusty_lr".to_string()),
            message: format!("{} (refer to: {})", error.message, error.link),
            related_information: None,
            tags: None,
            data: None,
        });
    }

    if !grammar_args.error_recovered.is_empty() {
        return diagnostics;
    }

    let span_manager = grammar_args.span_manager.clone();

    // 5. Run arg validation
    if let Err(e) = Grammar::arg_check_error(&grammar_args) {
        let msg = e.short_message();
        for loc in e.locations() {
            let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
            diagnostics.push(Diagnostic {
                range: range_to_lsp_range(content, range),
                severity: Some(DiagnosticSeverity::ERROR),
                code: None,
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: msg.clone(),
                related_information: None,
                tags: None,
                data: None,
            });
        }
        return diagnostics;
    }

    // 6. Build the Grammar structure
    let mut grammar = match Grammar::from_grammar_args(grammar_args) {
        Ok(g) => g,
        Err(e) => {
            let msg = e.short_message();
            for loc in e.locations() {
                let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                diagnostics.push(Diagnostic {
                    range: range_to_lsp_range(content, range),
                    severity: Some(DiagnosticSeverity::ERROR),
                    code: None,
                    code_description: None,
                    source: Some("rusty_lr".to_string()),
                    message: msg.clone(),
                    related_information: None,
                    tags: None,
                    data: None,
                });
            }
            return diagnostics;
        }
    };

    grammar.optimize(25);
    grammar.builder = match grammar.create_builder() {
        Ok(builder) => builder,
        Err(err) => {
            match err {
                ParseError::GlrNullableReduceCycle {
                    location,
                    nullable_rule,
                    state,
                    reason,
                    help,
                } => {
                    let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                    diagnostics.push(Diagnostic {
                        range: range_to_lsp_range(content, range),
                        severity: Some(DiagnosticSeverity::ERROR),
                        code: None,
                        code_description: None,
                        source: Some("rusty_lr".to_string()),
                        message: format!(
                            "GLR nullable reduce cycle cannot be expanded safely: reducing `{nullable_rule}` in state {state} returns to the same state without consuming input. Reason: {reason}. Fix: {help}"
                        ),
                        related_information: None,
                        tags: None,
                        data: None,
                    });
                }
                err => {
                    let msg = err.short_message();
                    for loc in err.locations() {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                        diagnostics.push(Diagnostic {
                            range: range_to_lsp_range(content, range),
                            severity: Some(DiagnosticSeverity::ERROR),
                            code: None,
                            code_description: None,
                            source: Some("rusty_lr".to_string()),
                            message: msg.clone(),
                            related_information: None,
                            tags: None,
                            data: None,
                        });
                    }
                }
            }
            return diagnostics;
        }
    };

    // 7. Report conflicts using the unified consumer-friendly renderer
    let diags_collector = grammar.build_grammar();
    if !grammar.glr {
        for rendered in grammar.render_conflict_errors(&diags_collector) {
            let message = rendered.format_plain(false);
            let locs = rendered.primary_locations();
            if locs.is_empty() {
                let sep_idx = content.find("%%").unwrap_or(0);
                let range = sep_idx..(sep_idx + 2);
                diagnostics.push(Diagnostic {
                    range: range_to_lsp_range(content, range),
                    severity: Some(DiagnosticSeverity::ERROR),
                    code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                    code_description: None,
                    source: Some("rusty_lr".to_string()),
                    message,
                    related_information: None,
                    tags: None,
                    data: None,
                });
            } else {
                for label in &rendered.labels {
                    let range = span_manager.get_byterange(&label.location).unwrap_or(0..0);
                    diagnostics.push(Diagnostic {
                        range: range_to_lsp_range(content, range),
                        severity: Some(DiagnosticSeverity::ERROR),
                        code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                        code_description: None,
                        source: Some("rusty_lr".to_string()),
                        message: format!("[{}] {message}", label.message),
                        related_information: None,
                        tags: None,
                        data: None,
                    });
                }
            }
        }
    } else {
        // Surface GLR conflicts as non-blocking Information (ambiguous/shadowed) or Hint (unambiguous lookahead)
        // with one-click `%allow` quick fix support.
        for info in &grammar.infos {
            let (is_glr_conflict, has_ambiguous) = match info {
                Info::ShiftReduceConflictGLR {
                    counterexamples, ..
                }
                | Info::ReduceReduceConflictGLR {
                    counterexamples, ..
                } => (
                    true,
                    counterexamples
                        .iter()
                        .any(|ce| matches!(ce, ConflictCounterexample::Ambiguous { .. })),
                ),
                _ => (false, false),
            };
            if !is_glr_conflict || grammar.is_info_allowed(info) {
                continue;
            }
            let rendered = grammar.render_info(info);
            let message = rendered.format_plain(false);
            let severity = if has_ambiguous {
                DiagnosticSeverity::INFORMATION
            } else {
                DiagnosticSeverity::HINT
            };
            let allow_data = rendered
                .allow_suggestion
                .as_ref()
                .map(|s| json!({ "rustylr_allow": s }));
            let locs = rendered.primary_locations();
            if locs.is_empty() {
                let sep_idx = content.find("%%").unwrap_or(0);
                let range = sep_idx..(sep_idx + 2);
                diagnostics.push(Diagnostic {
                    range: range_to_lsp_range(content, range),
                    severity: Some(severity),
                    code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                    code_description: None,
                    source: Some("rusty_lr".to_string()),
                    message,
                    related_information: None,
                    tags: None,
                    data: allow_data,
                });
            } else {
                for loc in locs {
                    let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                    diagnostics.push(Diagnostic {
                        range: range_to_lsp_range(content, range),
                        severity: Some(severity),
                        code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                        code_description: None,
                        source: Some("rusty_lr".to_string()),
                        message: message.clone(),
                        related_information: None,
                        tags: None,
                        data: allow_data.clone(),
                    });
                }
            }
        }
    }

    // 8. Collect Warnings
    for warning in &grammar.warnings {
        if grammar.is_warning_allowed(warning) {
            continue;
        }
        let rendered = grammar.render_warning(warning);
        let msg = rendered.format_plain(false);
        let locs = warning.locations();
        if locs.is_empty() {
            let sep_idx = content.find("%%").unwrap_or(0);
            let range = sep_idx..(sep_idx + 2);
            diagnostics.push(Diagnostic {
                range: range_to_lsp_range(content, range),
                severity: Some(DiagnosticSeverity::WARNING),
                code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: msg,
                related_information: None,
                tags: None,
                data: Some(json!({ "rustylr_allow": warning.suggestion(&grammar) })),
            });
        } else {
            for loc in locs {
                let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                diagnostics.push(Diagnostic {
                    range: range_to_lsp_range(content, range),
                    severity: Some(DiagnosticSeverity::WARNING),
                    code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                    code_description: None,
                    source: Some("rusty_lr".to_string()),
                    message: msg.clone(),
                    related_information: None,
                    tags: None,
                    data: Some(json!({ "rustylr_allow": warning.suggestion(&grammar) })),
                });
            }
        }
    }

    diagnostics
}

#[cfg(test)]
mod tests {
    use super::*;

    const SHIFT_REDUCE_CONFLICT_GRAMMAR: &str = r#"
#[derive(Debug, Clone)]
pub enum Token {
    Num(i32),
    Plus,
}

%%

%tokentype Token;
%start E;

%token num Token::Num(_);
%token plus Token::Plus;

E(i32) : E plus E { 0 }
  | num { 0 }
  ;
"#;

    const REDUCE_REDUCE_CONFLICT_GRAMMAR: &str = r#"
#[derive(Debug, Clone)]
pub enum Token {
    Num(i32),
}

%%

%tokentype Token;
%start S;

%token num Token::Num(_);

S(i32) : A { A }
  | B { B }
  ;
A(i32) : num { 0 };
B(i32) : num { 0 };
"#;

    #[test]
    fn conflict_diagnostics_include_conflicting_rules_and_counterexample() {
        let diagnostics = compile_and_get_diagnostics(SHIFT_REDUCE_CONFLICT_GRAMMAR);
        let conflict = diagnostics
            .iter()
            .find(|diagnostic| diagnostic.message.contains("Shift/Reduce conflict"))
            .unwrap_or_else(|| {
                panic!(
                    "expected a shift/reduce conflict diagnostic, got: {:?}",
                    diagnostics
                        .iter()
                        .map(|diagnostic| diagnostic.message.as_str())
                        .collect::<Vec<_>>()
                )
            });

        assert!(
            conflict.message.contains(
                "Shift/Reduce conflict on `plus`: grammar is ambiguous (multiple parse trees)"
            ),
            "msg:\n{}",
            conflict.message
        );
        assert!(conflict.message.contains("example: `E plus E plus E`"));
        assert!(conflict.message.contains("`(E plus E) plus E`"));
        assert!(conflict.message.contains("`E plus (E plus E)`"));
        assert!(conflict.message.contains("Conflicting rules:"));
        assert!(conflict.message.contains("- Shift:"));
        assert!(conflict.message.contains("- Reduce:"));
        assert!(conflict.message.contains(">>> E ->"));
        assert!(conflict.message.contains("•"));
        assert!(!conflict.message.contains("backtrace"));
        assert!(!conflict.message.contains("item trace"));
    }

    #[test]
    fn reduce_reduce_conflict_diagnostics_include_conflicting_rules_and_counterexample() {
        let diagnostics = compile_and_get_diagnostics(REDUCE_REDUCE_CONFLICT_GRAMMAR);
        let conflict = diagnostics
            .iter()
            .find(|diagnostic| diagnostic.message.contains("Reduce/Reduce conflict"))
            .unwrap_or_else(|| {
                panic!(
                    "expected a reduce/reduce conflict diagnostic, got: {:?}",
                    diagnostics
                        .iter()
                        .map(|diagnostic| diagnostic.message.as_str())
                        .collect::<Vec<_>>()
                )
            });

        assert!(
            conflict.message.contains(
                "Reduce/Reduce conflict on `eof`: grammar is ambiguous (multiple parse trees)"
            ),
            "msg:\n{}",
            conflict.message
        );
        assert!(conflict.message.contains("example: `num`"));
        assert!(conflict.message.contains("Conflicting rules:"));
        assert!(conflict.message.contains(">>> S -> num"));
        assert!(!conflict.message.contains("backtrace"));
        assert!(!conflict.message.contains("item trace"));
    }

    #[test]
    fn glr_ambiguity_surfaces_dfs_shadowing_as_information_with_allow_quick_fix() {
        let grammar = r#"%%
%glr;
%tokentype char;
%start E;
E(i32) : E '+' e2=E { E + e2 }
       | E '*' e2=E { E * e2 }
       | '1' { 1 }
       ;
"#;
        let diagnostics = compile_and_get_diagnostics(grammar);
        let info = diagnostics
            .iter()
            .find(|d| {
                d.severity == Some(DiagnosticSeverity::INFORMATION)
                    && d.message
                        .contains("GLR Shift/Reduce conflict on '*': grammar is ambiguous")
            })
            .unwrap_or_else(|| {
                panic!(
                    "expected GLR ambiguity INFORMATION diagnostic on '*', got: {:?}",
                    diagnostics
                        .iter()
                        .map(|d| (d.severity, d.message.as_str()))
                        .collect::<Vec<_>>()
                )
            });

        assert!(
            info.message.contains("chosen (DFS"),
            "msg:\n{}",
            info.message
        );
        assert!(
            info.message.contains("shadowed (DFS"),
            "msg:\n{}",
            info.message
        );
        assert!(
            info.message.contains("`(E '+' E) '*' E`"),
            "msg:\n{}",
            info.message
        );
        assert!(
            info.message.contains("`E '+' (E '*' E)`"),
            "msg:\n{}",
            info.message
        );
        assert_eq!(
            info.data,
            Some(json!({ "rustylr_allow": "%allow shift_reduce_conflict_glr('*');" }))
        );
    }

    #[test]
    fn unambiguous_lr2_conflict_reports_lookahead_diagnosis() {
        let grammar = r#"%%
%tokentype char;
%start S;
S : A ',' ';' | B ',' '.';
A : 'x' 'y';
B : 'x' 'y';
"#;
        let diagnostics = compile_and_get_diagnostics(grammar);
        let err = diagnostics
            .iter()
            .find(|d| d.severity == Some(DiagnosticSeverity::ERROR))
            .expect("expected LR(2) lookahead error");

        assert!(
            err.message.contains(
                "Reduce/Reduce conflict on ',': non-LR(1) lookahead (grammar is unambiguous)"
            ),
            "unexpected message: {}",
            err.message
        );
        assert!(err.message.contains("expects ';'"), "msg:\n{}", err.message);
        assert!(err.message.contains("expects '.'"), "msg:\n{}", err.message);
        assert!(err.message.contains("not ambiguous"));
    }

    #[test]
    fn lazy_quantifier_without_glr_emits_warning_with_allow_quick_fix() {
        let grammar = r#"%%
%tokentype char;
%start S;
S : 'a'*? ';';
"#;
        let diagnostics = compile_and_get_diagnostics(grammar);
        let warning = diagnostics
            .iter()
            .find(|d| {
                d.severity == Some(DiagnosticSeverity::WARNING)
                    && d.message.contains("has no effect without `%glr;`")
            })
            .expect("expected lazy_quantifier_without_glr warning diagnostic");
        assert_eq!(
            warning.data,
            Some(json!({ "rustylr_allow": "%allow lazy_quantifier_without_glr(S);" }))
        );
    }
}
