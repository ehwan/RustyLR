mod allow;
mod conflict;

use lsp_types::{Diagnostic, DiagnosticSeverity, NumberOrString, Range};
use proc_macro2::TokenStream;
use rusty_lr_parser::error::{Info, ParseError, Warning};
use rusty_lr_parser::grammar::{DiagnosticLevel, Grammar, RenderedDiagnostic};
use serde_json::json;
use std::str::FromStr;

use super::grammar::{SubstitutionDependencies, split_stream};
use super::position::Source;

#[cfg(test)]
pub(super) fn compile_and_get_diagnostics(content: &str) -> Vec<Diagnostic> {
    compile_and_get_diagnostics_in(&Source::new(content))
}

#[cfg(test)]
pub(super) fn compile_and_get_diagnostics_in(source: &Source) -> Vec<Diagnostic> {
    compile_if_current(source, true, || true).unwrap()
}

/// Stop between compiler stages. No spans or partial diagnostics escape a
/// cancelled analysis, and the current stage always finishes normally.
pub(super) fn compile_if_current(
    source: &Source,
    conflict_links: bool,
    current: impl Fn() -> bool,
) -> Option<Vec<Diagnostic>> {
    let checkpoint = || current().then_some(());
    checkpoint()?;
    let content = source.text();
    // 1. Parse TokenStream from content
    let token_stream = match TokenStream::from_str(content) {
        Ok(ts) => ts,
        Err(e) => {
            let range = e.span().byte_range();
            source.record_symbols(None);
            return Some(vec![Diagnostic {
                range: source.range(range),
                severity: Some(DiagnosticSeverity::ERROR),
                code: None,
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: format!("Lexing/parsing error: {}", e),
                related_information: None,
                tags: None,
                data: None,
            }]);
        }
    };

    // 2. Split into Rust code and grammar sections
    let first_token = token_stream
        .clone()
        .into_iter()
        .next()
        .map(|t| t.span().byte_range().start);
    let (separator, macro_stream) = match split_stream(token_stream) {
        Ok(res) => res,
        Err(_) => {
            source.record_symbols(None);
            return Some(vec![Diagnostic {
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
            }]);
        }
    };

    source.record_grammar_start(separator.end);

    checkpoint()?;
    // 3. Parse grammar arguments
    let grammar_args = match Grammar::parse_args(macro_stream) {
        Ok(args) => args,
        Err((e, sm)) => {
            let location = e.location();
            let range = sm.get_byterange(&location).unwrap_or(0..0);
            source.record_symbols(None);
            return Some(vec![Diagnostic {
                range: source.range(range),
                severity: Some(DiagnosticSeverity::ERROR),
                code: None,
                code_description: None,
                source: Some("rusty_lr".to_string()),
                message: e.short_message(),
                related_information: None,
                tags: None,
                data: None,
            }]);
        }
    };

    checkpoint()?;
    source.record_symbols(Some(&grammar_args));

    // 4. Collect recovered parser errors
    let mut diagnostics = Vec::new();
    for error in &grammar_args.error_recovered {
        let range = grammar_args
            .span_manager
            .get_byterange(&error.location)
            .unwrap_or(0..0);
        diagnostics.push(Diagnostic {
            range: source.range(range),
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
        return Some(diagnostics);
    }

    let span_manager = grammar_args.span_manager.clone();

    // 5. Run arg validation
    if let Err(e) = Grammar::arg_check_error(&grammar_args) {
        let msg = e.short_message();
        for loc in e.locations() {
            let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
            diagnostics.push(Diagnostic {
                range: source.range(range),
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
        return Some(diagnostics);
    }

    checkpoint()?;
    // 6. Build the Grammar structure
    let dependencies =
        SubstitutionDependencies::new(&grammar_args, &source.symbols().rename.unresolved);
    let starts = grammar_args.start_rule_name.clone();
    let mut grammar = match Grammar::from_grammar_args_with_diagnostics(grammar_args) {
        Ok(g) => g,
        Err((_, Some(report))) => {
            let range = |loc| source.range(span_manager.get_byterange(loc).unwrap_or(0..0));
            diagnostics.push(Diagnostic {
                range: range(&report.primary_locations()[0]),
                severity: Some(DiagnosticSeverity::ERROR),
                code: report.code.map(|c| NumberOrString::String(c.into())),
                source: Some("rusty_lr".into()),
                message: report.format_plain(false),
                related_information: related_information(source, &span_manager, &report),
                ..Default::default()
            });
            return Some(diagnostics);
        }
        Err((e, None)) => {
            let msg = e.short_message();
            for loc in e.locations() {
                let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                diagnostics.push(Diagnostic {
                    range: source.range(range),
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
            return Some(diagnostics);
        }
    };

    checkpoint()?;
    grammar.optimize(25);
    checkpoint()?;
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
                        range: source.range(range),
                        severity: Some(DiagnosticSeverity::ERROR),
                        code: None,
                        code_description: None,
                        source: Some("rusty_lr".to_string()),
                        message: format!(
                            "Nullable reduce cycle cannot be expanded safely: reducing `{nullable_rule}` in state {state} returns to the same state without consuming input. Reason: {reason}. Fix: {help}"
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
                            range: source.range(range),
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
            return Some(diagnostics);
        }
    };

    checkpoint()?;
    // 7. Report conflicts and merge costs using the shared renderer.
    let confirmed = grammar.build_grammar_with_ambiguities();
    checkpoint()?;
    let visible: Vec<_> = grammar
        .infos
        .iter()
        .enumerate()
        .filter(|(_, info)| {
            (info.is_glr_conflict() || matches!(info, Info::RecursiveMerge { .. }))
                && !grammar.is_info_allowed(info)
        })
        .collect();
    let previews = allow::Previews::new(&grammar, &visible, &confirmed, checkpoint)?;
    let mut hints = conflict::Hints::default();
    for (index, info) in visible {
        checkpoint()?;
        let rendered = grammar.render_info(info);
        let mut message = rendered.format_plain(false);
        let severity = match rendered.level {
            DiagnosticLevel::Warning => DiagnosticSeverity::WARNING,
            DiagnosticLevel::Note => DiagnosticSeverity::INFORMATION,
            DiagnosticLevel::Help => DiagnosticSeverity::HINT,
            DiagnosticLevel::Error => DiagnosticSeverity::ERROR,
        };
        let allow_data = rendered.allow_suggestion.as_ref().map(|suggestion| {
            let mut data = json!({ "rustylr_allow": suggestion });
            if let Some(impact) = previews.get(&grammar, info) {
                let summary = impact.summary(&grammar);
                message.push_str(&format!("\n\n`{suggestion}` hides {summary}."));
                impact.explain(&grammar, source, index, &mut message);
                data["rustylr_impact"] = json!(summary);
            }
            data
        });
        let diagnostic = Diagnostic {
            range: source.range(separator.clone()),
            severity: Some(severity),
            code: rendered.code.map(|c| NumberOrString::String(c.into())),
            source: Some("rusty_lr".into()),
            message,
            data: allow_data,
            ..Default::default()
        };
        if conflict_links
            && info.is_glr_conflict()
            && let Some(uri) = &source.uri
        {
            hints.push_conflict(
                &mut diagnostics,
                source,
                uri,
                &grammar.span_manager,
                &rendered.labels,
                diagnostic,
            );
            continue;
        }
        let locs = rendered.primary_locations();
        if locs.is_empty() {
            diagnostics.push(diagnostic);
        } else {
            for loc in locs {
                let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                diagnostics.push(Diagnostic {
                    range: source.range(range),
                    ..diagnostic.clone()
                });
            }
        }
    }

    // Substitution spans are registered during grammar construction.
    let span_manager = &grammar.span_manager;
    checkpoint()?;
    // 8. Collect Warnings
    for warning in &grammar.warnings {
        if grammar.is_warning_allowed(warning) {
            continue;
        }
        let rendered = grammar.render_warning(warning);
        let msg = rendered.format_plain(false);
        let (locs, related) = if rendered.labels.iter().any(|label| !label.is_primary) {
            (
                rendered.primary_locations(),
                related_information(source, span_manager, &rendered),
            )
        } else {
            (warning.locations(), None)
        };
        if locs.is_empty() {
            diagnostics.push(Diagnostic {
                range: source.range(separator.clone()),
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
            let mut data = json!({ "rustylr_allow": warning.suggestion(&grammar) });
            if let Warning::SubstitutionTypo { name, candidate } = warning
                && let Some(span) = span_manager.get_byterange(&name.location())
                && dependencies.can_replace(span.end, candidate)
            {
                data["rustylr_substitution"] = json!({
                    "name": name.value(),
                    "candidate": candidate,
                });
            }
            // A Rust prelude may redefine Vec. Restrict edits to standalone
            // starts: other rules, $name substitutions and %merge may rely on
            // the declaration. Count the declaration and %start itself.
            if let Warning::ListAllocator { nonterm_name, .. } = warning
                && first_token == Some(separator.start)
                && starts.contains(nonterm_name)
                && let Some(name) = span_manager.get_byterange(&nonterm_name.location())
                && let Some((_, references)) = source.symbols().references(name.start)
                && references.count() == 2
            {
                data["rustylr_infer"] = json!(nonterm_name.value());
            }
            for loc in locs {
                let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                diagnostics.push(Diagnostic {
                    range: source.range(range),
                    severity: Some(DiagnosticSeverity::WARNING),
                    code: rendered.code.map(|c| NumberOrString::String(c.to_string())),
                    code_description: None,
                    source: Some("rusty_lr".to_string()),
                    message: msg.clone(),
                    related_information: related.clone(),
                    tags: None,
                    data: Some(data.clone()),
                });
            }
        }
    }

    // Append navigation hints last so the original code action indices stay stable.
    diagnostics.extend(hints.diagnostics);
    Some(diagnostics)
}

fn related_information(
    source: &Source,
    spans: &rusty_lr_parser::SpanManager,
    report: &RenderedDiagnostic,
) -> Option<Vec<lsp_types::DiagnosticRelatedInformation>> {
    let uri = source.uri.as_ref()?;
    Some(
        report
            .labels
            .iter()
            .filter(|label| !label.is_primary)
            .map(|label| {
                let range = source.range(spans.get_byterange(&label.location).unwrap_or(0..0));
                lsp_types::DiagnosticRelatedInformation {
                    location: lsp_types::Location::new(uri.clone(), range),
                    message: label.message.clone(),
                }
            })
            .collect(),
    )
}
