use super::{Documents, Source, cast_request, catch_lsp_panic};
use lsp_server::{ErrorCode, Request, Response};
use lsp_types::{
    DocumentSymbol, DocumentSymbolResponse, Location, SymbolInformation, SymbolKind, Uri,
    request::DocumentSymbolRequest,
};
use rusty_lr_parser::{GrammarArgs, Located, Location as TokenLocation, RuleLineArgs};
use std::ops::Range;

pub(super) struct Declaration {
    kind: SymbolKind,
    pub(super) range: Range<usize>,
    name: Range<usize>,
    alternatives: Vec<Alternative>,
}

struct Alternative {
    range: Range<usize>,
    patterns: Range<usize>,
}

/// Keep each declaration, including unresolved targets and repeated names.
/// The lookup table for Go to Definition intentionally keeps only the first.
pub(super) fn collect(args: &GrammarArgs, text: &str) -> Vec<Declaration> {
    let spans = &args.span_manager.spans;
    let mut outline = Vec::new();
    let mut add = |ident: &Located<String>, kind, lines: &[RuleLineArgs]| {
        let TokenLocation::Range(name, _) = ident.location() else {
            return;
        };
        // The lexer keeps strings and Rust blocks whole. Parentheses and
        // brackets in grammar patterns can instead have separate spans,
        // including around a stray semicolon during error recovery.
        let mut depth = 0;
        let mut alternatives = Vec::new();
        let mut productions = lines.iter().peekable();
        for end in name..spans.len() {
            let token = &text[spans[end].byte_range()];
            match token {
                "(" | "[" => depth += 1,
                ")" | "]" => depth -= 1,
                _ => {}
            }
            if depth != 0 || !matches!(token, "|" | ";") {
                continue;
            }
            // Only show productions returned by the parser. A pipe skipped
            // during recovery must still stop the preceding alternative.
            if lines.len() > 1
                && let Some(line) = productions.peek()
                && let TokenLocation::Range(separator, _) = line.separator_location
                && separator < end
            {
                alternatives.push(Alternative::new(line, &spans[separator..end]));
                productions.next();
            }
            if token == ";" {
                // The tokens before a directive target are '%' and its keyword.
                let first = if kind == SymbolKind::FUNCTION {
                    name
                } else {
                    name - 2
                };
                outline.push(Declaration {
                    kind,
                    range: spans[first].byte_range().start..spans[end].byte_range().end,
                    name: spans[name].byte_range(),
                    alternatives,
                });
                break;
            }
        }
    };
    for start in &args.start_rule_name {
        add(start, SymbolKind::CONSTRUCTOR, &[]);
    }
    for (token, _) in &args.terminals {
        add(token, SymbolKind::CONSTANT, &[]);
    }
    for (merge, _) in &args.merges {
        add(merge, SymbolKind::METHOD, &[]);
    }
    for rule in &args.rules {
        add(&rule.name, SymbolKind::FUNCTION, &rule.rule_lines);
    }
    outline.sort_unstable_by_key(|item| item.range.start);
    outline
}

#[allow(deprecated)] // lsp-types still requires the deprecated field.
fn symbol(
    source: &Source,
    name: String,
    kind: SymbolKind,
    range: Range<usize>,
    selection: Range<usize>,
) -> DocumentSymbol {
    DocumentSymbol {
        name,
        kind,
        range: source.range(range),
        selection_range: source.range(selection),
        detail: None,
        tags: None,
        deprecated: None,
        children: None,
    }
}

impl Declaration {
    fn render(&self, source: &Source) -> DocumentSymbol {
        let ident = &source.text()[self.name.clone()];
        let name = match self.kind {
            SymbolKind::CONSTRUCTOR => format!("%start {ident}"),
            SymbolKind::CONSTANT => format!("%token {ident}"),
            SymbolKind::METHOD => format!("%merge {ident}"),
            _ => ident.to_owned(),
        };
        let mut parent = symbol(
            source,
            name,
            self.kind,
            self.range.clone(),
            self.name.clone(),
        );
        if !self.alternatives.is_empty() {
            parent.children = Some(
                self.alternatives
                    .iter()
                    .enumerate()
                    .map(|(i, alt)| alt.render(source, i + 1))
                    .collect(),
            );
        }
        parent
    }
}

impl Alternative {
    fn new(line: &RuleLineArgs, spans: &[proc_macro2::Span]) -> Self {
        // The leading colon or pipe gives even an empty production a target.
        let separator = spans[0].byte_range();
        let range = separator.start..spans.last().unwrap().byte_range().end;
        // Recovered patterns may lack spans. Use the tokens before the
        // action, excluding any intervening comments.
        let action = line
            .reduce_action
            .as_ref()
            .and_then(|stream| stream.clone().into_iter().next())
            .map_or(range.end, |action| action.span().byte_range().start);
        let patterns = spans[1..]
            .iter()
            .rev()
            .map(|span| span.byte_range())
            .find(|span| span.end <= action)
            .filter(|_| !line.tokens.is_empty() || line.precs.is_empty())
            .map_or(range.start..range.start, |last| {
                spans[1].byte_range().start..last.end
            });
        Self { range, patterns }
    }

    fn render(&self, source: &Source, number: usize) -> DocumentSymbol {
        let (label, selection) = if self.patterns.is_empty() {
            ("ε".to_owned(), self.range.start..self.range.start + 1)
        } else {
            // Collapse indentation but keep spaces inside string literals.
            let mut chars = source.text()[self.patterns.clone()]
                .split(['\n', '\r'])
                .map(str::trim)
                .filter(|line| !line.is_empty())
                .flat_map(|line| std::iter::once(' ').chain(line.chars()))
                .skip(1);
            let mut preview: String = chars
                .by_ref()
                .take(60)
                .map(|c| if c.is_control() { ' ' } else { c })
                .collect();
            if chars.next().is_some() {
                preview.push('…');
            }
            (preview, self.patterns.clone())
        };
        symbol(
            source,
            format!("{number}. {label}"),
            SymbolKind::FIELD,
            self.range.clone(),
            selection,
        )
    }
}

#[allow(deprecated)]
pub(super) fn symbols(source: &Source, uri: Uri, hierarchical: bool) -> DocumentSymbolResponse {
    let declarations = source
        .symbols()
        .outline
        .iter()
        .map(|item| item.render(source));
    if hierarchical {
        return DocumentSymbolResponse::Nested(declarations.collect());
    }
    let flat = |symbol: DocumentSymbol, container_name| SymbolInformation {
        name: symbol.name,
        kind: symbol.kind,
        tags: None,
        deprecated: None,
        location: Location::new(uri.clone(), symbol.selection_range),
        container_name,
    };
    let mut result = Vec::new();
    for mut parent in declarations {
        let children = parent.children.take().unwrap_or_default();
        let index = result.len();
        result.push(flat(parent, None));
        for child in children {
            result.push(flat(child, Some(result[index].name.clone())));
        }
    }
    DocumentSymbolResponse::Flat(result)
}

pub(super) fn respond(req: Request, documents: &Documents, hierarchical: bool) -> Response {
    let id = req.id.clone();
    let Ok((_, params)) = cast_request::<DocumentSymbolRequest>(req) else {
        return Response::new_err(
            id,
            ErrorCode::InvalidParams as i32,
            "Invalid document symbol parameters.".into(),
        );
    };
    let uri = params.text_document.uri;
    let Some(source) = documents.source(&uri) else {
        return Response::new_ok(id, serde_json::Value::Null);
    };
    match catch_lsp_panic(|| symbols(source, uri, hierarchical)) {
        Ok(result) => Response::new_ok(id, result),
        Err(message) => Response::new_err(id, ErrorCode::InternalError as i32, message),
    }
}
