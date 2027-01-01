//! Convert results to ordinary, self-contained LSP objects. Edits, commands
//! and opaque resolution data referring to the shadow document cannot escape.
use super::{super::position::Source, Query, projection::Projection};
use lsp_types::{CompletionItem, CompletionTextEdit, Diagnostic, Hover, Location, Position, Uri};
use serde_json::{Value, json};

pub(super) struct Mapping<'a> {
    pub projection: &'a Projection,
    pub source: &'a Source,
    pub target: &'a str,
}

impl Mapping<'_> {
    pub fn diagnostics(&self, result: Value) -> Vec<Diagnostic> {
        let Some(items) = result["items"].as_array() else {
            return Vec::new();
        };
        items
            .iter()
            .filter_map(|item| {
                // Module selection is reported separately on the grammar.
                if item["code"] == "unlinked-file" {
                    return None;
                }
                let Ok(mut d) = serde_json::from_value::<Diagnostic>(item.clone()) else {
                    eprintln!("RustyLR rust-analyzer: ignoring malformed diagnostic");
                    return None;
                };
                d.range = self.projection.range(self.source, d.range, false)?;
                d.related_information = None;
                d.data = None;
                d.source = Some("rust-analyzer".into());
                Some(d)
            })
            .collect()
    }

    pub fn response(
        &self,
        method: Query,
        result: Value,
        position: Position,
        local: &Value,
    ) -> Option<Value> {
        match method {
            Query::Signature => {
                let help: lsp_types::SignatureHelp = serde_json::from_value(result).ok()?;
                Some(json!(help))
            }
            Query::Hover => {
                let mut hover: Hover = serde_json::from_value(result).ok()?;
                if let Some(range) = hover.range {
                    hover.range = self.projection.range(self.source, range, false);
                }
                Some(json!(hover))
            }
            Query::Definition | Query::References(_) => {
                let links = result.as_array()?;
                let owner = super::file_path(&self.target.parse().ok()?)?;
                let mut defs = Vec::new();
                for link in links {
                    let mut uri: Uri = serde_json::from_value(
                        link.get("targetUri").or_else(|| link.get("uri"))?.clone(),
                    )
                    .ok()?;
                    let mut range = serde_json::from_value(
                        link.get("targetSelectionRange")
                            .or_else(|| link.get("range"))?
                            .clone(),
                    )
                    .ok()?;
                    let Some(path) = super::file_path(&uri) else {
                        continue;
                    };
                    if path == owner && !self.projection.in_parent(range) {
                        let Some(mapped) = self.projection.range(self.source, range, true) else {
                            continue;
                        };
                        range = mapped;
                        uri = self.source.uri.clone()?;
                    }
                    defs.push(Location::new(uri, range));
                }
                (!defs.is_empty()).then(|| json!(defs))
            }
            Query::Completion => {
                let items = result.get("items").unwrap_or(&result).as_array()?;
                let mut mapped = Vec::new();
                for item in items {
                    let Ok(mut item) = serde_json::from_value::<CompletionItem>(item.clone())
                    else {
                        continue;
                    };
                    if item.label.starts_with("__rustylr")
                        || item.label.starts_with("__RustyLR")
                        || item
                            .additional_text_edits
                            .as_ref()
                            .is_some_and(|v| !v.is_empty())
                    {
                        continue;
                    }
                    if let Some(edit) = &mut item.text_edit {
                        let CompletionTextEdit::Edit(edit) = edit else {
                            continue;
                        };
                        let Some(range) = self.projection.range(self.source, edit.range, false)
                        else {
                            continue;
                        };
                        if !(range.start <= position && position <= range.end) {
                            continue;
                        }
                        edit.range = range;
                    }
                    item.command = None;
                    item.data = None;
                    mapped.push(json!(item));
                }
                if mapped.is_empty() {
                    return None;
                }
                // Retain RustyLR's special variables when asking for a value.
                if let Some(items) = local.as_array() {
                    mapped.extend(
                        items
                            .iter()
                            .filter(|i| {
                                i["label"]
                                    .as_str()
                                    .is_some_and(|n| n.starts_with(['@', '$']))
                            })
                            .cloned(),
                    );
                }
                Some(Value::Array(mapped))
            }
        }
    }
}
