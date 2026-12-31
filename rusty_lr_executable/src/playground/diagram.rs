use super::{GrammarArgs, Project};
use rusty_lr_parser::{PatternArgs as Pattern, PrecDPrecArgs, SpanManager};
use serde::Serialize;
use serde_json::{Value, json};
use std::collections::HashMap;

mod dependencies;

// Preserve declaration order and distinguish an empty production from a
// terminal with no children. Source labels exclude the Rust reduce action.
#[derive(Serialize)]
pub struct Diagram {
    pub(crate) start: String,
    starts: Vec<String>,
    mode: &'static str,
    definitions: Vec<(String, Vec<Vec<Value>>)>,
    pub sources: Vec<(String, Vec<String>)>,
    dependencies: dependencies::Dependencies,
}

struct Reader<'a> {
    source: &'a str,
    spans: &'a SpanManager,
    rules: HashMap<&'a str, usize>,
}

impl Reader<'_> {
    fn written(&self, p: &Pattern) -> String {
        self.spans
            .get_byterange(&p.location())
            .and_then(|range| self.source.get(range))
            .map(str::to_owned)
            .unwrap_or_else(|| p.to_string())
    }

    fn pattern(&self, p: &Pattern) -> Value {
        match p {
            Pattern::Group { alternatives, .. } => {
                let paths = alternatives
                    .iter()
                    .map(|alt| {
                        alt.iter()
                            .map(|item| self.pattern(item))
                            .collect::<Vec<_>>()
                    })
                    .collect::<Vec<_>>();
                json!({"paths":paths})
            }
            Pattern::Exclamation { base, .. } => self.pattern(base),
            Pattern::Plus { base, .. } => json!({"paths":[[self.pattern(base)]],"repeat":"Repeat"}),
            Pattern::Star { base, .. } => {
                json!({"paths":[[],[self.pattern(base)]],"repeat":"Repeat"})
            }
            Pattern::Question { base, .. } => {
                json!({"paths":[[],[self.pattern(base)]],"repeat":false})
            }
            Pattern::Counted { base, bounds, .. } => {
                let (min, max) = bounds.inclusive();
                let mut paths = Vec::new();
                if min == 0 {
                    paths.push(vec![]);
                }
                if max > 0 {
                    paths.push(vec![self.pattern(base)]);
                }
                let repeat = if max <= 1 {
                    Value::Bool(false)
                } else if min == max {
                    json!(format!("{max} total"))
                } else {
                    json!(format!("{}–{max} total", min.max(1)))
                };
                json!({"paths":paths,"repeat":repeat})
            }
            Pattern::Sep {
                base,
                delimiter,
                at_least_one,
                trailing,
                ..
            } => {
                let repeat = format!("Repeat after {}", self.written(delimiter));
                let mut paths = Vec::new();
                if !at_least_one {
                    paths.push(vec![]);
                }
                let item = self.pattern(base);
                if trailing.is_some() {
                    let list = json!({"paths":[[item]], "repeat":repeat});
                    paths.push(vec![list, json!({"paths":[[],[self.pattern(delimiter)]]})]);
                    json!({"paths":paths})
                } else {
                    paths.push(vec![item]);
                    json!({"paths":paths, "repeat":repeat})
                }
            }
            _ => Value::String(self.written(p)),
        }
    }
}

pub(super) fn read(project: &Project, source: &str, args: &GrammarArgs) -> Result<Diagram, String> {
    let reader = Reader {
        source,
        spans: &args.span_manager,
        rules: args
            .rules
            .iter()
            .enumerate()
            .map(|(i, rule)| (rule.name.value().as_str(), i))
            .collect(),
    };
    let mut definitions = Vec::new();
    let mut sources = Vec::new();
    let mut dependencies = dependencies::Dependencies::new(&project.grammar, args);
    for rule in &args.rules {
        let mut alternatives = Vec::new();
        let mut labels = Vec::new();
        let mut sites = Vec::new();
        for line in &rule.rule_lines {
            alternatives.push(line.tokens.iter().map(|(_, p)| reader.pattern(p)).collect());
            let start = line.tokens.first().and_then(|(binding, p)| {
                let loc = binding
                    .as_ref()
                    .map_or_else(|| p.location(), |b| b.location());
                reader.spans.get_byterange(&loc).map(|r| r.start)
            });
            let last = line
                .precs
                .last()
                .and_then(|prec| match prec {
                    PrecDPrecArgs::Prec(p) => Some(p.location()),
                    PrecDPrecArgs::DPrec(p) => Some(p.location()),
                    PrecDPrecArgs::None => None,
                })
                .or_else(|| line.tokens.last().map(|(_, p)| p.location()));
            let label = if let Some(last) = last {
                let from = start.or_else(|| {
                    reader
                        .spans
                        .get_byterange(&line.separator_location)
                        .map(|r| r.end)
                });
                from.zip(reader.spans.get_byterange(&last))
                    .and_then(|(from, r)| source.get(from..r.end))
                    .ok_or("Cannot locate production in source.")?
                    .trim()
            } else {
                ""
            };
            sites.push(dependencies.production(&reader, line, start.unwrap_or_default())?);
            labels.push(label.to_string());
        }
        definitions.push((rule.name.value().clone(), alternatives));
        sources.push((rule.name.value().clone(), labels));
        dependencies.references.push(sites);
    }
    Ok(Diagram {
        start: project.starts.first().ok_or("Missing %start.")?.clone(),
        starts: project.starts.clone(),
        mode: project.mode(),
        definitions,
        sources,
        dependencies,
    })
}
