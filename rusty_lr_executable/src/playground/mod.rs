//! One syntax-only Playground for the native CLI and the browser. This module
//! accepts text, never opens files and never generates or invokes Rust code.

#[cfg(target_arch = "wasm32")]
mod bindings;
pub mod certificate;
mod diagram;
pub mod lists;
pub mod lookahead;
mod optimization;
pub mod profile;
pub mod replay;
pub mod state;
mod timeline;

use proc_macro2::{Spacing, TokenStream, TokenTree};
use rusty_lr_parser::grammar::{Grammar, StateDetails};
use rusty_lr_parser::{GrammarArgs, Location, Optimization, SpanManager};
#[cfg(target_arch = "wasm32")]
use serde::Deserialize;
use serde::Serialize;

// Diagram links always name a written nonterminal. Neither a generated
// helper nor the virtual entry production has a declaration to visit.
fn source_rule(g: &Grammar, id: usize) -> Option<&str> {
    use rusty_lr_core::{Symbol, TerminalSymbol};
    let rule = &g.builder.rules[id].rule;
    let nt = &g.nonterminals[rule.lhs];
    let augmented = matches!(
        rule.rhs.first(),
        Some(Symbol::Terminal(TerminalSymbol::VirtualStart(_)))
    );
    (!nt.is_auto_generated() && !augmented).then(|| nt.name.value().as_str())
}

pub use diagram::Diagram;
#[cfg(not(target_arch = "wasm32"))]
pub use optimization::Comparison;
#[cfg(not(target_arch = "wasm32"))]
pub use timeline::{Action, Event, Trace};

fn diagnostic(spans: &SpanManager, at: Location, message: &str) -> String {
    let line = spans.get_span_in_location(&at).start().line;
    format!("Line {line} · {message}")
}

pub const SAMPLES: &str = include_str!("samples.json");

pub const MAX_SOURCE: usize = 1024 * 1024;

// The grammar lexer recursively visits token groups. Bound its nesting
// before entering the lexer, including groups inside inert Rust actions.
fn check_groups(stream: TokenStream, depth: usize) -> Result<(), String> {
    if depth > 64 {
        return Err("Grammar nested more than 64 groups deep.".into());
    }
    for token in stream {
        if let TokenTree::Group(group) = token {
            check_groups(group.stream(), depth + 1)?;
        }
    }
    Ok(())
}

fn arguments(source: &str) -> Result<GrammarArgs, String> {
    if source.len() > MAX_SOURCE {
        return Err("Keep the grammar within 1 MiB.".into());
    }
    let tokens = source
        .parse::<TokenStream>()
        .map_err(|e| format!("Line {} · {e}", e.span().start().line))?;
    // Find the top-level separator in Rust token trees. Strings, comments
    // and macro bodies in the prelude can contain their own percent signs.
    let mut iter = tokens.clone().into_iter().peekable();
    let mut file = false;
    while let Some(token) = iter.next() {
        if let TokenTree::Punct(p) = token
            && p.as_char() == '%'
            && p.spacing() == Spacing::Joint
            && let Some(TokenTree::Punct(q)) = iter.peek()
            && q.as_char() == '%'
            && q.spacing() == Spacing::Alone
        {
            iter.next();
            file = true;
            break;
        }
    }
    let body = if file { iter.collect() } else { tokens };
    check_groups(body.clone(), 0)?;
    let mut args = Grammar::parse_args(body)
        .map_err(|(e, sm)| diagnostic(&sm, e.location(), &e.short_message()))?;
    if let Some(e) = args.error_recovered.first() {
        return Err(diagnostic(&args.span_manager, e.location, &e.message));
    }
    // Keep the Playground's shorthand for character grammar fragments.
    if !file && args.token_typename.is_empty() && args.terminals.is_empty() {
        args.token_typename
            .push((Location::CallSite, "char".parse().unwrap()));
    }
    Grammar::arg_check_error(&args).map_err(|e| {
        diagnostic(
            &args.span_manager,
            e.locations().first().copied().unwrap_or_default(),
            &e.short_message(),
        )
    })?;
    Ok(args)
}

#[derive(Serialize)]
pub struct Analysis {
    pub algorithm: &'static str,
    pub states: usize,
    pub diagnostics: Vec<Report>,
}

#[derive(Serialize)]
pub struct Report {
    pub level: &'static str,
    pub line: Option<usize>,
    pub message: String,
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub lookahead: Vec<lookahead::Pair>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub conflict: Option<lookahead::Conflict>,
}

pub struct Project {
    grammar: Grammar,
    starts: Vec<String>,
}

impl Project {
    fn resolve(args: GrammarArgs) -> Result<Self, String> {
        let starts = args
            .start_rule_name
            .iter()
            .map(|s| s.value().clone())
            .collect();
        let spans = args.span_manager.clone();
        let grammar =
            Grammar::from_grammar_args_with_diagnostics(args).map_err(|(error, report)| {
                let message =
                    report.map_or_else(|| error.short_message(), |r| r.format_plain(false));
                diagnostic(
                    &spans,
                    error.locations().first().copied().unwrap_or_default(),
                    &message,
                )
            })?;
        Ok(Self { grammar, starts })
    }

    pub fn build(source: &str) -> Result<Self, String> {
        Self::build_table(arguments(source)?, Optimization::None)
    }

    // Table comparisons, certificate inspection and replay can use a compressed table.
    // The inspector can also request the optimized tree and Context.
    fn build_table(args: GrammarArgs, level: Optimization) -> Result<Self, String> {
        Self::build_with_state(args, level, None)
    }

    fn build_with_state(
        mut args: GrammarArgs,
        level: Optimization,
        analysis: Option<usize>,
    ) -> Result<Self, String> {
        args.optimization = level;
        Self::resolve(args)?.finish_table(analysis)
    }

    fn finish_table(mut self, analysis: Option<usize>) -> Result<Self, String> {
        let grammar = &mut self.grammar;
        // Match the build script's pass limit. At None only mandatory
        // normalization, cycle checks and precedence still apply.
        grammar.optimize(25);
        grammar.builder = grammar.create_builder().map_err(|e| {
            diagnostic(
                &grammar.span_manager,
                e.locations().first().copied().unwrap_or_default(),
                &e.short_message(),
            )
        })?;
        grammar.build_grammar_with_analysis_state(analysis);
        if let Some(error) = grammar.render_conflict_errors().first() {
            return Err(error.format_plain(false));
        }
        Ok(self)
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn grammar(&self) -> &Grammar {
        &self.grammar
    }

    fn mode(&self) -> &'static str {
        if self.grammar.is_char {
            "char"
        } else if self.grammar.is_u8 {
            "u8"
        } else {
            "tokens"
        }
    }

    // Use the same renderers and suppression policy as the native grammar
    // checker. This report describes the table, independent of any input.
    pub fn analysis(&self) -> Analysis {
        self.reports(false)
    }

    fn reports(&self, interactive: bool) -> Analysis {
        use rusty_lr_parser::grammar::{DiagnosticLevel, RenderedDiagnostic};
        let g = &self.grammar;
        let report = |d: RenderedDiagnostic, info: Option<&rusty_lr_parser::error::Info>| Report {
            level: match d.level {
                DiagnosticLevel::Error => "error",
                DiagnosticLevel::Warning => "warning",
                DiagnosticLevel::Note => "note",
                DiagnosticLevel::Help => "help",
            },
            line: d
                .labels
                .iter()
                .find(|label| label.is_primary && label.location != Location::CallSite)
                .map(|label| {
                    g.span_manager
                        .get_span_in_location(&label.location)
                        .start()
                        .line
                }),
            message: d.format_plain(false),
            lookahead: info
                .map(|i| lookahead::pairs(g, i, interactive))
                .unwrap_or_default(),
            conflict: info
                .filter(|_| interactive)
                .and_then(|i| lookahead::conflict(g, i)),
        };
        let warnings = g
            .warnings
            .iter()
            .filter(|w| !g.is_warning_allowed(w))
            .map(|w| report(g.render_warning(w), None));
        let infos = g
            .infos
            .iter()
            .filter(|i| !g.is_info_allowed(i))
            .map(|i| report(g.render_info(i), Some(i)));
        Analysis {
            algorithm: if g.lalr { "LALR(1)" } else { "LR(1)" },
            states: g.states.len(),
            diagnostics: warnings.chain(infos).collect(),
        }
    }

    pub fn state(&self, index: usize) -> Result<String, String> {
        let details = StateDetails::inspect(&self.grammar.states, index);
        state::render(&self.grammar, "State", index, details.as_ref())
    }
}

pub fn diagram(source: &str) -> Result<Diagram, String> {
    let mut args = arguments(source)?;
    args.optimization = Optimization::None;
    // Rules and source ranges are available without building any LR rows.
    let project = Project::resolve(args.clone())?;
    diagram::read(&project, source, &args)
}

pub fn json(value: &impl Serialize) -> Result<Vec<u8>, String> {
    serde_json::to_vec(value).map_err(|e| e.to_string())
}

// Use the same token spans as diagnostics, even when Rust in the prelude
// or an action contains strings that look like declarations. No LR table
// is needed to jump to a rule in an incomplete project.
#[cfg(target_arch = "wasm32")]
fn outline(source: &str) -> Result<Vec<u8>, String> {
    let args = arguments(source)?;
    #[derive(Serialize)]
    struct Site<'a> {
        kind: &'static str,
        name: &'a str,
        range: [usize; 2],
    }
    let starts = args.start_rule_name.iter().map(|s| ("%start", s));
    let rules = args.rules.iter().map(|rule| ("Rule", &rule.name));
    let tokens = args.terminals.iter().map(|(name, _)| ("%token", name));
    let sites: Vec<_> = starts
        .chain(rules)
        .chain(tokens)
        .filter_map(|(kind, name)| {
            let span = args.span_manager.get_byterange(&name.location())?;
            Some(Site {
                kind,
                name: name.value(),
                range: [span.start, span.end],
            })
        })
        .collect();
    json(&sites)
}

#[cfg(target_arch = "wasm32")]
pub fn request(bytes: &[u8]) -> Vec<u8> {
    #[derive(Deserialize)]
    #[serde(tag = "op", rename_all = "lowercase")]
    enum Request {
        Samples,
        Profile {
            source: String,
            #[serde(default)]
            inputs: Vec<String>,
            start: Option<String>,
            weights: Option<Vec<u32>>,
            preview: Option<String>,
            occurrence: Option<usize>,
        },
        Bindings {
            #[serde(default)]
            recovery: bool,
            source: String,
            level: Option<String>,
            input: String,
            start: Option<String>,
        },
        Certificate {
            source: String,
            level: Option<String>,
            document: String,
        },
        Parse {
            source: String,
            input: String,
            start: Option<String>,
        },
        Analyze {
            source: String,
            level: Option<String>,
            #[serde(default)]
            interactive: bool,
        },
        Diagram {
            source: String,
        },
        Outline {
            source: String,
        },
        Replay {
            source: String,
            input: String,
            start: Option<String>,
            level: String,
            #[serde(default)]
            mode: replay::Mode,
        },
        Optimization {
            source: String,
            level: String,
        },
        State {
            source: String,
            index: usize,
            level: Option<String>,
            #[serde(default)]
            analysis: bool,
        },
        StateView {
            source: String,
            index: usize,
            level: String,
            analysis: bool,
        },
    }
    let run = || match serde_json::from_slice(bytes).map_err(|e| e.to_string())? {
        Request::Certificate {
            source,
            level,
            document,
        } => json(&certificate::inspect(&source, level.as_deref(), &document)?),
        Request::Profile {
            source,
            inputs,
            start,
            weights,
            preview,
            occurrence,
        } => json(&profile::run(
            &source,
            inputs,
            start.as_deref(),
            weights.as_deref(),
            preview.as_deref(),
            occurrence,
        )?),
        Request::Samples => Ok(SAMPLES.as_bytes().to_vec()),
        Request::Bindings {
            recovery,
            source,
            input,
            start,
            level,
        } => bindings::inspect(
            &source,
            &input,
            start.as_deref(),
            level.as_deref().unwrap_or("none"),
            recovery,
        ),
        Request::Parse {
            source,
            input,
            start,
        } => json(&Project::build(&source)?.parse(&input, start.as_deref())?),
        Request::Analyze {
            source,
            level,
            interactive,
        } => {
            let level = level.as_deref().unwrap_or("none").parse::<Optimization>()?;
            let project = Project::build_table(arguments(&source)?, level)?;
            json(&if interactive {
                project.reports(true)
            } else {
                project.analysis()
            })
        }
        Request::Diagram { source } => json(&diagram(&source)?),
        Request::Outline { source } => outline(&source),
        Request::Replay {
            source,
            input,
            start,
            level,
            mode,
        } => json(&Project::replay(
            &source,
            &input,
            start.as_deref(),
            &level,
            mode,
        )?),
        Request::Optimization { source, level } => json(&Project::compare(&source, &level)?),
        Request::StateView {
            source,
            index,
            level,
            analysis,
        } => {
            let project = Project::build_with_state(
                arguments(&source)?,
                level.parse()?,
                analysis.then_some(index),
            )?;
            state::view(&project.grammar, index, analysis)
        }
        Request::State {
            source,
            index,
            level,
            analysis: true,
        } => {
            let level = level.as_deref().unwrap_or("none").parse::<Optimization>()?;
            let project = Project::build_with_state(arguments(&source)?, level, Some(index))?;
            let g = &project.grammar;
            json(&state::render(
                g,
                "Analysis state",
                index,
                g.analysis_state.as_deref(),
            )?)
        }
        Request::State {
            analysis: false,
            source,
            index,
            level,
        } => json(&Project::inspect(
            &source,
            index,
            level.as_deref().unwrap_or("none"),
        )?),
    };
    run().unwrap_or_else(|error: String| {
        serde_json::to_vec(&serde_json::json!({"error": error})).unwrap()
    })
}
