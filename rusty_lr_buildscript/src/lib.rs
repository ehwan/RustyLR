//! Generate RustyLR parsers from a Cargo build script.
//!
//! Enable the `build` feature on the [`rusty_lr`](https://docs.rs/rusty_lr) build
//! dependency and use `rusty_lr::build::Builder` in `build.rs`.
//!
//! ```ignore
//! use rusty_lr::build::Builder;
//!
//! fn main() {
//!     println!("cargo::rerun-if-changed=src/parser/parser.rustylr");
//!
//!     let output_dir = std::env::var("OUT_DIR").unwrap();
//!     let output = format!("{}/parser.rs", output_dir);
//!     Builder::new()
//!        .file("src/parser/parser.rustylr")
//!        .build(&output);
//! }
//! ```

pub mod output;
pub use rusty_lr_parser::{Optimization, TableLayout};
mod split;
mod utils;

use codespan_reporting::diagnostic::Diagnostic;
use codespan_reporting::diagnostic::{Label, LabelStyle};
use codespan_reporting::files::{Files, SimpleFiles};
use codespan_reporting::term;
use codespan_reporting::term::termcolor::ColorChoice;
use codespan_reporting::term::termcolor::StandardStream;

use proc_macro2::TokenStream;

use quote::quote;
use rusty_lr_parser::error::ArgError;
use rusty_lr_parser::error::ParseArgError;
use rusty_lr_parser::error::ParseError;

use std::fs::read;
use std::fs::write;

/// reexport
pub use rusty_lr_parser::target_rusty_lr_version;

/// Optional CLI notes keyed by the grammar's diagnostic index.
/// Indices cover all entries of `Grammar::infos` followed by all entries of
/// `Grammar::warnings`, including suppressed entries so display filters never
/// move a note to another diagnostic.
pub type DiagnosticNotes<'a> = dyn FnMut(
        &rusty_lr_parser::grammar::Grammar,
        &str,
    ) -> std::collections::BTreeMap<usize, Vec<String>>
    + 'a;

struct Analysis {
    user_stream: TokenStream,
    grammar: rusty_lr_parser::grammar::Grammar,
    reference: Option<Box<rusty_lr_parser::GrammarArgs>>,
}

/// Main entry for the build script
pub struct Builder {
    /// input_file to read
    input_file: Option<String>,

    /// Row to inspect before runtime table compression.
    analysis_state: Option<usize>,
    track_ambiguity: bool,
    require_verification: bool,
    require_unique: bool,
    require_path_equivalence: bool,
    action_contract: Option<std::path::PathBuf>,

    /// Report conflicts and recursive merge cost notes. Denied conflicts always fail generation.
    note_conflicts: bool,
    cargo_conflict_warnings: Option<bool>,

    /// Print debug information about conflicts resolving process by any `%left`, `%right`, or `%precedence` directive.
    note_conflicts_resolving: bool,

    /// Print debug information about optimization process.
    note_optimization: bool,

    /// Print to stderr.
    stderr: bool,

    /// Print backtrace of production rules when conflicts occurred. ruleset could be messed up
    note_backtrace: bool,
    compact_lookahead: bool,

    /// Set by the standalone CLI. Also permits looking for the checker
    /// beside the running executable. Leave this false in build scripts.
    pub is_executable: bool,
    /// if Some, override the settings with these values
    optimization: Option<Optimization>,
    layout: Option<rusty_lr_parser::TableLayout>,
    dense_limit: Option<usize>,
}

impl Builder {
    pub fn new() -> Self {
        Self {
            input_file: None,
            analysis_state: None,
            track_ambiguity: false,
            require_verification: false,
            require_unique: false,
            require_path_equivalence: false,
            action_contract: None,
            note_conflicts: true,
            cargo_conflict_warnings: None,
            note_conflicts_resolving: true,
            stderr: false,
            note_optimization: true,
            note_backtrace: true,
            compact_lookahead: false,
            is_executable: false,

            optimization: None,
            layout: None,
            dense_limit: None,
        }
    }

    /// Fail generation if the Lean checker is missing. The default is to
    /// warn and continue. A checker failure always stops generation.
    /// Run `rustylr checker install` on the build host or set
    /// `RUSTYLR_CHECKER` to the absolute path of a trusted checker.
    /// This option requires code generation, so it cannot be combined with [`Self::analyze`].
    pub fn require_verification(&mut self, required: bool) -> &mut Self {
        self.require_verification = required;
        self
    }

    /// Require the Lean checker to prove at most one accepting path for each
    /// start and complete token sequence in the resolved LR table. Optimized
    /// builds must lift distinct successes to distinct unoptimized successes.
    /// Incomplete proofs and unsupported tables fail generation. This does
    /// not prove uniqueness of CFG derivations or evaluate Rust actions.
    ///
    /// Implies strict generator verification. Incompatible with [Self::analyze].
    pub fn require_unique(&mut self, required: bool) -> &mut Self {
        self.require_unique = required;
        self
    }

    /// Compare this grammar with the same parsed input at [Optimization::None].
    /// Require equal numbers of accepting syntax paths and equal ordered
    /// builder choices for every start and finite input, including ambiguous
    /// words. Unsupported comparisons and incomplete proofs fail generation.
    /// This does not compare Rust values, callbacks, recovery or merges.
    ///
    /// Implies strict verification. Can be combined with [Self::require_unique].
    /// Incompatible with [Self::analyze].
    pub fn require_path_equivalence(&mut self, required: bool) -> &mut Self {
        self.require_path_equivalence = required;
        self
    }

    /// Require the checker to verify a complete JSON action contract for
    /// all original grammar trees. Checks the supplied pure expressions,
    /// including any merge operators, without running user Rust callbacks.
    /// Implies strict verification and combines with both path properties.
    /// Incompatible with [Self::analyze].
    ///
    /// In a build script, include the contract in `cargo::rerun-if-changed`
    /// alongside the grammar. Use a separate file from the generated Rust.
    pub fn require_action_contract(&mut self, path: impl Into<std::path::PathBuf>) -> &mut Self {
        self.action_contract = Some(path.into());
        self
    }

    fn requires_paths(&self) -> bool {
        self.require_unique || self.require_path_equivalence
    }

    fn requires_verification(&self) -> bool {
        self.require_verification || self.requires_paths() || self.action_contract.is_some()
    }

    /// Retain one conflict analysis row before compression without changing
    /// generated code. [`Grammar::analysis_state`](rusty_lr_parser::grammar::Grammar::analysis_state)
    /// is `None` if the index is out of range.
    pub fn analysis_state(&mut self, index: usize) -> &mut Self {
        self.analysis_state = Some(index);
        self
    }

    /// Retain confirmed ambiguity evidence for individual conflict pairs
    /// in `grammar.builder.confirmed_ambiguities` when calling [`Self::analyze`].
    /// Shared shifts can use additional bounded replays. The diagnostic
    /// budget, displayed examples and deny policies are unchanged.
    pub fn track_ambiguity(&mut self, enabled: bool) -> &mut Self {
        self.track_ambiguity = enabled;
        self
    }

    /// Override the grammar's optimization level for this build.
    pub fn optimization(&mut self, level: Optimization) -> &mut Self {
        self.optimization = Some(level);
        self
    }

    /// Set layout strategy (dense, sparse, auto)
    pub fn layout(&mut self, layout: rusty_lr_parser::TableLayout) -> &mut Self {
        self.layout = Some(layout);
        self
    }
    /// Set dense limit in bytes for auto-layout detection
    pub fn dense_limit(&mut self, limit: usize) -> &mut Self {
        self.dense_limit = Some(limit);
        self
    }
    /// Deprecated: use layout(TableLayout::Dense) instead
    #[deprecated(since = "0.66.0", note = "Use `layout(TableLayout::Dense)` instead")]
    pub fn dense(&mut self, dense: bool) -> &mut Self {
        self.layout = Some(if dense {
            rusty_lr_parser::TableLayout::Dense
        } else {
            rusty_lr_parser::TableLayout::Sparse
        });
        self
    }

    /// set input file
    pub fn file(&mut self, filename: &str) -> &mut Self {
        self.input_file = Some(filename.to_string());
        self
    }

    /// Report conflicts and recursive merge cost notes. Denied conflicts always fail generation.
    pub fn note_conflicts(&mut self, val: bool) -> &mut Self {
        self.note_conflicts = val;
        self
    }

    /// By default Cargo receives one conflict summary per grammar and separate
    /// recursive merge cost notes. Set true to forward every visible conflict
    /// group, or false to use ordinary build script output only.
    /// Respects `note_conflicts` and grammar suppressions.
    pub fn cargo_conflict_warnings(&mut self, enabled: bool) -> &mut Self {
        self.cargo_conflict_warnings = Some(enabled);
        self
    }

    /// Print debug information about conflicts resolving process by any `%left`, `%right`, or `%precedence` directive.
    pub fn note_conflicts_resolving(&mut self, val: bool) -> &mut Self {
        self.note_conflicts_resolving = val;
        self
    }

    /// Print debug information about optimization process.
    pub fn note_optimization(&mut self, val: bool) -> &mut Self {
        self.note_optimization = val;
        self
    }

    /// Print to stderr.
    pub fn stderr(&mut self, val: bool) -> &mut Self {
        self.stderr = val;
        self
    }

    /// Print backtrace of production rules when conflicts occurred. ruleset could be messed up
    pub fn note_backtrace(&mut self, val: bool) -> &mut Self {
        self.note_backtrace = val;
        self
    }

    /// Shorten fully bounded CLI conflicts only when the diagnostic callback
    /// supplied links to their evidence. Cargo diagnostics stay unchanged.
    pub fn compact_lookahead(&mut self, val: bool) -> &mut Self {
        self.compact_lookahead = val;
        self
    }

    fn stream(&self) -> StandardStream {
        if self.stderr {
            StandardStream::stderr(ColorChoice::Auto)
        } else {
            StandardStream::stdout(ColorChoice::Auto)
        }
    }

    fn print_conflict_summary(&self, message: &str) {
        self.print_summary(message, self.cargo_conflict_warnings);
    }

    fn print_summary(&self, message: &str, cargo: Option<bool>) {
        // Do not allow a newline in a path or grammar to start a Cargo instruction.
        let line = message.replace(['\r', '\n'], " ");
        if cargo.unwrap_or_else(|| std::env::var_os("OUT_DIR").is_some()) {
            println!("cargo:warning={line}");
        } else if self.stderr {
            eprintln!("{line}");
        } else {
            println!("{line}");
        }
    }

    fn with_extra_note(mut diag: Diagnostic<usize>, note: String) -> Diagnostic<usize> {
        diag.notes.push(note);
        diag
    }

    /// build and emit code to output file
    pub fn build(&self, output_file: &str) {
        let output = match self.build_impl() {
            Ok(output) => {
                let stream1 = output.user_stream;
                let stream2 = output.generated_stream;
                quote! {
                    #stream1
                    #stream2
                }
            }
            Err(msg) => {
                panic!("{}", msg)
            }
        };

        write(output_file, output.to_string()).expect("Failed to write to file");
    }

    /// Convert a unified `RenderedDiagnostic` from `rusty_lr_parser` into a `codespan_reporting::Diagnostic`.
    fn rendered_to_codespan(
        &self,
        rendered: &rusty_lr_parser::grammar::RenderedDiagnostic,
        file_id: usize,
        spans: &rusty_lr_parser::SpanManager,
    ) -> Diagnostic<usize> {
        let mut diag = match rendered.level {
            rusty_lr_parser::grammar::DiagnosticLevel::Error => Diagnostic::error(),
            rusty_lr_parser::grammar::DiagnosticLevel::Warning => Diagnostic::warning(),
            rusty_lr_parser::grammar::DiagnosticLevel::Note => Diagnostic::note(),
            rusty_lr_parser::grammar::DiagnosticLevel::Help => Diagnostic::help(),
        };
        if let Some(code) = rendered.code {
            diag = diag.with_code(code);
        }
        let labels = rendered
            .labels
            .iter()
            .map(|lbl| {
                let range = spans.get_byterange(&lbl.location).unwrap_or(0..0);
                if lbl.is_primary {
                    Label::primary(file_id, range).with_message(lbl.message.clone())
                } else {
                    Label::secondary(file_id, range).with_message(lbl.message.clone())
                }
            })
            .collect();

        let mut notes = rendered.notes.clone();
        for help in &rendered.helps {
            notes.push(format!("help: {help}"));
        }
        if self.note_backtrace && !rendered.backtrace_notes.is_empty() {
            if self.is_executable {
                notes.push("--no-backtrace to disable backtracing".to_string());
            }
            notes.extend(rendered.backtrace_notes.iter().cloned());
        }

        diag.with_message(rendered.title.clone())
            .with_labels(labels)
            .with_notes(notes)
    }

    /// Check the grammar and report diagnostics without emitting parser code.
    pub fn analyze(&self) -> Result<rusty_lr_parser::grammar::Grammar, String> {
        self.analyze_with_notes(None)
    }

    /// Like [Self::analyze], with optional extra diagnostic notes for CLI output.
    /// The callback receives the original file contents and the resolved grammar.
    pub fn analyze_with_notes(
        &self,
        notes: Option<&mut DiagnosticNotes<'_>>,
    ) -> Result<rusty_lr_parser::grammar::Grammar, String> {
        if self.requires_verification() {
            return Err("verification requires generating a parser".into());
        }
        self.analyze_impl(false, notes).map(|a| a.grammar)
    }

    fn analyze_impl(
        &self,
        emit: bool,
        notes: Option<&mut DiagnosticNotes<'_>>,
    ) -> Result<Analysis, String> {
        if self.input_file.is_none() {
            eprintln!("Input file not set");
            return Err("Input file not set".to_string());
        }

        let input_file = self.input_file.as_ref().unwrap();
        // read file
        let input_bytes = match read(input_file) {
            Ok(bytes) => bytes,
            Err(e) => {
                let message = format!("Error reading file: {}", e);
                eprintln!("{}", message);
                return Err(message);
            }
        };

        let str = match String::from_utf8(input_bytes) {
            Ok(str) => str,
            Err(e) => {
                let message = format!("Error reading utf-8: {}", e);
                eprintln!("{}", message);
                return Err(message);
            }
        };

        let mut files = SimpleFiles::new();
        let file_id = files.add(input_file, str.clone());

        // lex with proc-macro2
        let token_stream: TokenStream = match str.parse() {
            Ok(token_stream) => token_stream,
            Err(e) => {
                let range = e.span().byte_range();
                let diag = Diagnostic::error()
                    .with_message("Lexing error")
                    .with_labels(vec![
                        Label::primary(file_id, range).with_message(e.to_string()),
                    ]);
                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
                return Err("Lexing error".to_string());
            }
        };

        // split stream by '%%'
        let (output_stream, macro_stream) = match split::split_stream(token_stream) {
            Ok((output_stream, macro_stream)) => (output_stream, macro_stream),
            Err(_) => {
                let diag = Diagnostic::error()
                    .with_message("Cannot find `%%`")
                    .with_notes(vec![
                    "Please put `%%` to separate the code part and the context-free grammar part"
                        .to_string(),
                ]);
                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
                return Err(diag.message);
            }
        };

        let mut parsed = match rusty_lr_parser::grammar::ParsedGrammar::parse(macro_stream, emit) {
            Ok(parsed) => parsed,
            Err((e, sm)) => {
                let diag = match e {
                    ParseArgError::Allocation(error) => {
                        Diagnostic::error().with_message(error.to_string())
                    }
                    ParseArgError::MacroLineParse { location, message } => Diagnostic::error()
                        .with_message("Parse Failed")
                        .with_labels(vec![
                            Label::primary(file_id, sm.get_byterange(&location).unwrap_or(0..0))
                                .with_message("Error here"),
                        ])
                        .with_notes(vec![message]),
                };

                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
                return Err(diag.message);
            }
        };

        let grammar_args = &mut parsed.args;
        for error in &grammar_args.error_recovered {
            let range = grammar_args
                .span_manager
                .get_byterange(&error.location)
                .unwrap_or(0..0);
            let diag = Diagnostic::error()
                .with_message("Syntax error in grammar")
                .with_labels(vec![
                    Label::primary(file_id, range).with_message(error.message.clone()),
                ])
                .with_notes(vec![format!("refer to: {}", error.link)]);
            let writer = self.stream();
            let config = codespan_reporting::term::Config::default();
            term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                .expect("Failed to write to stderr");
        }

        if !grammar_args.error_recovered.is_empty() {
            return Err("Syntax error in grammar".to_string());
        }

        match rusty_lr_parser::grammar::Grammar::arg_check_error(grammar_args) {
            Ok(_) => {}
            Err(e) => {
                let diag = match e {
                    ArgError::MultipleModulePrefixDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %moduleprefix definition")
                            .with_labels(labels)
                            .with_notes(vec![
                                "Only one %moduleprefix definition is allowed".to_string(),
                            ])
                    }
                    ArgError::MultipleErrorDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %error definition")
                            .with_labels(labels)
                            .with_notes(vec!["Only one %error definition is allowed".to_string()])
                    }
                    ArgError::MultipleTokenTypeDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %tokentype definition")
                            .with_labels(labels)
                            .with_notes(vec![
                                "Only one %tokentype definition is allowed".to_string(),
                            ])
                    }
                    ArgError::MultipleLocationDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %location definition")
                            .with_labels(labels)
                            .with_notes(vec![
                                "Only one %location definition is allowed".to_string(),
                            ])
                    }

                    ArgError::MultipleStartDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %start definition")
                            .with_labels(labels)
                            .with_notes(vec!["Only one %start definition is allowed".to_string()])
                    }
                    ArgError::MultiplePrecDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %prec definition")
                            .with_labels(labels)
                            .with_notes(vec!["%prec must be unique".to_string()])
                    }
                    ArgError::MultipleDPrecDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple %dprec definition")
                            .with_labels(labels)
                            .with_notes(vec!["%dprec must be unique".to_string()])
                    }

                    ArgError::StartNotDefined => Diagnostic::error()
                        .with_message("%start not defined")
                        .with_labels(vec![])
                        .with_notes(vec![
                            "%start must be defined".to_string(),
                            ">>> %start <non-terminal>".to_string(),
                        ]),
                    ArgError::TokenTypeNotDefined => Diagnostic::error()
                        .with_message("%tokentype not defined")
                        .with_labels(vec![])
                        .with_notes(vec![
                            "%tokentype must be defined".to_string(),
                            ">>> %tokentype <TokenType>".to_string(),
                        ]),

                    ArgError::MultipleNameDefinition(name, locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&loc)
                                .unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message(format!("Multiple name definition: {}", name))
                            .with_labels(labels)
                            .with_notes(vec!["Name must be unique".to_string()])
                    }
                    ArgError::ReservedName(names) => {
                        let mut labels = Vec::new();
                        for name in names.iter() {
                            let range = grammar_args
                                .span_manager
                                .get_byterange(&name.location())
                                .unwrap_or(0..0);
                            let message = "used here";
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Reserved name used")
                            .with_labels(labels)
                            .with_notes(vec!["Name is reserved and cannot be used".to_string()])
                    }

                    ArgError::DuplicateStartSymbol { location, name } => {
                        let range = grammar_args
                            .span_manager
                            .get_byterange(&location)
                            .unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(format!("Duplicate start symbol definition: `{}`", name))
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("duplicate start symbol defined here"),
                            ])
                    }
                };

                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
                return Err(diag.message);
            }
        };

        if let Some(level) = self.optimization {
            grammar_args.optimization = level;
        }
        if let Some(layout) = self.layout {
            grammar_args.layout = layout;
        }
        if let Some(limit) = self.dense_limit {
            grammar_args.dense_limit = limit;
        }

        let span_manager = grammar_args.span_manager.clone();
        // Use the very same parsed source and overrides, even if a file on
        // disk changes while the optimized build is in progress.
        let reference = (self.requires_paths() && grammar_args.optimization != Optimization::None)
            .then(|| Box::new(grammar_args.clone()));

        // parse lines
        let mut grammar = match parsed.lower() {
            Ok(grammar) => grammar,
            Err((e, report)) => {
                let diag = match e {
                    ParseError::MultipleReduceDefinition(locs) => {
                        let mut labels = Vec::new();
                        for loc in locs {
                            let range = span_manager.get_byterange(&loc.location()).unwrap_or(0..0);
                            let reduce_type = match loc.value() {
                                rusty_lr_core::production::Associativity::Left => "%left",
                                rusty_lr_core::production::Associativity::Right => "%right",
                            };
                            labels.push(
                                Label::primary(file_id, range)
                                    .with_message(format!("was set as {} here", reduce_type)),
                            );
                        }

                        Diagnostic::error()
                            .with_message(format!("Multiple reduce definition"))
                            .with_labels(labels)
                            .with_notes(vec![
                                "Reduce type must be unique, either %left or %right".to_string(),
                            ])
                    }

                    ParseError::InvalidTerminalRange {
                        location,
                        start,
                        end,
                    } => {
                        let range1 = span_manager
                            .get_byterange(&start.0.location())
                            .unwrap_or(0..0);
                        let range2 = span_manager
                            .get_byterange(&end.0.location())
                            .unwrap_or(0..0);

                        Diagnostic::error()
                        .with_message("Invalid terminal range")
                        .with_labels(vec![
                            Label::primary(file_id, span_manager.get_byterange(&location).unwrap_or(0..0)).with_message("Invalid range here"),
                            Label::secondary(file_id, range1).with_message(format!("First terminal symbol (index {})", start.1)),
                            Label::secondary(file_id, range2).with_message(format!("Last terminal symbol (index {})", end.1)),
                        ]).with_notes(vec![
                            "First terminal symbol has to be less than or equal to the last terminal symbol".to_string()
                        ])
                    }

                    ref err @ (ParseError::TableConstruction { location, .. }
                    | ParseError::AllocatorInTokenType(location)
                    | ParseError::NullableSepOperand { location, .. }
                    | ParseError::UnproductiveStart { location, .. }
                    | ParseError::ReductionCycle { location, .. }) => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(err.short_message())
                            .with_labels(vec![Label::primary(file_id, range)])
                    }
                    ParseError::StartNonTerminalNotDefined(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);

                        Diagnostic::error()
                            .with_message("Start non-terminal not defined")
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("This name is given to %start"),
                            ])
                            .with_notes(vec!["Non-terminal name must be defined".to_string()])
                    }

                    ParseError::TerminalNotDefined(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);

                        Diagnostic::error()
                            .with_message("Terminal symbol not defined")
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("This terminal symbol is not defined"),
                            ])
                            .with_notes(vec!["Terminal symbol must be defined".to_string()])
                    }

                    ParseError::UnsupportedLiteralType(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);

                        Diagnostic::error()
                            .with_message("Unsupported literal type")
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("This literal type is not supported"),
                            ])
                            .with_notes(vec![
                                "If %tokentype is `char`, only `char` or `&str` are supported"
                                    .to_string(),
                                "If %tokentype is `u8`, only `u8` or `&[u8]` are supported"
                                    .to_string(),
                            ])
                    }
                    ParseError::InvalidLiteralRange(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);

                        Diagnostic::error()
                            .with_message("Invalid literal range")
                            .with_labels(vec![
                                Label::primary(file_id, range).with_message("Invalid range here"),
                            ])
                            .with_notes(vec![
                                "First terminal symbol has to be less than or equal to the last terminal symbol".to_string()
                            ])
                    }
                    ParseError::TokenInLiteralMode(locs) => {
                        let mut labels = Vec::new();
                        for loc in locs.iter() {
                            let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                            let message = "%token cannot be used in literal mode";
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }
                        Diagnostic::error()
                            .with_message("%token with %tokentype `char` or `u8` is not supported")
                            .with_labels(labels)
                    }
                    ParseError::MultiplePrecedenceOrderDefinition(locs) => {
                        let mut labels = Vec::new();
                        for (i, loc) in locs.iter().enumerate() {
                            let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                            let message = if i == 0 {
                                "First definition"
                            } else {
                                "Other definition"
                            };
                            labels.push(Label::primary(file_id, range).with_message(message));
                        }

                        Diagnostic::error()
                            .with_message("Multiple operator precedence defined")
                            .with_labels(labels)
                            .with_notes(vec!["%prec name must be unique".to_string()])
                    }
                    ParseError::PrecedenceNotDefined(ident) => {
                        let range = span_manager
                            .get_byterange(&ident.location())
                            .unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Precedence is not defined for this token")
                            .with_labels(vec![
                                Label::primary(file_id, range).with_message("token used here")
                            ])
                            .with_notes(vec![
                                "use %left, %right, or %precedence to define precedence"
                                    .to_string(),
                                "refer to https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#operator-precedence".to_string()
                            ])
                    }

                    ParseError::RuleTypeDefinedButActionNotDefined {
                        nonterm,
                        rule,
                        ambiguous_count,
                    } => {
                        // `name` must not be generated rule,
                        // since it is programmically generated, it must have a proper reduce action
                        Diagnostic::error()
                            .with_message(if ambiguous_count.is_some() {
                                e.short_message()
                            } else {
                                "Reduce action not defined".to_string()
                            })
                            .with_labels(vec![
                                Label::secondary(
                                    file_id,
                                    span_manager.get_byterange(&nonterm).unwrap_or(0..0),
                                )
                                .with_message("This non-terminal has a type definition"),
                                Label::primary(
                                    file_id,
                                    span_manager.get_byterange(&rule).unwrap_or(0..0),
                                )
                                .with_message("This rule line has no reduce action"),
                            ])
                            .with_notes(vec!["".to_string()])
                    }

                    ParseError::OnlyTerminalSet(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Only terminal or terminal set is allowed")
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("This pattern is not terminal"),
                            ])
                            .with_notes(vec!["".to_string()])
                    }
                    ParseError::NonTerminalNotDefined(ident) => {
                        let range = span_manager.get_byterange(&ident).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Non-terminal not defined")
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("This non-terminal is not defined"),
                            ])
                    }
                    ParseError::OnlyUsizeLiteral(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Only usize literal is allowed for %dprec")
                            .with_labels(vec![Label::primary(file_id, range)])
                    }

                    ParseError::BisonVariableZero(loc) => {
                        let range = span_manager.get_byterange(&loc).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Bison variable $0 is not supported")
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("This variable reference is invalid"),
                            ])
                            .with_notes(vec!["Bison variable $0 is not supported".to_string()])
                    }

                    ParseError::BisonVariableOutOfRange {
                        location,
                        name,
                        max,
                    } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Bison variable is out of range")
                            .with_labels(vec![Label::primary(file_id, range).with_message(
                                format!("references index out of range (max index: {})", max),
                            )])
                            .with_notes(vec![format!(
                                "Bison variable {} is out of range (max index: {})",
                                name, max
                            )])
                    }

                    ParseError::TypeInferenceFailed(location) => {
                        if let Some(report) = report {
                            self.rendered_to_codespan(&report, file_id, &span_manager)
                        } else {
                            let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                            Diagnostic::error()
                                .with_message(e.short_message())
                                .with_labels(vec![Label::primary(file_id, range)])
                        }
                    }

                    ParseError::CircularDependency { location, path } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(format!(
                                "circular dependency detected: {}",
                                path.join(" -> ")
                            ))
                            .with_labels(vec![Label::primary(file_id, range)
                                .with_message("circular reference starts here")])
                            .with_notes(vec![
                                "refer to https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#substitution-errors".to_string(),
                            ])
                    }

                    ParseError::InvalidMerge { location, message } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(message)
                            .with_labels(vec![Label::primary(file_id, range)])
                            .with_notes(vec![
                                "See https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#merge"
                                    .to_string(),
                            ])
                    }
                    ParseError::InvalidAllowDiagnostic { location, name } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(format!("unknown diagnostic name: `{}`", name))
                            .with_labels(vec![
                                Label::primary(file_id, range)
                                    .with_message("unknown diagnostic name"),
                            ])
                            .with_notes(vec![format!(
                                "valid diagnostic names: {}",
                                rusty_lr_parser::error::ALLOW_DIAGNOSTICS.join(", ")
                            )])
                    }

                    ParseError::MaxSubstitutionDepthExceeded {
                        location,
                        max_depth,
                    } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(format!(
                                "maximum variable substitution depth ({}) exceeded",
                                max_depth
                            ))
                            .with_labels(vec![Label::primary(file_id, range)
                                .with_message("recursion depth limit reached here")])
                            .with_notes(vec![
                                "refer to https://github.com/ehwan/RustyLR/blob/main/SYNTAX.md#substitution-errors".to_string(),
                            ])
                    }
                    ParseError::GlrNullableReduceCycle {
                        location,
                        nullable_rule,
                        state,
                        reason,
                        help,
                    } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Nullable reduce cycle cannot be expanded safely")
                            .with_labels(vec![Label::primary(file_id, range).with_message(
                                "this nullable production participates in a zero-consuming cycle",
                            )])
                            .with_notes(vec![
                                format!(
                                    "reducing `{nullable_rule}` in state {state} returns to the same state without consuming input"
                                ),
                                format!("why RustyLR cannot rewrite it automatically: {reason}"),
                                format!("how to fix it: {help}"),
                            ])
                    }
                };

                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");

                return Err(diag.message);
            }
        };

        if emit {
            let required = self.requires_verification();
            let warning = if self.is_executable {
                grammar.prepare_cli_verification(required)
            } else {
                grammar.prepare_verification(required)
            }
            .map_err(|msg| self.verification_error(msg))?;
            if let Some(warning) = warning {
                if self.is_executable {
                    eprintln!("warning: {warning}");
                } else {
                    self.print_summary(&warning, None);
                }
            }
        }
        // diagnostics for optimization
        grammar.optimize(25);

        grammar.builder = match grammar.create_builder() {
            Ok(builder) => builder,
            Err(err) => {
                let diag = match err {
                    ParseError::GlrNullableReduceCycle {
                        location,
                        nullable_rule,
                        state,
                        reason,
                        help,
                    } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("Nullable reduce cycle cannot be expanded safely")
                            .with_labels(vec![Label::primary(file_id, range).with_message(
                                "this nullable production participates in a zero-consuming cycle",
                            )])
                            .with_notes(vec![
                                format!(
                                    "reducing `{nullable_rule}` in state {state} returns to the same state without consuming input"
                                ),
                                format!("why RustyLR cannot rewrite it automatically: {reason}"),
                                format!("how to fix it: {help}"),
                            ])
                    }
                    err => {
                        let range = err
                            .locations()
                            .first()
                            .and_then(|loc| span_manager.get_byterange(loc))
                            .unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(err.short_message())
                            .with_labels(vec![Label::primary(file_id, range)])
                    }
                };
                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
                return Err(diag.message);
            }
        };
        if self.track_ambiguity {
            grammar.builder.confirmed_ambiguities = Some(Vec::new());
        }
        grammar.build_grammar_with_analysis_state(self.analysis_state);

        let conflict_errors: Vec<Diagnostic<usize>> = grammar
            .render_conflict_errors()
            .iter()
            .map(|rendered| self.rendered_to_codespan(rendered, file_id, &grammar.span_manager))
            .collect();

        // Convert warning and info diagnostics from the grammar level using the unified renderer.
        let warnings: Vec<(Diagnostic<usize>, &rusty_lr_parser::error::Warning)> = grammar
            .warnings
            .iter()
            .map(|warning| {
                let rendered = grammar.render_warning(warning);
                (
                    self.rendered_to_codespan(&rendered, file_id, &grammar.span_manager),
                    warning,
                )
            })
            .collect();

        let build_line = |report: &rusty_lr_parser::grammar::RenderedDiagnostic| {
            use rusty_lr_parser::grammar::DiagnosticLevel;
            let diag = self.rendered_to_codespan(report, file_id, &grammar.span_manager);
            let location = diag
                .labels
                .iter()
                .find(|l| !l.range.is_empty() && l.style == LabelStyle::Primary)
                .and_then(|l| files.location(file_id, l.range.start).ok())
                .map(|loc| format!(":{}:{}", loc.line_number, loc.column_number))
                .unwrap_or_default();
            let level = match report.level {
                DiagnosticLevel::Warning => "warning",
                DiagnosticLevel::Note => "note",
                DiagnosticLevel::Help => "hint",
                DiagnosticLevel::Error => unreachable!(),
            };
            format!(
                "{input_file}{location}: [{level}] {}",
                report.format_build_conflict(" | ")
            )
        };

        if !self.is_executable && self.note_conflicts {
            let per_group = self.cargo_conflict_warnings.is_some();
            let reports = grammar.render_build_conflicts(per_group);
            let hint = format!("rustylr --analyze {input_file:?}");
            for report in &reports {
                let mut line = build_line(report);
                if !per_group {
                    line.push_str(&format!(" | {hint}"));
                }
                self.print_conflict_summary(&line);
            }
            if per_group && !reports.is_empty() {
                self.print_conflict_summary(&format!("Conflict details: {hint}"));
            }
        }

        // Use the same bytes the parser consumed, even if the file has since changed.
        let mut extras = if self.is_executable
            && conflict_errors.is_empty()
            && let Some(notes) = notes
        {
            notes(&grammar, &str)
        } else {
            Default::default()
        };
        for (index, info) in grammar.infos.iter().enumerate() {
            use rusty_lr_parser::error::Info;
            let show = match info {
                Info::ShiftReduceConflictGLR { .. } | Info::ReduceReduceConflictGLR { .. } => {
                    self.is_executable && self.note_conflicts
                }
                Info::RecursiveMerge { .. } => self.note_conflicts,
                Info::ReduceReduceConflictResolved { .. }
                | Info::ShiftReduceConflictResolvedShift { .. }
                | Info::ShiftReduceConflictResolvedReduce { .. } => self.note_conflicts_resolving,
                _ => true,
            };
            if !show || grammar.is_info_allowed(info) || grammar.denies_conflict(info) {
                continue;
            }
            if !self.is_executable && matches!(info, Info::RecursiveMerge { .. }) {
                self.print_conflict_summary(&build_line(&grammar.render_build_info(info)));
                continue;
            }
            let mut rendered = grammar.render_info(info);
            if let Some(notes) = extras.remove(&index) {
                if self.compact_lookahead
                    && !notes.is_empty()
                    && let Some(summary) = grammar.bounded_lookahead_notes(info)
                {
                    rendered.notes = summary;
                    rendered.backtrace_notes.clear();
                }
                rendered.notes.extend(notes);
            }
            let diag = Self::with_extra_note(
                self.rendered_to_codespan(&rendered, file_id, &grammar.span_manager),
                format!("To suppress, add `{}`.", info.suggestion(&grammar)),
            );
            let writer = self.stream();
            let config = codespan_reporting::term::Config::default();
            term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                .expect("Failed to write verbose/verbose stream");
        }

        // print warnings
        for (index, (diag, warning)) in warnings.iter().enumerate() {
            if grammar.is_warning_allowed(warning) {
                continue;
            }
            // Cargo hides normal build script output on successful generation.
            if !self.is_executable
                && !matches!(
                    warning,
                    rusty_lr_parser::error::Warning::NonTermUnreachable { .. }
                        | rusty_lr_parser::error::Warning::NonTermUnproductive { .. }
                        | rusty_lr_parser::error::Warning::UnusedNonTermData { .. }
                        | rusty_lr_parser::error::Warning::UnusedTerminals { .. }
                        | rusty_lr_parser::error::Warning::AmbiguousRepetition { .. }
                )
            {
                let mut line = build_line(&grammar.render_warning(warning));
                if let Some(label) = diag
                    .labels
                    .iter()
                    .find(|l| l.style == LabelStyle::Secondary)
                    && let Ok(loc) = files.location(file_id, label.range.start)
                {
                    line.push_str(&format!(
                        " | {} ({input_file}:{}:{})",
                        label.message, loc.line_number, loc.column_number
                    ));
                }
                self.print_summary(&line, None);
                continue;
            }
            let mut diag = diag.clone();
            if let Some(notes) = extras.remove(&(grammar.infos.len() + index)) {
                diag.notes.extend(notes);
            }
            let diag = Self::with_extra_note(
                diag,
                format!(
                    "to ignore this warning, add `{}` to the grammar",
                    warning.suggestion(&grammar)
                ),
            );
            let writer = self.stream();
            let config = codespan_reporting::term::Config::default();
            term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                .expect("Failed to write to verbose stream");
        }

        // Errors remain visible even when conflict notes are disabled.
        if !conflict_errors.is_empty() {
            for diag in conflict_errors {
                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
            }
            return Err("Grammar building failed".to_string());
        }

        Ok(Analysis {
            user_stream: output_stream,
            grammar,
            reference,
        })
    }

    fn verification_error(&self, message: String) -> String {
        if self.is_executable {
            eprintln!("{message}");
        }
        message
    }

    /// Generate parser code in memory.
    pub fn build_impl(&self) -> Result<output::Output, String> {
        self.build_with_certificate().map(|(output, _)| output)
    }

    /// Generate a parser and return the certificate accepted by the checker.
    /// A missing optional checker produces a warning and `None`.
    pub fn build_with_certificate(&self) -> Result<(output::Output, Option<String>), String> {
        self.build_with_certificate_and_notes(None)
    }

    /// Like [Self::build_with_certificate], allowing extra notes on CLI diagnostics.
    /// These notes do not enter the generated Rust or certificate.
    pub fn build_with_certificate_and_notes(
        &self,
        notes: Option<&mut DiagnosticNotes<'_>>,
    ) -> Result<(output::Output, Option<String>), String> {
        let Analysis {
            user_stream,
            grammar,
            reference,
        } = self.analyze_impl(true, notes)?;
        let expanded_stream = grammar.emit_compiletime();
        // The envelope covers every intermediate transformation. Retain the
        // exact bytes we checked so export and replay need only one process.
        let certificate = if self.requires_paths() || self.action_contract.is_some() {
            let contract = self
                .action_contract
                .as_ref()
                .map(|path| {
                    std::fs::read_to_string(path).map_err(|e| {
                        self.verification_error(format!(
                            "Cannot read action contract {}: {e}",
                            path.display()
                        ))
                    })
                })
                .transpose()?;
            let requirements = rusty_lr_parser::grammar::VerificationRequirements {
                unique: self.require_unique,
                path_equivalence: self.require_path_equivalence,
                action_contract: contract.as_deref(),
            };
            grammar
                .verify_required(reference.map(|args| *args), requirements)
                .map(Some)
        } else {
            grammar.verify_emission()
        }
        .map_err(|err| {
            if let (Some(path), Some(reason)) = (
                &self.action_contract,
                err.strip_prefix("action contract rejected: "),
            ) {
                self.verification_error(format!(
                    "Action contract {} rejected: {reason}",
                    path.display()
                ))
            } else {
                self.verification_error(format!("Generator verification failed: {err}"))
            }
        })?;

        let num_classes = grammar.terminal_classes.len();
        let num_states = grammar.states.len();

        // this comments will be printed to the output file
        // build again here whether it was built before
        // since many informations are removed in the rusty_lr_parser output
        let nonterm_mapper = |nonterm| grammar.nonterm_pretty_name(nonterm);
        let class_mapper = |class| grammar.class_pretty_name_list(class, 5);
        let rules_comments = grammar
            .builder
            .rules
            .iter()
            .enumerate()
            .map(|(rule_id, rule)| {
                format!(
                    "{rule_id}: {}",
                    rule.rule
                        .clone()
                        .map(class_mapper, nonterm_mapper)
                        .to_string()
                        .trim_end()
                )
            })
            .collect::<Vec<_>>()
            .join("\n");
        let debug_comments = format!(
            "{:=^80}\n
# of terminal classes: {num_classes}\n# of states: {num_states}\n
{rules_comments}\n",
            "Grammar"
        );

        println!("# of terminal classes: {num_classes}");
        println!("# of states: {num_states}");

        Ok((
            output::Output {
                user_stream,
                generated_stream: expanded_stream,
                debug_comments,
                grammar,
            },
            certificate,
        ))
    }
}

impl Default for Builder {
    fn default() -> Self {
        Self::new()
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn adding_suppression_note_preserves_existing_notes_once() {
        let diag = Diagnostic::note()
            .with_message("example")
            .with_notes(vec!["existing note".to_string()]);

        let diag = Builder::with_extra_note(diag, "suppression note".to_string());

        assert_eq!(
            diag.notes,
            vec!["existing note".to_string(), "suppression note".to_string()]
        );
    }
}
