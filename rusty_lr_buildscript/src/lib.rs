//! Build script for rusty_lr
//!
//! This crate is private and not intended to be used directly.
//! Please use the [`rusty_lr`](https://crates.io/crates/rusty_lr) crate instead.
//!
//! ```ignore
//! fn main() {
//!     println!("cargo::rerun-if-changed=src/parser/parser.rustylr");
//!
//!     let output_dir = std::env::var("OUT_DIR").unwrap();
//!     let output = format!("{}/parser.rs", output_dir);
//!     Builder::new()
//!        .file("src/parser/parser.rustylr")
//!        .build(&output);
//! }
//!

pub mod output;
pub use rusty_lr_parser::TableLayout;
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

/// Main entry for the build script
pub struct Builder {
    /// input_file to read
    input_file: Option<String>,

    /// Print note information about any shift/reduce, reduce/reduce conflicts.
    /// If the target is deterministic parser, conflict will be treated as an error,
    /// so this option will be ignored.
    /// This option is only for non-deterministic GLR parser.
    note_conflicts: bool,
    cargo_conflict_warnings: bool,

    /// Print debug information about conflicts resolving process by any `%left`, `%right`, or `%precedence` directive.
    note_conflicts_resolving: bool,

    /// Print debug information about optimization process.
    note_optimization: bool,

    /// Print to stderr.
    stderr: bool,

    /// Print backtrace of production rules when conflicts occurred. ruleset could be messed up
    note_backtrace: bool,

    /// if true, an executable called this function
    pub is_executable: bool,

    /// if Some, override the settings with these values
    glr: Option<bool>,
    layout: Option<rusty_lr_parser::TableLayout>,
    dense_limit: Option<usize>,
}

impl Builder {
    pub fn new() -> Self {
        Self {
            input_file: None,
            note_conflicts: true,
            cargo_conflict_warnings: false,
            note_conflicts_resolving: true,
            stderr: false,
            note_optimization: true,
            note_backtrace: true,
            is_executable: false,

            glr: None,
            layout: None,
            dense_limit: None,
        }
    }

    /// override the settings
    pub fn glr(&mut self, glr: bool) -> &mut Self {
        self.glr = Some(glr);
        self
    }
    /// override the settings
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

    /// Print note information about any shift/reduce, reduce/reduce conflicts.
    /// If the target is deterministic parser, conflict will be treated as an error,
    /// so this option will be ignored.
    /// This option is only for non-deterministic GLR parser.
    pub fn note_conflicts(&mut self, val: bool) -> &mut Self {
        self.note_conflicts = val;
        self
    }

    /// Forward one summary per GLR conflict group and one analysis hint per file to Cargo.
    /// Disabled by default. Respects `note_conflicts` and grammar suppressions.
    pub fn cargo_conflict_warnings(&mut self, enabled: bool) -> &mut Self {
        self.cargo_conflict_warnings = enabled;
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

    fn stream(&self) -> StandardStream {
        if self.stderr {
            StandardStream::stderr(ColorChoice::Auto)
        } else {
            StandardStream::stdout(ColorChoice::Auto)
        }
    }

    fn print_build_summary(&self, message: &str) {
        // Do not allow a newline in a path or grammar to start a Cargo instruction.
        let line = message.replace(['\r', '\n'], " ");
        if self.cargo_conflict_warnings {
            println!("cargo:warning={line}");
        } else if self.stderr {
            eprintln!("help: {line}");
        } else {
            println!("help: {line}");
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
        grammar: &rusty_lr_parser::grammar::Grammar,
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
                let range = grammar
                    .span_manager
                    .get_byterange(&lbl.location)
                    .unwrap_or(0..0);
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
        self.analyze_impl().map(|(_, grammar)| grammar)
    }

    fn analyze_impl(&self) -> Result<(TokenStream, rusty_lr_parser::grammar::Grammar), String> {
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

        let mut grammar_args = match rusty_lr_parser::grammar::Grammar::parse_args(macro_stream) {
            Ok(grammar_args) => grammar_args,
            Err((e, sm)) => {
                let diag = match e {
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

        match rusty_lr_parser::grammar::Grammar::arg_check_error(&grammar_args) {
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
                    ArgError::MultipleUserDataDefinition(locs) => {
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
                            .with_message("Multiple %userdata definition")
                            .with_labels(labels)
                            .with_notes(vec![
                                "Only one %userdata definition is allowed".to_string(),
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

        if let Some(glr) = self.glr {
            grammar_args.glr = glr;
        }
        if let Some(layout) = self.layout {
            grammar_args.layout = layout;
        }
        if let Some(limit) = self.dense_limit {
            grammar_args.dense_limit = limit;
        }

        let span_manager = grammar_args.span_manager.clone();

        // parse lines
        let mut grammar = match rusty_lr_parser::grammar::Grammar::from_grammar_args(grammar_args) {
            Ok(grammar) => grammar,
            Err(e) => {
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

                    err @ (ParseError::TableConstruction { location, .. }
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

                    ParseError::RuleTypeDefinedButActionNotDefined { nonterm, rule } => {
                        // `name` must not be generated rule,
                        // since it is programmically generated, it must have a proper reduce action
                        Diagnostic::error()
                            .with_message("Reduce action not defined")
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
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message("type inference failed: circular dependency or no identity action found")
                            .with_labels(vec![Label::primary(file_id, range)
                                .with_message("failed to infer type for this placeholder")])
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

                    ParseError::InvalidAllowDiagnostic { location, name } => {
                        let range = span_manager.get_byterange(&location).unwrap_or(0..0);
                        Diagnostic::error()
                            .with_message(format!("unknown diagnostic name: `{}`", name))
                            .with_labels(vec![Label::primary(file_id, range)
                                .with_message("unknown diagnostic name")])
                            .with_notes(vec![
                                "valid diagnostic names: nonterm_unreachable, unused_nonterm_data, nonterm_unproductive, unused_terminals, lazy_quantifier_without_glr, terminals_merged, redundant_rule_removed, unit_production_eliminated, glr_optional_expanded, reduce_reduce_conflict_resolved, shift_reduce_conflict_resolved, shift_reduce_conflict_glr, reduce_reduce_conflict_glr".to_string(),
                            ])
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
                            .with_message("GLR nullable reduce cycle cannot be expanded safely")
                            .with_labels(vec![Label::primary(file_id, range).with_message(
                                "this nullable production participates in a zero-consuming GLR cycle",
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
                            .with_message("GLR nullable reduce cycle cannot be expanded safely")
                            .with_labels(vec![Label::primary(file_id, range).with_message(
                                "this nullable production participates in a zero-consuming GLR cycle",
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
        let diags_collector = grammar.build_grammar();

        // Construct conflict errors for non-GLR mode using the unified consumer-friendly renderer.
        let conflict_errors: Vec<Diagnostic<usize>> = if !grammar.glr {
            grammar
                .render_conflict_errors(&diags_collector)
                .iter()
                .map(|rendered| self.rendered_to_codespan(rendered, file_id, &grammar))
                .collect()
        } else {
            Vec::new()
        };

        // Convert warning and info diagnostics from the grammar level using the unified renderer.
        let warnings: Vec<(Diagnostic<usize>, &rusty_lr_parser::error::Warning)> = grammar
            .warnings
            .iter()
            .map(|warning| {
                let rendered = grammar.render_warning(warning);
                (
                    self.rendered_to_codespan(&rendered, file_id, &grammar),
                    warning,
                )
            })
            .collect();

        let infos: Vec<(Diagnostic<usize>, &rusty_lr_parser::error::Info)> = grammar
            .infos
            .iter()
            .map(|info| {
                let rendered = if self.is_executable {
                    grammar.render_info(info)
                } else {
                    grammar.render_build_info(info)
                };
                (
                    self.rendered_to_codespan(&rendered, file_id, &grammar),
                    info,
                )
            })
            .collect();

        // Print resolved conflict notes and unresolved GLR conflict help notes based on user flags.
        // We match on the new generalized `Info` enum variants to decide whether to print them.
        if self.note_conflicts_resolving || self.note_conflicts {
            let mut summarized = false;
            for (diag, info_variant) in &infos {
                if grammar.is_info_allowed(info_variant) {
                    continue;
                }
                let should_print = match info_variant {
                    rusty_lr_parser::error::Info::ShiftReduceConflictGLR { .. }
                    | rusty_lr_parser::error::Info::ReduceReduceConflictGLR { .. } => {
                        self.note_conflicts
                    }

                    rusty_lr_parser::error::Info::ReduceReduceConflictResolved { .. }
                    | rusty_lr_parser::error::Info::ShiftReduceConflictResolvedShift { .. }
                    | rusty_lr_parser::error::Info::ShiftReduceConflictResolvedReduce { .. } => {
                        self.note_conflicts_resolving
                    }

                    _ => true, // Optimization notes are printed unconditionally
                };
                if should_print {
                    if !self.is_executable && info_variant.is_glr_conflict() {
                        let location = diag
                            .labels
                            .iter()
                            .find(|l| !l.range.is_empty() && l.style == LabelStyle::Primary)
                            .and_then(|l| files.location(file_id, l.range.start).ok())
                            .map(|loc| format!(":{}:{}", loc.line_number, loc.column_number))
                            .unwrap_or_default();
                        self.print_build_summary(&format!(
                            "{input_file}{location}: {}",
                            diag.message
                        ));
                        summarized = true;
                        continue;
                    }
                    let diag = Self::with_extra_note(
                        diag.clone(),
                        format!("To suppress, add `{}`.", info_variant.suggestion(&grammar)),
                    );
                    let writer = self.stream();
                    let config = codespan_reporting::term::Config::default();
                    term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                        .expect("Failed to write verbose/verbose stream");
                }
            }
            if summarized {
                self.print_build_summary(&format!(
                    "Conflict details: rustylr --analyze {input_file:?}"
                ));
            }
        } else {
            // Print only optimization notes unconditionally if conflict flags are disabled.
            for (diag, info_variant) in &infos {
                if grammar.is_info_allowed(info_variant) {
                    continue;
                }
                let should_print = match info_variant {
                    rusty_lr_parser::error::Info::TerminalsMerged { .. }
                    | rusty_lr_parser::error::Info::RedundantRuleRemoved { .. }
                    | rusty_lr_parser::error::Info::UnitProductionEliminated { .. }
                    | rusty_lr_parser::error::Info::GlrOptionalExpanded { .. } => true,
                    _ => false,
                };
                if should_print {
                    let diag = Self::with_extra_note(
                        diag.clone(),
                        format!("To suppress, add `{}`.", info_variant.suggestion(&grammar)),
                    );
                    let writer = self.stream();
                    let config = codespan_reporting::term::Config::default();
                    term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                        .expect("Failed to write verbose/verbose stream");
                }
            }
        }

        // print warnings
        for (diag, warning) in &warnings {
            if grammar.is_warning_allowed(warning) {
                continue;
            }
            let diag = Self::with_extra_note(
                diag.clone(),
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

        // print conflict errors if not GLR
        if !grammar.glr {
            let has_errors = !conflict_errors.is_empty();
            for diag in conflict_errors {
                let writer = self.stream();
                let config = codespan_reporting::term::Config::default();
                term::emit_to_write_style(&mut writer.lock(), &config, &files, &diag)
                    .expect("Failed to write to stderr");
            }
            if has_errors {
                return Err("Grammar building failed".to_string());
            }
        }

        Ok((output_stream, grammar))
    }

    /// Generate parser code in memory.
    pub fn build_impl(&self) -> Result<output::Output, String> {
        let (output_stream, grammar) = self.analyze_impl()?;
        let expanded_stream = grammar.emit_compiletime();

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
                    rule.rule.clone().map(class_mapper, nonterm_mapper)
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

        Ok(output::Output {
            user_stream: output_stream,
            generated_stream: expanded_stream,
            debug_comments,
            grammar,
        })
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
