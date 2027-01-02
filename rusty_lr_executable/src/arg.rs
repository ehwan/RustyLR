use clap::{Parser, Subcommand};

/// Generate a Rust parser or check a grammar for conflicts.
///
/// Generated parsers try one interpretation at a time and backtrack as needed.
/// Use --analyze to see competing parses without writing Rust code, or run
/// rustylr lsp to get diagnostics in your editor.
#[derive(Parser, Debug)]
#[command(version)]
#[command(about)]
pub struct Args {
    /// Link to the offline Playground. Auto uses terminal output only.
    /// A link caches the full grammar and input on this machine.
    #[arg(long, global = true, value_enum, default_value = "auto")]
    pub playground_links: crate::browser::LinkMode,

    #[command(subcommand)]
    pub command: Option<Command>,

    #[command(flatten)]
    pub generate: GenerateArgs,
}

#[derive(Subcommand, Debug)]
pub enum Command {
    /// Verify parser generation and parse results, or manage the Lean verifier.
    Verify(VerifyArgs),
    /// Step through syntax, inspect branches or compare optimized LR tables.
    #[command(visible_alias = "debug", long_flag = "playground")]
    Playground(Box<PlaygroundArgs>),
    /// Run the RustyLR language server over stdio.
    Lsp(LspArgs),
}

#[derive(clap::Args, Debug)]
#[command(
    args_conflicts_with_subcommands = true,
    disable_help_subcommand = true,
    after_help = "Examples
  rustylr verify parser.json
  rustylr verify path parser.json input.json witness.json
  rustylr verify stack-depth parser.json

Run `rustylr verify help` to list all modes. Use -- FILE for a literal filename."
)]
pub struct VerifyArgs {
    #[command(subcommand)]
    pub command: Option<VerifyCommand>,

    /// A certificate file, a verification mode and its arguments, or stdin if omitted.
    #[arg(value_name = "ARG", allow_hyphen_values = true)]
    pub args: Vec<std::ffi::OsString>,

    // Preserve the verifier's explicit "-- FILE" escape even for mode names.
    #[arg(last = true, hide = true, conflicts_with = "args")]
    pub file: Option<std::ffi::OsString>,
}

#[derive(Subcommand, Debug)]
pub enum VerifyCommand {
    /// Download and install the matching verifier, replacing the user installation.
    Install,
    /// Show the user installation and the verifier selected by this CLI.
    Status,
    /// Remove only the verifier installed by this command.
    Uninstall,
}

#[derive(clap::Args, Debug)]
pub struct PlaygroundArgs {
    /// Grammar file to inspect, or a bundled ID with --sample.
    #[arg(required_unless_present = "samples")]
    pub grammar: Option<String>,

    /// Text for char or u8 grammars, or space-separated %token names.
    #[arg(required_unless_present_any = ["diagram", "state", "analyze", "optimization", "samples", "sample", "inspect_certificate", "profile"])]
    pub input: Option<String>,

    /// List bundled grammar IDs and example inputs.
    #[arg(long, conflicts_with_all = ["sample", "grammar", "input", "start", "analyze", "diagram", "state", "optimization", "replay"])]
    pub samples: bool,

    /// Read the positional grammar as a bundled sample ID. Input overrides its example.
    #[arg(long, requires = "grammar")]
    pub sample: bool,

    /// Replay this input side by side on none and the selected LR table.
    #[arg(long, value_name = "LEVEL", value_parser = ["balanced", "speed", "size"], conflicts_with_all = ["analyze", "diagram", "state", "optimization"])]
    pub replay: Option<String>,

    /// Explore syntax paths (default), follow feed or parse_all, or stop at the first result.
    #[arg(long, value_enum, requires = "replay")]
    pub mode: Option<crate::playground::replay::Mode>,

    /// Compare DFS priorities. Omit input to find shift/reduce examples from a grammar file.
    #[arg(long, conflicts_with_all = ["samples", "replay", "analyze", "diagram", "state", "optimization", "inspect_certificate"])]
    pub profile: bool,

    /// Search for shift-only, reduce-only and shared examples without input.
    #[arg(long, requires = "profile", conflicts_with_all = ["input", "cases", "weights"])]
    pub find_examples: bool,

    /// Add a profile input. Repeat for up to 15 additional inputs.
    #[arg(long = "case", value_name = "INPUT", requires = "profile")]
    pub cases: Vec<String>,

    /// Set one explicit count per profile input, including the positional one.
    #[arg(
        long,
        value_delimiter = ',',
        value_name = "N,...",
        requires = "profile"
    )]
    pub weights: Option<Vec<u32>>,

    /// Rebuild a grammar copy with the first list hint or a named pattern and replay every input.
    #[arg(long, requires="profile", value_name="PATTERN", num_args=0..=1, require_equals=true, default_missing_value="")]
    pub preview: Option<String>,

    /// Change only occurrence N of the previewed pattern, numbered from 1 in source order.
    #[arg(long, requires = "preview", value_name = "N")]
    pub occurrence: Option<usize>,

    /// Show every visit, tree preview and failure in the profile.
    #[arg(long, requires = "profile", conflicts_with = "json")]
    pub details: bool,

    /// Ask which successful reading to try first at ambiguous forks.
    #[arg(long, requires = "profile", conflicts_with = "json")]
    pub ask: bool,

    /// Compare a local generator v4 certificate with the current grammar.
    #[arg(long, value_name = "FILE", conflicts_with_all = ["analyze", "diagram", "state", "samples", "replay", "input", "start"])]
    pub inspect_certificate: Option<std::path::PathBuf>,

    /// Print the structured result instead of opening the interactive prompt.
    #[arg(long)]
    pub json: bool,

    /// Report LR states, warnings and conflict diagnostics without input.
    #[arg(long, conflicts_with_all = ["diagram", "state", "input", "start"])]
    pub analyze: bool,

    /// Inspect the grammar's written alternatives without constructing LR states.
    #[arg(long, conflicts_with_all = ["state", "input", "start"])]
    pub diagram: bool,

    /// Focus on one nonterminal in the text and browser diagram.
    #[arg(long, requires = "diagram", conflicts_with = "json")]
    pub rule: Option<String>,

    /// Compare final LR tables against none, or choose the table for --state.
    #[arg(long, value_name = "LEVEL", value_parser = ["balanced", "speed", "size"], conflicts_with_all = ["analyze", "diagram", "input", "start"])]
    pub optimization: Option<String>,

    /// Inspect an LR state without input. Defaults to the unoptimized table.
    #[arg(long, conflicts_with_all = ["input", "start"])]
    pub state: Option<usize>,

    /// Select a %start symbol. Required when the grammar declares several.
    #[arg(long, requires = "grammar")]
    pub start: Option<String>,
}

#[derive(clap::Args, Debug)]
pub struct LspArgs {
    /// Run the language server over stdio.
    #[arg(long, default_value = "false")]
    pub stdio: bool,

    /// Show FIRST, FOLLOW and nullability in nonterminal hovers.
    #[arg(long)]
    pub grammar_sets: bool,
}

#[derive(clap::Args, Debug)]
pub struct GenerateArgs {
    /// Grammar file to read
    pub input_file: Option<String>,

    /// Rust module to write or check
    #[arg(default_value = "out.tab.rs")]
    pub output_file: String,

    /// Report grammar diagnostics without generating or writing parser code.
    #[arg(long)]
    pub analyze: bool,

    /// Compare the generated bytes with the existing output without writing it.
    /// Exit with code 1 if the output differs, is missing or cannot be read.
    #[arg(long, requires = "input_file", conflicts_with = "analyze")]
    pub check: bool,

    /// Fail if rustylr-verify is missing. By default generation continues with a warning.
    ///
    /// Run `rustylr verify install` or keep the matching verifier beside rustylr.
    /// Set RUSTYLR_VERIFY to an absolute path to override discovery.
    #[arg(long, requires = "input_file", conflicts_with_all = ["analyze", "conflict_baseline"])]
    pub require_verification: bool,

    /// Require a static proof of at most one accepting LR path per input and start.
    /// Optimized builds must also prove preservation from the unoptimized table.
    #[arg(long, requires = "input_file", conflicts_with_all = ["analyze", "conflict_baseline"])]
    pub require_unique: bool,

    /// Prove equal syntax path counts and ordered builder choices against
    /// optimization level none, for every start and input. Allows ambiguity.
    #[arg(long, requires = "input_file", conflicts_with_all = ["analyze", "conflict_baseline"])]
    pub require_path_equivalence: bool,

    /// Verify the sorts and rejection policy of a complete pure action
    /// contract, including merge operators, over all original derivations.
    /// Does not check whether Rust callbacks implement the contract.
    #[arg(long, value_name = "FILE", requires = "input_file",
          conflicts_with_all = ["analyze", "conflict_baseline"])]
    pub require_action_contract: Option<std::path::PathBuf>,

    /// Verify and write a versioned Lean certificate alongside the generated Rust.
    #[arg(long, value_name = "FILE", requires = "input_file",
          conflicts_with_all = ["check", "verify_certificate", "locate", "analyze", "conflict_baseline"])]
    pub emit_certificate: Option<std::path::PathBuf>,

    /// Check the certificate and the generated file against a fresh build. Writes neither file.
    #[arg(long, value_name = "FILE", requires = "input_file",
          conflicts_with_all = ["analyze", "conflict_baseline"])]
    pub verify_certificate: Option<std::path::PathBuf>,

    /// Look up a generated Rust token in the grammar. Check the output without writing it.
    #[arg(long, value_name = "LINE:COLUMN", value_parser = crate::locate::position,
        requires = "input_file", conflicts_with_all = ["analyze", "conflict_baseline"])]
    pub locate: Option<proc_macro2::LineColumn>,

    /// Save unresolved conflicts as a JSON baseline without generating a parser.
    #[arg(long, value_name = "FILE", group = "conflict_baseline", requires = "input_file", conflicts_with_all = ["check", "output_file"])]
    pub save_conflicts: Option<std::path::PathBuf>,

    /// Compare against a saved baseline without generating a parser. New conflicts fail the check.
    #[arg(long, value_name = "FILE", group = "conflict_baseline", requires = "input_file", conflicts_with_all = ["check", "output_file"])]
    pub check_conflicts: Option<std::path::PathBuf>,

    /// With --save-conflicts or --check-conflicts, also track newly confirmed ambiguities in existing conflicts.
    #[arg(long, requires = "conflict_baseline")]
    pub track_ambiguity: bool,

    /// Skip formatting the generated Rust
    #[arg(long, default_value = "false")]
    pub no_format: bool,

    /// Hide conflict reports and recursive merge cost notes. Deny policies still apply.
    #[arg(short = 'c', long, default_value = "false")]
    pub no_conflict: bool,

    /// Hide reports about resolved conflicts.
    #[arg(short = 'r', long, default_value = "false")]
    pub no_conflict_resolve: bool,

    /// Override the grammar optimization level (none, balanced, speed, size).
    #[arg(long)]
    pub optimize: Option<rusty_lr_parser::Optimization>,

    /// Explain table layout and repetition optimizations. Combine with --analyze to skip generation.
    #[arg(long, requires = "input_file", conflicts_with = "no_optimization")]
    pub explain_optimization: bool,

    /// Hide optimization reports.
    #[arg(short = 'o', long, default_value = "false")]
    pub no_optimization: bool,

    /// Omit production backtraces from conflict reports.
    #[arg(short = 'b', long, default_value = "false")]
    pub no_backtrace: bool,

    /// Summarize fully bounded lookahead groups when local Playground links are available.
    #[arg(long, requires = "input_file")]
    pub compact_lookahead: bool,

    /// Set generated parser table layout representation (auto: optimal choice based on table size, dense: O(1) array, sparse: binary search)
    #[arg(long, value_enum, default_value_t = TableLayoutArg::Auto)]
    pub layout: TableLayoutArg,

    /// Set dense limit in bytes for auto-layout detection
    #[arg(long, default_value_t = 32768)]
    pub dense_limit: usize,

    /// Print a final parser state after compression. A missing state exits with code 1 without writing a file.
    #[arg(long)]
    pub state: Option<usize>,

    /// Print a state numbered as in conflict reports, before compression. A missing state exits with code 1 without writing a file.
    #[arg(long, conflicts_with = "state")]
    pub analysis_state: Option<usize>,
}

#[derive(clap::ValueEnum, Clone, Copy, Debug, PartialEq, Eq)]
pub enum TableLayoutArg {
    Auto,
    Dense,
    Sparse,
}

impl From<TableLayoutArg> for rusty_lr_buildscript::TableLayout {
    fn from(arg: TableLayoutArg) -> Self {
        match arg {
            TableLayoutArg::Auto => rusty_lr_buildscript::TableLayout::Auto,
            TableLayoutArg::Dense => rusty_lr_buildscript::TableLayout::Dense,
            TableLayoutArg::Sparse => rusty_lr_buildscript::TableLayout::Sparse,
        }
    }
}
