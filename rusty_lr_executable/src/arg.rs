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
    #[command(subcommand)]
    pub command: Option<Command>,

    #[command(flatten)]
    pub generate: GenerateArgs,
}

#[derive(Subcommand, Debug)]
pub enum Command {
    /// Run the RustyLR language server over stdio.
    Lsp(LspArgs),
}

#[derive(clap::Args, Debug)]
pub struct LspArgs {
    /// Run the language server over stdio.
    #[arg(long, default_value = "false")]
    pub stdio: bool,
}

#[derive(clap::Args, Debug)]
pub struct GenerateArgs {
    /// Grammar file to read
    pub input_file: Option<String>,

    /// Rust module to write
    #[arg(default_value = "out.tab.rs")]
    pub output_file: String,

    /// Report grammar diagnostics without generating or writing parser code.
    #[arg(long)]
    pub analyze: bool,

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

    /// Hide optimization reports.
    #[arg(short = 'o', long, default_value = "false")]
    pub no_optimization: bool,

    /// Omit production backtraces from conflict reports.
    #[arg(short = 'b', long, default_value = "false")]
    pub no_backtrace: bool,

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
