//! Benchmark harness, CLI argument parsing, un-timed verification / peak-stack pass,
//! and zero-instrumentation hot-loop measurement.

use std::hint::black_box;
use std::path::PathBuf;
use std::time::Instant;

use rusty_lr::parser::Parser as ParserTrait;
use rusty_lr::parser::table::ParserTables;

use crate::inputs;
use crate::parsers::{
    ambiguous_glr, ast_lang, c_ambig_glr, calc_range_loc, calc_u8, deep_reduce_chain,
    error_recovery, json, large_dsl_sparse, repetition_stress, token_lang,
};
use crate::storage::{BenchRecord, format_compare_table, format_results_table, load_tsv, save_tsv};
use crate::tokens::{
    AstToken, CAmbigToken, CAmbigUserData, ChainToken, DslToken, ErrToken, GlrToken, LangToken,
    RepToken,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BenchMode {
    Dfs,
    Bfs,
}

impl BenchMode {
    pub fn as_str(self) -> &'static str {
        match self {
            BenchMode::Dfs => "glr-dfs",
            BenchMode::Bfs => "glr-bfs",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModeFilter {
    All,
    Dfs,
    Bfs,
}

impl ModeFilter {
    pub fn matches(self, mode: BenchMode) -> bool {
        match self {
            ModeFilter::All => true,
            ModeFilter::Dfs => mode == BenchMode::Dfs,
            ModeFilter::Bfs => mode == BenchMode::Bfs,
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CliConfig {
    pub iters: usize,
    pub warmup: usize,
    pub filter: Option<String>,
    pub mode: ModeFilter,
    pub save: Option<PathBuf>,
    pub compare: Option<PathBuf>,
    pub list: bool,
    pub help: bool,
}

impl Default for CliConfig {
    fn default() -> Self {
        Self {
            iters: 30,
            warmup: 5,
            filter: None,
            mode: ModeFilter::All,
            save: None,
            compare: None,
            list: false,
            help: false,
        }
    }
}

pub fn usage_text() -> &'static str {
    concat!(
        "Usage: rusty_lr_bench [OPTIONS]\n\n",
        "Options:\n",
        "  --iters <N>         Number of measured iterations per case (default: 30)\n",
        "  --warmup <W>        Number of warmup iterations per case (default: 5)\n",
        "  --quick             Quick run preset (--iters 5 --warmup 1)\n",
        "  --filter <SUBSTR>   Filter cases by substring match on `<grammar>/<input>/<mode>`\n",
        "  --mode <MODE>       Filter parser mode: all | dfs | bfs (default: all)\n",
        "  --save <PATH>       Save results as self-contained TSV to PATH\n",
        "  --compare <PATH>    Compare current results against baseline TSV at PATH\n",
        "  --list              List all benchmark cases and exit\n",
        "  -h, --help          Print this help message\n",
    )
}

pub fn parse_args<I, S>(args: I) -> Result<CliConfig, String>
where
    I: IntoIterator<Item = S>,
    S: AsRef<str>,
{
    let mut cfg = CliConfig::default();
    let mut iter = args.into_iter();
    while let Some(raw) = iter.next() {
        let arg = raw.as_ref();
        match arg {
            "-h" | "--help" => {
                cfg.help = true;
            }
            "--list" => {
                cfg.list = true;
            }
            "--quick" => {
                cfg.iters = 5;
                cfg.warmup = 1;
            }
            "--iters" => {
                let val = iter
                    .next()
                    .ok_or_else(|| "Missing value for --iters".to_string())?;
                let parsed = val
                    .as_ref()
                    .parse::<usize>()
                    .map_err(|e| format!("Invalid --iters `{}`: {e}", val.as_ref()))?;
                if parsed == 0 {
                    return Err("--iters must be >= 1".to_string());
                }
                cfg.iters = parsed;
            }
            "--warmup" => {
                let val = iter
                    .next()
                    .ok_or_else(|| "Missing value for --warmup".to_string())?;
                cfg.warmup = val
                    .as_ref()
                    .parse::<usize>()
                    .map_err(|e| format!("Invalid --warmup `{}`: {e}", val.as_ref()))?;
            }
            "--filter" => {
                let val = iter
                    .next()
                    .ok_or_else(|| "Missing value for --filter".to_string())?;
                cfg.filter = Some(val.as_ref().to_string());
            }
            "--mode" => {
                let val = iter
                    .next()
                    .ok_or_else(|| "Missing value for --mode".to_string())?;
                cfg.mode = match val.as_ref().to_ascii_lowercase().as_str() {
                    "all" => ModeFilter::All,
                    "dfs" | "glr-dfs" => ModeFilter::Dfs,
                    "bfs" | "glr-bfs" => ModeFilter::Bfs,
                    other => {
                        return Err(format!(
                            "Invalid --mode `{other}`: expected all, dfs, or bfs"
                        ));
                    }
                };
            }
            "--save" => {
                let val = iter
                    .next()
                    .ok_or_else(|| "Missing value for --save".to_string())?;
                cfg.save = Some(PathBuf::from(val.as_ref()));
            }
            "--compare" => {
                let val = iter
                    .next()
                    .ok_or_else(|| "Missing value for --compare".to_string())?;
                cfg.compare = Some(PathBuf::from(val.as_ref()));
            }
            other => {
                return Err(format!("Unknown argument `{other}`\n\n{}", usage_text()));
            }
        }
    }
    Ok(cfg)
}

#[derive(Debug, Clone, Copy)]
struct TimingStats {
    median_us: f64,
    mean_us: f64,
    p95_us: f64,
    min_us: f64,
    throughput_mtok_s: f64,
}

fn compute_stats(samples_ns: &[u64], tokens: usize) -> TimingStats {
    assert!(!samples_ns.is_empty());
    let mut sorted_us: Vec<f64> = samples_ns.iter().map(|&ns| ns as f64 / 1_000.0).collect();
    sorted_us.sort_by(|a, b| a.total_cmp(b));

    let n = sorted_us.len();
    let min_us = sorted_us[0];
    let median_us = if n % 2 == 1 {
        sorted_us[n / 2]
    } else {
        0.5 * (sorted_us[n / 2 - 1] + sorted_us[n / 2])
    };
    let mean_us = sorted_us.iter().sum::<f64>() / n as f64;

    // Linear interpolation for p95 so small iteration counts (--quick) remain smooth.
    let rank = 0.95 * (n - 1) as f64;
    let lo = rank.floor() as usize;
    let hi = rank.ceil() as usize;
    let frac = rank - lo as f64;
    let p95_us = sorted_us[lo] + frac * (sorted_us[hi] - sorted_us[lo]);

    let throughput_mtok_s = if median_us > 0.0 {
        tokens as f64 / median_us
    } else {
        0.0
    };

    TimingStats {
        median_us,
        mean_us,
        p95_us,
        min_us,
        throughput_mtok_s,
    }
}

fn measure_loop<T, R, F>(input: &[T], warmup: usize, iters: usize, mut run_once: F) -> TimingStats
where
    F: FnMut(&[T]) -> R,
{
    for _ in 0..warmup {
        let res = run_once(black_box(input));
        black_box(res);
    }

    let mut samples_ns = Vec::with_capacity(iters);
    for _ in 0..iters {
        let start = Instant::now();
        let res = run_once(black_box(input));
        black_box(res);
        samples_ns.push(start.elapsed().as_nanos() as u64);
    }

    compute_stats(&samples_ns, input.len())
}

/// Measurement loop for non-Copy token streams: clones the input outside the timed region so
/// timings reflect pure owned-token parsing rather than input vector preparation.
fn measure_loop_owned<T: Clone, R, F>(
    input: &[T],
    warmup: usize,
    iters: usize,
    mut run_once: F,
) -> TimingStats
where
    F: FnMut(Vec<T>) -> R,
{
    for _ in 0..warmup {
        let owned = input.to_vec();
        let res = run_once(black_box(owned));
        black_box(res);
    }

    let mut samples_ns = Vec::with_capacity(iters);
    for _ in 0..iters {
        let owned = input.to_vec();
        let start = Instant::now();
        let res = run_once(black_box(owned));
        black_box(res);
        samples_ns.push(start.elapsed().as_nanos() as u64);
    }

    compute_stats(&samples_ns, input.len())
}

fn should_run(cfg: &CliConfig, grammar: &str, input: &str, mode: BenchMode) -> bool {
    if !cfg.mode.matches(mode) {
        return false;
    }
    if let Some(ref substr) = cfg.filter {
        let id = format!("{grammar}/{input}/{}", mode.as_str());
        if !id
            .to_ascii_lowercase()
            .contains(&substr.to_ascii_lowercase())
        {
            return false;
        }
    }
    true
}

fn table_meta<P: ParserTrait>() -> (usize, usize) {
    let tables = P::get_tables();
    (tables.state_count(), tables.rule_count())
}

// ============================================================================
// Hot-path parse kernels (zero instrumentation overhead)
// ============================================================================

#[inline(never)]
fn parse_json_dfs(input: &[u8]) -> u64 {
    let mut ctx = json::JsonDfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_json_bfs(input: &[u8]) -> u64 {
    let mut ctx = json::JsonBfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_json(input: &[u8]) -> (u64, usize) {
    let mut first = json::JsonContext::with_default_userdata();
    for &b in input {
        first.feed(b).unwrap();
    }
    let mut dfs = json::JsonContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &b in input {
        dfs.feed(b).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = json::JsonBfsContext::with_default_userdata();
    for &b in input {
        bfs.feed(b).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "json dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_calc_dfs(input: &[u8]) -> i64 {
    let mut ctx = calc_u8::ExprDfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_calc_bfs(input: &[u8]) -> i64 {
    let mut ctx = calc_u8::ExprBfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_calc(input: &[u8]) -> (i64, usize) {
    let mut first = calc_u8::ExprContext::with_default_userdata();
    for &b in input {
        first.feed(b).unwrap();
    }
    let mut dfs = calc_u8::ExprContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &b in input {
        dfs.feed(b).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = calc_u8::ExprBfsContext::with_default_userdata();
    for &b in input {
        bfs.feed(b).unwrap();
    }
    let bfs_vals: Vec<i64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "calc_u8 dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_token_lang_dfs(input: &[LangToken]) -> u64 {
    let mut ctx = token_lang::ProgramDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_token_lang_bfs(input: &[LangToken]) -> u64 {
    let mut ctx = token_lang::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_token_lang(input: &[LangToken]) -> (u64, usize) {
    let mut first = token_lang::ProgramContext::with_default_userdata();
    for &tok in input {
        first.feed(tok).unwrap();
    }
    let mut dfs = token_lang::ProgramContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &tok in input {
        dfs.feed(tok).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = token_lang::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "token_lang dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_rep_dfs(input: &[RepToken]) -> u64 {
    let mut ctx = repetition_stress::StartDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_rep_bfs(input: &[RepToken]) -> u64 {
    let mut ctx = repetition_stress::StartBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_rep(input: &[RepToken]) -> (u64, usize) {
    let mut first = repetition_stress::StartContext::with_default_userdata();
    for &tok in input {
        first.feed(tok).unwrap();
    }
    let mut dfs = repetition_stress::StartContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &tok in input {
        dfs.feed(tok).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = repetition_stress::StartBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "repetition_stress dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_ambig_dfs(input: &[GlrToken]) -> u64 {
    let mut ctx = ambiguous_glr::StartDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all()
        .unwrap()
        .fold(0u64, |acc, (v, _)| acc.wrapping_add(v))
}

#[inline(never)]
fn parse_ambig_bfs(input: &[GlrToken]) -> u64 {
    let mut ctx = ambiguous_glr::StartBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all()
        .unwrap()
        .fold(0u64, |acc, (v, _)| acc.wrapping_add(v))
}

fn verify_ambig(input: &[GlrToken], expected_trees: usize) -> (u64, usize) {
    let mut first = ambiguous_glr::StartDfsContext::with_default_userdata();
    for &tok in input {
        first.feed(tok).unwrap();
    }
    let mut dfs = ambiguous_glr::StartDfsContext::with_default_userdata();
    for &tok in input {
        dfs.feed(tok).unwrap();
    }
    let mut bfs = ambiguous_glr::StartBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let dfs_val = first.accept().unwrap();
    let mut dfs_all: Vec<_> = dfs.accept_all().unwrap().collect();
    assert_eq!(dfs_all.first(), Some(&dfs_val));
    let mut bfs_all: Vec<_> = bfs.accept_all().unwrap().collect();
    dfs_all.sort();
    bfs_all.sort();
    assert_eq!(dfs_all, bfs_all);
    assert_eq!(bfs_all.len(), expected_trees);
    (dfs_val.0, bfs_all.len())
}

#[inline(never)]
fn parse_calc_range_loc_dfs(input: &[u8]) -> i64 {
    let mut ctx = calc_range_loc::ExprDfsContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        ctx.feed_location(b, i..i + 1).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_calc_range_loc_bfs(input: &[u8]) -> i64 {
    let mut ctx = calc_range_loc::ExprBfsContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        ctx.feed_location(b, i..i + 1).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_calc_range_loc(input: &[u8]) -> (i64, usize) {
    let mut first = calc_range_loc::ExprContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        first.feed_location(b, i..i + 1).unwrap();
    }
    let mut dfs = calc_range_loc::ExprContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for (i, &b) in input.iter().enumerate() {
        dfs.feed_location(b, i..i + 1).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = calc_range_loc::ExprBfsContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        bfs.feed_location(b, i..i + 1).unwrap();
    }
    let bfs_vals: Vec<i64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "calc_range_loc dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_ast_lang_dfs(input: Vec<AstToken>) -> u64 {
    let mut ctx = ast_lang::ModuleDfsContext::with_default_userdata();
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    let items = ctx.accept_all().unwrap().last().unwrap().0;
    items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    })
}

#[inline(never)]
fn parse_ast_lang_bfs(input: Vec<AstToken>) -> u64 {
    let mut ctx = ast_lang::ModuleBfsContext::with_default_userdata();
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    let items = ctx.accept_all().unwrap().last().unwrap().0;
    items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    })
}

fn verify_ast_lang(input: &[AstToken]) -> (u64, usize) {
    let mut first = ast_lang::ModuleContext::with_default_userdata();
    for tok in input {
        first.feed(tok.clone()).unwrap();
    }
    let mut dfs = ast_lang::ModuleContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for tok in input {
        dfs.feed(tok.clone()).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_items = first.accept().unwrap().0;
    let dfs_all = dfs.accept_all().unwrap().collect::<Vec<_>>();
    assert_eq!(dfs_all.len(), 1);
    assert_eq!(dfs_all[0].0, dfs_items);
    let dfs_val = dfs_items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    });

    let mut bfs = ast_lang::ModuleBfsContext::with_default_userdata();
    for tok in input {
        bfs.feed(tok.clone()).unwrap();
    }
    let bfs_all = bfs.accept_all().unwrap().collect::<Vec<_>>();
    assert_eq!(bfs_all, dfs_all);
    let bfs_vals: Vec<u64> = bfs_all
        .into_iter()
        .map(|(items, _)| {
            items.iter().fold(0u64, |acc, item| {
                acc.wrapping_mul(31).wrapping_add(item.checksum())
            })
        })
        .collect();
    assert_eq!(bfs_vals, vec![dfs_val], "ast_lang dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_large_dsl_dfs(input: &[DslToken]) -> u64 {
    let mut ctx = large_dsl_sparse::ScriptDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_large_dsl_bfs(input: &[DslToken]) -> u64 {
    let mut ctx = large_dsl_sparse::ScriptBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_large_dsl(input: &[DslToken]) -> (u64, usize) {
    let mut first = large_dsl_sparse::ScriptContext::with_default_userdata();
    for &tok in input {
        first.feed(tok).unwrap();
    }
    let mut dfs = large_dsl_sparse::ScriptContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &tok in input {
        dfs.feed(tok).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = large_dsl_sparse::ScriptBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "large_dsl_sparse dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_c_ambig_dfs(input: Vec<CAmbigToken>, strict_types: bool) -> u64 {
    let mut ctx = c_ambig_glr::ProgramDfsContext::new(CAmbigUserData {
        strict_types,
        typedefs: Vec::new(),
    });
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all()
        .unwrap()
        .fold(0u64, |acc, (v, _)| acc.wrapping_add(v))
}

#[inline(never)]
fn parse_c_ambig_bfs(input: Vec<CAmbigToken>, strict_types: bool) -> u64 {
    let mut ctx = c_ambig_glr::ProgramBfsContext::new(CAmbigUserData {
        strict_types,
        typedefs: Vec::new(),
    });
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all()
        .unwrap()
        .fold(0u64, |acc, (v, _)| acc.wrapping_add(v))
}

fn verify_c_ambig(
    input: &[CAmbigToken],
    strict_types: bool,
    expected_trees: usize,
) -> (u64, usize) {
    let mut first = c_ambig_glr::ProgramDfsContext::new(CAmbigUserData {
        strict_types,
        typedefs: Vec::new(),
    });
    for tok in input {
        first.feed(tok.clone()).unwrap();
    }
    let mut dfs = c_ambig_glr::ProgramDfsContext::new(CAmbigUserData {
        strict_types,
        typedefs: Vec::new(),
    });
    for tok in input {
        dfs.feed(tok.clone()).unwrap();
    }
    let mut bfs = c_ambig_glr::ProgramBfsContext::new(CAmbigUserData {
        strict_types,
        typedefs: Vec::new(),
    });
    for tok in input {
        bfs.feed(tok.clone()).unwrap();
    }
    let dfs_val = first.accept().unwrap();
    let mut dfs_all: Vec<_> = dfs.accept_all().unwrap().collect();
    assert_eq!(dfs_all.first(), Some(&dfs_val));
    let mut bfs_all: Vec<_> = bfs.accept_all().unwrap().collect();
    dfs_all.sort();
    bfs_all.sort();
    assert_eq!(dfs_all, bfs_all);
    assert_eq!(bfs_all.len(), expected_trees);
    (dfs_val.0, bfs_all.len())
}

#[inline(never)]
fn parse_err_recovery_dfs(input: &[ErrToken]) -> u64 {
    let mut ctx = error_recovery::ProgramDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_err_recovery_bfs(input: &[ErrToken]) -> u64 {
    let mut ctx = error_recovery::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_err_recovery(input: &[ErrToken]) -> (u64, usize) {
    let mut first = error_recovery::ProgramContext::with_default_userdata();
    for &tok in input {
        first.feed(tok).unwrap();
    }
    let mut dfs = error_recovery::ProgramContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &tok in input {
        dfs.feed(tok).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = error_recovery::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "error_recovery dfs != bfs");
    (dfs_val, peak_stack)
}

#[inline(never)]
fn parse_deep_chain_dfs(input: &[ChainToken]) -> u64 {
    let mut ctx = deep_reduce_chain::StartDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

#[inline(never)]
fn parse_deep_chain_bfs(input: &[ChainToken]) -> u64 {
    let mut ctx = deep_reduce_chain::StartBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept_all().unwrap().last().unwrap().0
}

fn verify_deep_chain(input: &[ChainToken]) -> (u64, usize) {
    let mut first = deep_reduce_chain::StartContext::with_default_userdata();
    for &tok in input {
        first.feed(tok).unwrap();
    }
    let mut dfs = deep_reduce_chain::StartContext::with_default_userdata();
    let mut peak_stack = dfs.state_stack().count();
    for &tok in input {
        dfs.feed(tok).unwrap();
        peak_stack = peak_stack.max(dfs.state_stack().count());
    }
    let dfs_val = first.accept().unwrap().0;
    assert_eq!(
        dfs.accept_all().unwrap().collect::<Vec<_>>(),
        vec![(dfs_val, ())]
    );

    let mut bfs = deep_reduce_chain::StartBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![dfs_val], "deep_reduce_chain dfs != bfs");
    (dfs_val, peak_stack)
}

/// Verify all inputs with both DFS and BFS outside the timing loop.
pub fn verify_all_grammars() {
    for inp in inputs::json_inputs() {
        let (_, peak) = verify_json(&inp.data);
        assert!(peak > 0, "json/{} peak stack should be > 0", inp.name);
    }
    for inp in inputs::calc_u8_inputs() {
        let (_, peak) = verify_calc(&inp.data);
        assert!(peak > 0, "calc_u8/{} peak stack should be > 0", inp.name);
    }
    for inp in inputs::token_lang_inputs() {
        let (_, peak) = verify_token_lang(&inp.data);
        assert!(peak > 0, "token_lang/{} peak stack should be > 0", inp.name);
    }
    for inp in inputs::repetition_stress_inputs() {
        let (_, peak) = verify_rep(&inp.data);
        assert!(
            peak > 0,
            "repetition_stress/{} peak stack should be > 0",
            inp.name
        );
    }
    for (inp, expected_trees) in inputs::ambiguous_glr_inputs() {
        let (_, count) = verify_ambig(&inp.data, expected_trees);
        assert_eq!(count, expected_trees);
    }
    for inp in inputs::calc_range_loc_inputs() {
        let (_, peak) = verify_calc_range_loc(&inp.data);
        assert!(
            peak > 0,
            "calc_range_loc/{} peak stack should be > 0",
            inp.name
        );
    }
    for inp in inputs::ast_lang_inputs() {
        let (_, peak) = verify_ast_lang(&inp.data);
        assert!(peak > 0, "ast_lang/{} peak stack should be > 0", inp.name);
    }
    for inp in inputs::large_dsl_sparse_inputs() {
        let (_, peak) = verify_large_dsl(&inp.data);
        assert!(
            peak > 0,
            "large_dsl_sparse/{} peak stack should be > 0",
            inp.name
        );
    }
    for (inp, strict_types, expected_trees) in inputs::c_ambig_glr_inputs() {
        let (_, count) = verify_c_ambig(&inp.data, strict_types, expected_trees);
        assert_eq!(count, expected_trees);
    }
    for inp in inputs::error_recovery_inputs() {
        let (_, peak) = verify_err_recovery(&inp.data);
        assert!(
            peak > 0,
            "error_recovery/{} peak stack should be > 0",
            inp.name
        );
    }
    for inp in inputs::deep_reduce_chain_inputs() {
        let (_, peak) = verify_deep_chain(&inp.data);
        assert!(
            peak > 0,
            "deep_reduce_chain/{} peak stack should be > 0",
            inp.name
        );
    }
}

/// Enumerate all benchmark case identifiers (`grammar/input/mode`) matching `cfg`.
pub fn list_cases(cfg: &CliConfig) -> Vec<String> {
    let mut out = Vec::new();
    let modes = [BenchMode::Dfs, BenchMode::Bfs];

    for inp in inputs::json_inputs() {
        for mode in modes {
            if should_run(cfg, "json", inp.name, mode) {
                out.push(format!("json/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::calc_u8_inputs() {
        for mode in modes {
            if should_run(cfg, "calc_u8", inp.name, mode) {
                out.push(format!("calc_u8/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::token_lang_inputs() {
        for mode in modes {
            if should_run(cfg, "token_lang", inp.name, mode) {
                out.push(format!("token_lang/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::repetition_stress_inputs() {
        for mode in modes {
            if should_run(cfg, "repetition_stress", inp.name, mode) {
                out.push(format!("repetition_stress/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for (inp, _) in inputs::ambiguous_glr_inputs() {
        for mode in modes {
            if should_run(cfg, "ambiguous_glr", inp.name, mode) {
                out.push(format!("ambiguous_glr/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::calc_range_loc_inputs() {
        for mode in modes {
            if should_run(cfg, "calc_range_loc", inp.name, mode) {
                out.push(format!("calc_range_loc/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::ast_lang_inputs() {
        for mode in modes {
            if should_run(cfg, "ast_lang", inp.name, mode) {
                out.push(format!("ast_lang/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::large_dsl_sparse_inputs() {
        for mode in modes {
            if should_run(cfg, "large_dsl_sparse", inp.name, mode) {
                out.push(format!("large_dsl_sparse/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for (inp, _, _) in inputs::c_ambig_glr_inputs() {
        for mode in modes {
            if should_run(cfg, "c_ambig_glr", inp.name, mode) {
                out.push(format!("c_ambig_glr/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::error_recovery_inputs() {
        for mode in modes {
            if should_run(cfg, "error_recovery", inp.name, mode) {
                out.push(format!("error_recovery/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::deep_reduce_chain_inputs() {
        for mode in modes {
            if should_run(cfg, "deep_reduce_chain", inp.name, mode) {
                out.push(format!("deep_reduce_chain/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    out
}

#[allow(clippy::too_many_arguments)]
fn run_group<T, R, V, FDfs, FBfs>(
    cfg: &CliConfig,
    grammar: &str,
    input_name: &str,
    data: &[T],
    meta: (usize, usize),
    verify: V,
    run_dfs: FDfs,
    run_bfs: FBfs,
    records: &mut Vec<BenchRecord>,
) where
    V: FnOnce(&[T]) -> (R, usize),
    FDfs: FnMut(&[T]) -> R,
    FBfs: FnMut(&[T]) -> R,
{
    let want_dfs = should_run(cfg, grammar, input_name, BenchMode::Dfs);
    let want_bfs = should_run(cfg, grammar, input_name, BenchMode::Bfs);
    if !want_dfs && !want_bfs {
        return;
    }

    // Separate un-timed verification & DFS peak-stack pass.
    let (_checksum, peak_stack) = verify(data);

    if want_dfs {
        let stats = measure_loop(data, cfg.warmup, cfg.iters, run_dfs);
        records.push(BenchRecord {
            grammar: grammar.to_string(),
            input: input_name.to_string(),
            mode: BenchMode::Dfs.as_str().to_string(),
            states: meta.0,
            rules: meta.1,
            tokens: data.len(),
            median_us: stats.median_us,
            mean_us: stats.mean_us,
            p95_us: stats.p95_us,
            min_us: stats.min_us,
            throughput_mtok_s: stats.throughput_mtok_s,
            peak_stack: Some(peak_stack),
        });
    }
    if want_bfs {
        let stats = measure_loop(data, cfg.warmup, cfg.iters, run_bfs);
        records.push(BenchRecord {
            grammar: grammar.to_string(),
            input: input_name.to_string(),
            mode: BenchMode::Bfs.as_str().to_string(),
            states: meta.0,
            rules: meta.1,
            tokens: data.len(),
            median_us: stats.median_us,
            mean_us: stats.mean_us,
            p95_us: stats.p95_us,
            min_us: stats.min_us,
            throughput_mtok_s: stats.throughput_mtok_s,
            peak_stack: None,
        });
    }
}

/// Run all benchmarks matching `cfg` and return their measured records.
pub fn run_benchmarks(cfg: &CliConfig) -> Vec<BenchRecord> {
    let mut records = Vec::new();

    let json_meta = table_meta::<json::Parser>();
    for inp in inputs::json_inputs() {
        run_group(
            cfg,
            "json",
            inp.name,
            &inp.data,
            json_meta,
            verify_json,
            parse_json_dfs,
            parse_json_bfs,
            &mut records,
        );
    }

    let calc_meta = table_meta::<calc_u8::Parser>();
    for inp in inputs::calc_u8_inputs() {
        run_group(
            cfg,
            "calc_u8",
            inp.name,
            &inp.data,
            calc_meta,
            verify_calc,
            parse_calc_dfs,
            parse_calc_bfs,
            &mut records,
        );
    }

    let lang_meta = table_meta::<token_lang::Parser>();
    for inp in inputs::token_lang_inputs() {
        run_group(
            cfg,
            "token_lang",
            inp.name,
            &inp.data,
            lang_meta,
            verify_token_lang,
            parse_token_lang_dfs,
            parse_token_lang_bfs,
            &mut records,
        );
    }

    let rep_meta = table_meta::<repetition_stress::Parser>();
    for inp in inputs::repetition_stress_inputs() {
        run_group(
            cfg,
            "repetition_stress",
            inp.name,
            &inp.data,
            rep_meta,
            verify_rep,
            parse_rep_dfs,
            parse_rep_bfs,
            &mut records,
        );
    }

    let ambig_meta = table_meta::<ambiguous_glr::Parser>();
    for (inp, expected_trees) in inputs::ambiguous_glr_inputs() {
        let want_dfs = should_run(cfg, "ambiguous_glr", inp.name, BenchMode::Dfs);
        let want_bfs = should_run(cfg, "ambiguous_glr", inp.name, BenchMode::Bfs);
        if !want_dfs && !want_bfs {
            continue;
        }
        verify_ambig(&inp.data, expected_trees);

        if want_dfs {
            let stats = measure_loop(&inp.data, cfg.warmup, cfg.iters, parse_ambig_dfs);
            records.push(BenchRecord {
                grammar: "ambiguous_glr".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Dfs.as_str().to_string(),
                states: ambig_meta.0,
                rules: ambig_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: None,
            });
        }
        if want_bfs {
            let stats = measure_loop(&inp.data, cfg.warmup, cfg.iters, parse_ambig_bfs);
            records.push(BenchRecord {
                grammar: "ambiguous_glr".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Bfs.as_str().to_string(),
                states: ambig_meta.0,
                rules: ambig_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: None,
            });
        }
    }

    let calc_loc_meta = table_meta::<calc_range_loc::Parser>();
    for inp in inputs::calc_range_loc_inputs() {
        run_group(
            cfg,
            "calc_range_loc",
            inp.name,
            &inp.data,
            calc_loc_meta,
            verify_calc_range_loc,
            parse_calc_range_loc_dfs,
            parse_calc_range_loc_bfs,
            &mut records,
        );
    }

    let ast_meta = table_meta::<ast_lang::Parser>();
    for inp in inputs::ast_lang_inputs() {
        let want_dfs = should_run(cfg, "ast_lang", inp.name, BenchMode::Dfs);
        let want_bfs = should_run(cfg, "ast_lang", inp.name, BenchMode::Bfs);
        if !want_dfs && !want_bfs {
            continue;
        }
        let (_, peak_stack) = verify_ast_lang(&inp.data);
        if want_dfs {
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, parse_ast_lang_dfs);
            records.push(BenchRecord {
                grammar: "ast_lang".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Dfs.as_str().to_string(),
                states: ast_meta.0,
                rules: ast_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: Some(peak_stack),
            });
        }
        if want_bfs {
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, parse_ast_lang_bfs);
            records.push(BenchRecord {
                grammar: "ast_lang".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Bfs.as_str().to_string(),
                states: ast_meta.0,
                rules: ast_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: None,
            });
        }
    }

    let dsl_meta = table_meta::<large_dsl_sparse::Parser>();
    for inp in inputs::large_dsl_sparse_inputs() {
        run_group(
            cfg,
            "large_dsl_sparse",
            inp.name,
            &inp.data,
            dsl_meta,
            verify_large_dsl,
            parse_large_dsl_dfs,
            parse_large_dsl_bfs,
            &mut records,
        );
    }

    let c_ambig_meta = table_meta::<c_ambig_glr::Parser>();
    for (inp, strict_types, expected_trees) in inputs::c_ambig_glr_inputs() {
        let want_dfs = should_run(cfg, "c_ambig_glr", inp.name, BenchMode::Dfs);
        let want_bfs = should_run(cfg, "c_ambig_glr", inp.name, BenchMode::Bfs);
        if !want_dfs && !want_bfs {
            continue;
        }
        verify_c_ambig(&inp.data, strict_types, expected_trees);
        if want_dfs {
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, |toks| {
                parse_c_ambig_dfs(toks, strict_types)
            });
            records.push(BenchRecord {
                grammar: "c_ambig_glr".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Dfs.as_str().to_string(),
                states: c_ambig_meta.0,
                rules: c_ambig_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: None,
            });
        }
        if want_bfs {
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, |toks| {
                parse_c_ambig_bfs(toks, strict_types)
            });
            records.push(BenchRecord {
                grammar: "c_ambig_glr".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Bfs.as_str().to_string(),
                states: c_ambig_meta.0,
                rules: c_ambig_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: None,
            });
        }
    }

    let err_meta = table_meta::<error_recovery::Parser>();
    for inp in inputs::error_recovery_inputs() {
        run_group(
            cfg,
            "error_recovery",
            inp.name,
            &inp.data,
            err_meta,
            verify_err_recovery,
            parse_err_recovery_dfs,
            parse_err_recovery_bfs,
            &mut records,
        );
    }

    let chain_meta = table_meta::<deep_reduce_chain::Parser>();
    for inp in inputs::deep_reduce_chain_inputs() {
        run_group(
            cfg,
            "deep_reduce_chain",
            inp.name,
            &inp.data,
            chain_meta,
            verify_deep_chain,
            parse_deep_chain_dfs,
            parse_deep_chain_bfs,
            &mut records,
        );
    }

    records
}

/// Top-level CLI runner invoked by `main.rs`.
pub fn run_cli<I, S>(args: I) -> Result<(), String>
where
    I: IntoIterator<Item = S>,
    S: AsRef<str>,
{
    let cfg = parse_args(args)?;
    if cfg.help {
        print!("{}", usage_text());
        return Ok(());
    }
    if cfg.list {
        for case in list_cases(&cfg) {
            println!("{case}");
        }
        return Ok(());
    }

    let baseline = match &cfg.compare {
        Some(path) => Some(load_tsv(path)?),
        None => None,
    };

    let records = run_benchmarks(&cfg);
    if records.is_empty() {
        println!("No benchmark cases matched the provided filters.");
        return Ok(());
    }

    println!(
        "RustyLR Parser Benchmark (warmup={}, iters={}, cases={})",
        cfg.warmup,
        cfg.iters,
        records.len()
    );
    println!();

    match baseline {
        Some(base) => {
            print!("{}", format_compare_table(&base, &records));
        }
        None => {
            print!("{}", format_results_table(&records));
        }
    }

    if let Some(save_path) = &cfg.save {
        save_tsv(save_path, &records)?;
        println!("\nSaved results to {}", save_path.display());
    }

    Ok(())
}
