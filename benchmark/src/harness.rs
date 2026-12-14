//! Benchmark harness, CLI argument parsing, un-timed verification / peak-stack pass,
//! and zero-instrumentation hot-loop measurement.

use std::hint::black_box;
use std::path::PathBuf;
use std::time::Instant;

use rusty_lr::parser::Parser as ParserTrait;
use rusty_lr::parser::table::ParserTables;

use crate::inputs;
use crate::parsers::{
    ambiguous_glr, ast_lang_det, ast_lang_glr, c_ambig_glr, calc_range_loc_det, calc_range_loc_glr,
    calc_u8_det, calc_u8_glr, deep_reduce_chain_det, deep_reduce_chain_glr, error_recovery_det,
    error_recovery_glr, json_det, json_glr, large_dsl_sparse_det, large_dsl_sparse_glr,
    repetition_stress_det, repetition_stress_glr, token_lang_det, token_lang_glr,
};
use crate::storage::{BenchRecord, format_compare_table, format_results_table, load_tsv, save_tsv};
use crate::tokens::{
    AstToken, CAmbigToken, CAmbigUserData, ChainToken, DslToken, ErrToken, GlrToken, LangToken,
    RepToken,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum BenchMode {
    Det,
    Dfs,
    Bfs,
}

impl BenchMode {
    pub fn as_str(self) -> &'static str {
        match self {
            BenchMode::Det => "det",
            BenchMode::Dfs => "glr-dfs",
            BenchMode::Bfs => "glr-bfs",
        }
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ModeFilter {
    All,
    Det,
    Dfs,
    Bfs,
}

impl ModeFilter {
    pub fn matches(self, mode: BenchMode) -> bool {
        match self {
            ModeFilter::All => true,
            ModeFilter::Det => mode == BenchMode::Det,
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
        "  --mode <MODE>       Filter parser mode: all | det | dfs | bfs (default: all)\n",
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
                    "det" => ModeFilter::Det,
                    "dfs" | "glr-dfs" => ModeFilter::Dfs,
                    "bfs" | "glr-bfs" => ModeFilter::Bfs,
                    other => {
                        return Err(format!(
                            "Invalid --mode `{other}`: expected all, det, dfs, or bfs"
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
fn parse_json_det(input: &[u8]) -> u64 {
    let mut ctx = json_det::JsonContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_json_dfs(input: &[u8]) -> u64 {
    let mut ctx = json_glr::JsonDfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_json_bfs(input: &[u8]) -> u64 {
    let mut ctx = json_glr::JsonBfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_json(input: &[u8]) -> (u64, usize) {
    let mut det = json_det::JsonContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &b in input {
        det.feed(b).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let dfs_val = parse_json_dfs(input);
    assert_eq!(det_val, dfs_val, "json det != glr-dfs");

    let mut bfs = json_glr::JsonBfsContext::with_default_userdata();
    for &b in input {
        bfs.feed(b).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![det_val], "json det != glr-bfs");
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_calc_det(input: &[u8]) -> i64 {
    let mut ctx = calc_u8_det::ExprContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_calc_dfs(input: &[u8]) -> i64 {
    let mut ctx = calc_u8_glr::ExprDfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_calc_bfs(input: &[u8]) -> i64 {
    let mut ctx = calc_u8_glr::ExprBfsContext::with_default_userdata();
    for &b in input {
        ctx.feed(b).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_calc(input: &[u8]) -> (i64, usize) {
    let mut det = calc_u8_det::ExprContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &b in input {
        det.feed(b).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let dfs_val = parse_calc_dfs(input);
    assert_eq!(det_val, dfs_val, "calc_u8 det != glr-dfs");

    let mut bfs = calc_u8_glr::ExprBfsContext::with_default_userdata();
    for &b in input {
        bfs.feed(b).unwrap();
    }
    let bfs_vals: Vec<i64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![det_val], "calc_u8 det != glr-bfs");
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_token_lang_det(input: &[LangToken]) -> u64 {
    let mut ctx = token_lang_det::ProgramContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_token_lang_dfs(input: &[LangToken]) -> u64 {
    let mut ctx = token_lang_glr::ProgramDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_token_lang_bfs(input: &[LangToken]) -> u64 {
    let mut ctx = token_lang_glr::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_token_lang(input: &[LangToken]) -> (u64, usize) {
    let mut det = token_lang_det::ProgramContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &tok in input {
        det.feed(tok).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let dfs_val = parse_token_lang_dfs(input);
    assert_eq!(det_val, dfs_val, "token_lang det != glr-dfs");

    let mut bfs = token_lang_glr::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![det_val], "token_lang det != glr-bfs");
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_rep_det(input: &[RepToken]) -> u64 {
    let mut ctx = repetition_stress_det::StartContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_rep_dfs(input: &[RepToken]) -> u64 {
    let mut ctx = repetition_stress_glr::StartDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_rep_bfs(input: &[RepToken]) -> u64 {
    let mut ctx = repetition_stress_glr::StartBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_rep(det_input: &[RepToken], glr_input: &[RepToken]) -> (u64, usize) {
    let mut det = repetition_stress_det::StartContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &tok in det_input {
        det.feed(tok).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let expected_glr_val = if det_input.len() == glr_input.len() {
        det_val
    } else {
        parse_rep_det(glr_input)
    };

    let dfs_val = parse_rep_dfs(glr_input);
    assert_eq!(
        expected_glr_val, dfs_val,
        "repetition_stress det != glr-dfs"
    );

    let mut bfs = repetition_stress_glr::StartBfsContext::with_default_userdata();
    for &tok in glr_input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(
        bfs_vals,
        vec![expected_glr_val],
        "repetition_stress det != glr-bfs"
    );
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_ambig_dfs(input: &[GlrToken]) -> u64 {
    let mut ctx = ambiguous_glr::StartDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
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
    let dfs_val = parse_ambig_dfs(input);

    let mut bfs = ambiguous_glr::StartBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(
        bfs_vals.len(),
        expected_trees,
        "ambiguous_glr unexpected parse tree count"
    );
    assert!(
        bfs_vals.contains(&dfs_val),
        "ambiguous_glr dfs result {dfs_val} not found among bfs parse trees"
    );
    (dfs_val, bfs_vals.len())
}

#[inline(never)]
fn parse_calc_range_loc_det(input: &[u8]) -> i64 {
    let mut ctx = calc_range_loc_det::ExprContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        ctx.feed_location(b, i..i + 1).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_calc_range_loc_dfs(input: &[u8]) -> i64 {
    let mut ctx = calc_range_loc_glr::ExprDfsContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        ctx.feed_location(b, i..i + 1).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_calc_range_loc_bfs(input: &[u8]) -> i64 {
    let mut ctx = calc_range_loc_glr::ExprBfsContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        ctx.feed_location(b, i..i + 1).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_calc_range_loc(input: &[u8]) -> (i64, usize) {
    let mut det = calc_range_loc_det::ExprContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for (i, &b) in input.iter().enumerate() {
        det.feed_location(b, i..i + 1).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let dfs_val = parse_calc_range_loc_dfs(input);
    assert_eq!(det_val, dfs_val, "calc_range_loc det != glr-dfs");

    let mut bfs = calc_range_loc_glr::ExprBfsContext::with_default_userdata();
    for (i, &b) in input.iter().enumerate() {
        bfs.feed_location(b, i..i + 1).unwrap();
    }
    let bfs_vals: Vec<i64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![det_val], "calc_range_loc det != glr-bfs");
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_ast_lang_det(input: Vec<AstToken>) -> u64 {
    let mut ctx = ast_lang_det::ModuleContext::with_default_userdata();
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    let items = ctx.accept().unwrap().0;
    items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    })
}

#[inline(never)]
fn parse_ast_lang_dfs(input: Vec<AstToken>) -> u64 {
    let mut ctx = ast_lang_glr::ModuleDfsContext::with_default_userdata();
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    let items = ctx.accept().unwrap().0;
    items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    })
}

#[inline(never)]
fn parse_ast_lang_bfs(input: Vec<AstToken>) -> u64 {
    let mut ctx = ast_lang_glr::ModuleBfsContext::with_default_userdata();
    for tok in input {
        ctx.feed(tok).unwrap();
    }
    let items = ctx.accept().unwrap().0;
    items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    })
}

fn verify_ast_lang(input: &[AstToken]) -> (u64, usize) {
    let mut det = ast_lang_det::ModuleContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for tok in input {
        det.feed(tok.clone()).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_items = det.accept().unwrap().0;
    let det_val = det_items.iter().fold(0u64, |acc, item| {
        acc.wrapping_mul(31).wrapping_add(item.checksum())
    });

    let dfs_val = parse_ast_lang_dfs(input.to_vec());
    assert_eq!(det_val, dfs_val, "ast_lang det != glr-dfs");

    let mut bfs = ast_lang_glr::ModuleBfsContext::with_default_userdata();
    for tok in input {
        bfs.feed(tok.clone()).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs
        .accept_all()
        .unwrap()
        .map(|(items, _)| {
            items.iter().fold(0u64, |acc, item| {
                acc.wrapping_mul(31).wrapping_add(item.checksum())
            })
        })
        .collect();
    assert_eq!(bfs_vals, vec![det_val], "ast_lang det != glr-bfs");
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_large_dsl_det(input: &[DslToken]) -> u64 {
    let mut ctx = large_dsl_sparse_det::ScriptContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_large_dsl_dfs(input: &[DslToken]) -> u64 {
    let mut ctx = large_dsl_sparse_glr::ScriptDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_large_dsl_bfs(input: &[DslToken]) -> u64 {
    let mut ctx = large_dsl_sparse_glr::ScriptBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_large_dsl(input: &[DslToken]) -> (u64, usize) {
    let mut det = large_dsl_sparse_det::ScriptContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &tok in input {
        det.feed(tok).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let dfs_val = parse_large_dsl_dfs(input);
    assert_eq!(det_val, dfs_val, "large_dsl_sparse det != glr-dfs");

    let mut bfs = large_dsl_sparse_glr::ScriptBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![det_val], "large_dsl_sparse det != glr-bfs");
    (det_val, peak_stack)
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
    ctx.accept().unwrap().0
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
    let dfs_val = parse_c_ambig_dfs(input.to_vec(), strict_types);

    let mut bfs = c_ambig_glr::ProgramBfsContext::new(CAmbigUserData {
        strict_types,
        typedefs: Vec::new(),
    });
    for tok in input {
        bfs.feed(tok.clone()).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(
        bfs_vals.len(),
        expected_trees,
        "c_ambig_glr unexpected parse tree count"
    );
    assert!(
        bfs_vals.contains(&dfs_val),
        "c_ambig_glr dfs result {dfs_val} not found among bfs parse trees"
    );
    (dfs_val, bfs_vals.len())
}

#[inline(never)]
fn parse_err_recovery_det(input: &[ErrToken]) -> u64 {
    let mut ctx = error_recovery_det::ProgramContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_err_recovery_dfs(input: &[ErrToken]) -> u64 {
    let mut ctx = error_recovery_glr::ProgramDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_err_recovery_bfs(input: &[ErrToken]) -> u64 {
    let mut ctx = error_recovery_glr::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_err_recovery(input: &[ErrToken]) -> (u64, usize) {
    let mut det = error_recovery_det::ProgramContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &tok in input {
        det.feed(tok).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let dfs_val = parse_err_recovery_dfs(input);
    assert_eq!(det_val, dfs_val, "error_recovery det != glr-dfs");

    let mut bfs = error_recovery_glr::ProgramBfsContext::with_default_userdata();
    for &tok in input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(bfs_vals, vec![det_val], "error_recovery det != glr-bfs");
    (det_val, peak_stack)
}

#[inline(never)]
fn parse_deep_chain_det(input: &[ChainToken]) -> u64 {
    let mut ctx = deep_reduce_chain_det::StartContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_deep_chain_dfs(input: &[ChainToken]) -> u64 {
    let mut ctx = deep_reduce_chain_glr::StartDfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

#[inline(never)]
fn parse_deep_chain_bfs(input: &[ChainToken]) -> u64 {
    let mut ctx = deep_reduce_chain_glr::StartBfsContext::with_default_userdata();
    for &tok in input {
        ctx.feed(tok).unwrap();
    }
    ctx.accept().unwrap().0
}

fn verify_deep_chain(det_input: &[ChainToken], glr_input: &[ChainToken]) -> (u64, usize) {
    let mut det = deep_reduce_chain_det::StartContext::with_default_userdata();
    let mut peak_stack = det.state_stack.len();
    for &tok in det_input {
        det.feed(tok).unwrap();
        peak_stack = peak_stack.max(det.state_stack.len());
    }
    let det_val = det.accept().unwrap().0;

    let expected_glr_val = if det_input.len() == glr_input.len() {
        det_val
    } else {
        parse_deep_chain_det(glr_input)
    };

    let dfs_val = parse_deep_chain_dfs(glr_input);
    assert_eq!(
        expected_glr_val, dfs_val,
        "deep_reduce_chain det != glr-dfs"
    );

    let mut bfs = deep_reduce_chain_glr::StartBfsContext::with_default_userdata();
    for &tok in glr_input {
        bfs.feed(tok).unwrap();
    }
    let bfs_vals: Vec<u64> = bfs.accept_all().unwrap().map(|(v, _)| v).collect();
    assert_eq!(
        bfs_vals,
        vec![expected_glr_val],
        "deep_reduce_chain det != glr-bfs"
    );
    (det_val, peak_stack)
}

/// Verify every grammar and every input across all applicable parser modes (`det`, `glr-dfs`,
/// `glr-bfs`) without timing loops. Used by unit tests.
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
        let (_, peak) = verify_rep(&inp.data, inp.glr_slice());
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
        let (_, peak) = verify_deep_chain(&inp.data, inp.glr_slice());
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
    let det_glr_modes = [BenchMode::Det, BenchMode::Dfs, BenchMode::Bfs];
    let glr_only_modes = [BenchMode::Dfs, BenchMode::Bfs];

    for inp in inputs::json_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "json", inp.name, mode) {
                out.push(format!("json/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::calc_u8_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "calc_u8", inp.name, mode) {
                out.push(format!("calc_u8/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::token_lang_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "token_lang", inp.name, mode) {
                out.push(format!("token_lang/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::repetition_stress_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "repetition_stress", inp.name, mode) {
                out.push(format!("repetition_stress/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for (inp, _) in inputs::ambiguous_glr_inputs() {
        for mode in glr_only_modes {
            if should_run(cfg, "ambiguous_glr", inp.name, mode) {
                out.push(format!("ambiguous_glr/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::calc_range_loc_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "calc_range_loc", inp.name, mode) {
                out.push(format!("calc_range_loc/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::ast_lang_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "ast_lang", inp.name, mode) {
                out.push(format!("ast_lang/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::large_dsl_sparse_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "large_dsl_sparse", inp.name, mode) {
                out.push(format!("large_dsl_sparse/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for (inp, _, _) in inputs::c_ambig_glr_inputs() {
        for mode in glr_only_modes {
            if should_run(cfg, "c_ambig_glr", inp.name, mode) {
                out.push(format!("c_ambig_glr/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::error_recovery_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "error_recovery", inp.name, mode) {
                out.push(format!("error_recovery/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    for inp in inputs::deep_reduce_chain_inputs() {
        for mode in det_glr_modes {
            if should_run(cfg, "deep_reduce_chain", inp.name, mode) {
                out.push(format!("deep_reduce_chain/{}/{}", inp.name, mode.as_str()));
            }
        }
    }
    out
}

#[allow(clippy::too_many_arguments)]
fn run_det_glr_group<T, R, V, FDet, FDfs, FBfs>(
    cfg: &CliConfig,
    grammar: &str,
    input_name: &str,
    det_data: &[T],
    glr_data: &[T],
    det_meta: (usize, usize),
    glr_meta: (usize, usize),
    verify: V,
    run_det: FDet,
    run_dfs: FDfs,
    run_bfs: FBfs,
    records: &mut Vec<BenchRecord>,
) where
    V: FnOnce(&[T], &[T]) -> (R, usize),
    FDet: FnMut(&[T]) -> R,
    FDfs: FnMut(&[T]) -> R,
    FBfs: FnMut(&[T]) -> R,
{
    let want_det = should_run(cfg, grammar, input_name, BenchMode::Det);
    let want_dfs = should_run(cfg, grammar, input_name, BenchMode::Dfs);
    let want_bfs = should_run(cfg, grammar, input_name, BenchMode::Bfs);
    if !want_det && !want_dfs && !want_bfs {
        return;
    }

    // Separate un-timed verification & deterministic peak-stack pass.
    let (_checksum, peak_stack) = verify(det_data, glr_data);

    if want_det {
        let stats = measure_loop(det_data, cfg.warmup, cfg.iters, run_det);
        records.push(BenchRecord {
            grammar: grammar.to_string(),
            input: input_name.to_string(),
            mode: BenchMode::Det.as_str().to_string(),
            states: det_meta.0,
            rules: det_meta.1,
            tokens: det_data.len(),
            median_us: stats.median_us,
            mean_us: stats.mean_us,
            p95_us: stats.p95_us,
            min_us: stats.min_us,
            throughput_mtok_s: stats.throughput_mtok_s,
            peak_stack: Some(peak_stack),
        });
    }
    if want_dfs {
        let stats = measure_loop(glr_data, cfg.warmup, cfg.iters, run_dfs);
        records.push(BenchRecord {
            grammar: grammar.to_string(),
            input: input_name.to_string(),
            mode: BenchMode::Dfs.as_str().to_string(),
            states: glr_meta.0,
            rules: glr_meta.1,
            tokens: glr_data.len(),
            median_us: stats.median_us,
            mean_us: stats.mean_us,
            p95_us: stats.p95_us,
            min_us: stats.min_us,
            throughput_mtok_s: stats.throughput_mtok_s,
            peak_stack: None,
        });
    }
    if want_bfs {
        let stats = measure_loop(glr_data, cfg.warmup, cfg.iters, run_bfs);
        records.push(BenchRecord {
            grammar: grammar.to_string(),
            input: input_name.to_string(),
            mode: BenchMode::Bfs.as_str().to_string(),
            states: glr_meta.0,
            rules: glr_meta.1,
            tokens: glr_data.len(),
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

    let json_det_meta = table_meta::<json_det::Parser>();
    let json_glr_meta = table_meta::<json_glr::Parser>();
    for inp in inputs::json_inputs() {
        run_det_glr_group(
            cfg,
            "json",
            inp.name,
            &inp.data,
            &inp.data,
            json_det_meta,
            json_glr_meta,
            |d, _| verify_json(d),
            parse_json_det,
            parse_json_dfs,
            parse_json_bfs,
            &mut records,
        );
    }

    let calc_det_meta = table_meta::<calc_u8_det::Parser>();
    let calc_glr_meta = table_meta::<calc_u8_glr::Parser>();
    for inp in inputs::calc_u8_inputs() {
        run_det_glr_group(
            cfg,
            "calc_u8",
            inp.name,
            &inp.data,
            &inp.data,
            calc_det_meta,
            calc_glr_meta,
            |d, _| verify_calc(d),
            parse_calc_det,
            parse_calc_dfs,
            parse_calc_bfs,
            &mut records,
        );
    }

    let lang_det_meta = table_meta::<token_lang_det::Parser>();
    let lang_glr_meta = table_meta::<token_lang_glr::Parser>();
    for inp in inputs::token_lang_inputs() {
        run_det_glr_group(
            cfg,
            "token_lang",
            inp.name,
            &inp.data,
            inp.glr_slice(),
            lang_det_meta,
            lang_glr_meta,
            |d, _| verify_token_lang(d),
            parse_token_lang_det,
            parse_token_lang_dfs,
            parse_token_lang_bfs,
            &mut records,
        );
    }

    let rep_det_meta = table_meta::<repetition_stress_det::Parser>();
    let rep_glr_meta = table_meta::<repetition_stress_glr::Parser>();
    for inp in inputs::repetition_stress_inputs() {
        run_det_glr_group(
            cfg,
            "repetition_stress",
            inp.name,
            &inp.data,
            inp.glr_slice(),
            rep_det_meta,
            rep_glr_meta,
            verify_rep,
            parse_rep_det,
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

    let calc_loc_det_meta = table_meta::<calc_range_loc_det::Parser>();
    let calc_loc_glr_meta = table_meta::<calc_range_loc_glr::Parser>();
    for inp in inputs::calc_range_loc_inputs() {
        run_det_glr_group(
            cfg,
            "calc_range_loc",
            inp.name,
            &inp.data,
            &inp.data,
            calc_loc_det_meta,
            calc_loc_glr_meta,
            |d, _| verify_calc_range_loc(d),
            parse_calc_range_loc_det,
            parse_calc_range_loc_dfs,
            parse_calc_range_loc_bfs,
            &mut records,
        );
    }

    let ast_det_meta = table_meta::<ast_lang_det::Parser>();
    let ast_glr_meta = table_meta::<ast_lang_glr::Parser>();
    for inp in inputs::ast_lang_inputs() {
        let want_det = should_run(cfg, "ast_lang", inp.name, BenchMode::Det);
        let want_dfs = should_run(cfg, "ast_lang", inp.name, BenchMode::Dfs);
        let want_bfs = should_run(cfg, "ast_lang", inp.name, BenchMode::Bfs);
        if !want_det && !want_dfs && !want_bfs {
            continue;
        }
        let (_, peak_stack) = verify_ast_lang(&inp.data);
        if want_det {
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, parse_ast_lang_det);
            records.push(BenchRecord {
                grammar: "ast_lang".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Det.as_str().to_string(),
                states: ast_det_meta.0,
                rules: ast_det_meta.1,
                tokens: inp.data.len(),
                median_us: stats.median_us,
                mean_us: stats.mean_us,
                p95_us: stats.p95_us,
                min_us: stats.min_us,
                throughput_mtok_s: stats.throughput_mtok_s,
                peak_stack: Some(peak_stack),
            });
        }
        if want_dfs {
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, parse_ast_lang_dfs);
            records.push(BenchRecord {
                grammar: "ast_lang".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Dfs.as_str().to_string(),
                states: ast_glr_meta.0,
                rules: ast_glr_meta.1,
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
            let stats = measure_loop_owned(&inp.data, cfg.warmup, cfg.iters, parse_ast_lang_bfs);
            records.push(BenchRecord {
                grammar: "ast_lang".to_string(),
                input: inp.name.to_string(),
                mode: BenchMode::Bfs.as_str().to_string(),
                states: ast_glr_meta.0,
                rules: ast_glr_meta.1,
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

    let dsl_det_meta = table_meta::<large_dsl_sparse_det::Parser>();
    let dsl_glr_meta = table_meta::<large_dsl_sparse_glr::Parser>();
    for inp in inputs::large_dsl_sparse_inputs() {
        run_det_glr_group(
            cfg,
            "large_dsl_sparse",
            inp.name,
            &inp.data,
            inp.glr_slice(),
            dsl_det_meta,
            dsl_glr_meta,
            |d, _| verify_large_dsl(d),
            parse_large_dsl_det,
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

    let err_det_meta = table_meta::<error_recovery_det::Parser>();
    let err_glr_meta = table_meta::<error_recovery_glr::Parser>();
    for inp in inputs::error_recovery_inputs() {
        run_det_glr_group(
            cfg,
            "error_recovery",
            inp.name,
            &inp.data,
            inp.glr_slice(),
            err_det_meta,
            err_glr_meta,
            |d, _| verify_err_recovery(d),
            parse_err_recovery_det,
            parse_err_recovery_dfs,
            parse_err_recovery_bfs,
            &mut records,
        );
    }

    let chain_det_meta = table_meta::<deep_reduce_chain_det::Parser>();
    let chain_glr_meta = table_meta::<deep_reduce_chain_glr::Parser>();
    for inp in inputs::deep_reduce_chain_inputs() {
        run_det_glr_group(
            cfg,
            "deep_reduce_chain",
            inp.name,
            &inp.data,
            inp.glr_slice(),
            chain_det_meta,
            chain_glr_meta,
            verify_deep_chain,
            parse_deep_chain_det,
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
