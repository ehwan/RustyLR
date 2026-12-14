//! Zero-dependency TSV serialization, baseline loading, and console table formatting.

use std::collections::BTreeMap;
use std::fmt::Write as _;
use std::fs;
use std::path::Path;

const TSV_MAGIC: &str = "# rusty_lr_bench v1";
const TSV_HEADER: &str = "grammar\tinput\tmode\tstates\trules\ttokens\tmedian_us\tmean_us\tp95_us\tmin_us\tthroughput_mtok_s\tpeak_stack";

/// Benchmark measurement row for one `(grammar, input, mode)` case.
#[derive(Debug, Clone, PartialEq)]
pub struct BenchRecord {
    pub grammar: String,
    pub input: String,
    pub mode: String,
    pub states: usize,
    pub rules: usize,
    pub tokens: usize,
    pub median_us: f64,
    pub mean_us: f64,
    pub p95_us: f64,
    pub min_us: f64,
    pub throughput_mtok_s: f64,
    pub peak_stack: Option<usize>,
}

impl BenchRecord {
    pub fn key(&self) -> (String, String, String) {
        (self.grammar.clone(), self.input.clone(), self.mode.clone())
    }
}

/// Serialize benchmark records into self-contained TSV text.
pub fn to_tsv(records: &[BenchRecord]) -> String {
    let mut out = String::with_capacity(records.len() * 96 + 160);
    let _ = writeln!(out, "{TSV_MAGIC}");
    let _ = writeln!(out, "{TSV_HEADER}");
    for r in records {
        let peak = match r.peak_stack {
            Some(v) => v.to_string(),
            None => "-".to_string(),
        };
        let _ = writeln!(
            out,
            "{}\t{}\t{}\t{}\t{}\t{}\t{:.3}\t{:.3}\t{:.3}\t{:.3}\t{:.3}\t{}",
            r.grammar,
            r.input,
            r.mode,
            r.states,
            r.rules,
            r.tokens,
            r.median_us,
            r.mean_us,
            r.p95_us,
            r.min_us,
            r.throughput_mtok_s,
            peak
        );
    }
    out
}

/// Parse benchmark records from TSV text.
pub fn from_tsv(content: &str) -> Result<Vec<BenchRecord>, String> {
    let mut records = Vec::new();
    let mut saw_header = false;

    for (line_no, raw_line) in content.lines().enumerate() {
        let line = raw_line.trim();
        if line.is_empty() || line.starts_with('#') {
            continue;
        }
        if !saw_header {
            if line != TSV_HEADER {
                return Err(format!(
                    "Invalid TSV header on line {}: expected `{TSV_HEADER}`, got `{line}`",
                    line_no + 1
                ));
            }
            saw_header = true;
            continue;
        }

        let cols: Vec<&str> = line.split('\t').collect();
        if cols.len() != 12 {
            return Err(format!(
                "Invalid column count on line {}: expected 12, got {}",
                line_no + 1,
                cols.len()
            ));
        }

        let parse_usize = |idx: usize, name: &str| -> Result<usize, String> {
            cols[idx]
                .parse::<usize>()
                .map_err(|e| format!("Line {} invalid {name} `{}`: {e}", line_no + 1, cols[idx]))
        };
        let parse_f64 = |idx: usize, name: &str| -> Result<f64, String> {
            cols[idx]
                .parse::<f64>()
                .map_err(|e| format!("Line {} invalid {name} `{}`: {e}", line_no + 1, cols[idx]))
        };

        let peak_stack = if cols[11] == "-" {
            None
        } else {
            Some(parse_usize(11, "peak_stack")?)
        };

        records.push(BenchRecord {
            grammar: cols[0].to_string(),
            input: cols[1].to_string(),
            mode: cols[2].to_string(),
            states: parse_usize(3, "states")?,
            rules: parse_usize(4, "rules")?,
            tokens: parse_usize(5, "tokens")?,
            median_us: parse_f64(6, "median_us")?,
            mean_us: parse_f64(7, "mean_us")?,
            p95_us: parse_f64(8, "p95_us")?,
            min_us: parse_f64(9, "min_us")?,
            throughput_mtok_s: parse_f64(10, "throughput_mtok_s")?,
            peak_stack,
        });
    }

    if !saw_header {
        return Err("Missing TSV header".to_string());
    }
    Ok(records)
}

pub fn save_tsv(path: &Path, records: &[BenchRecord]) -> Result<(), String> {
    fs::write(path, to_tsv(records))
        .map_err(|e| format!("Failed to write `{}`: {e}", path.display()))
}

pub fn load_tsv(path: &Path) -> Result<Vec<BenchRecord>, String> {
    let content = fs::read_to_string(path)
        .map_err(|e| format!("Failed to read `{}`: {e}", path.display()))?;
    from_tsv(&content)
}

/// Format a standalone benchmark result table suitable for terminals and PR descriptions.
pub fn format_results_table(records: &[BenchRecord]) -> String {
    let headers = [
        "grammar", "input", "mode", "states", "rules", "tokens", "med_us", "mean_us", "p95_us",
        "min_us", "Mtok/s", "peak_stk",
    ];
    let right_align = [
        false, false, false, true, true, true, true, true, true, true, true, true,
    ];

    let rows: Vec<[String; 12]> = records
        .iter()
        .map(|r| {
            [
                r.grammar.clone(),
                r.input.clone(),
                r.mode.clone(),
                r.states.to_string(),
                r.rules.to_string(),
                r.tokens.to_string(),
                format!("{:.1}", r.median_us),
                format!("{:.1}", r.mean_us),
                format!("{:.1}", r.p95_us),
                format!("{:.1}", r.min_us),
                format!("{:.2}", r.throughput_mtok_s),
                r.peak_stack
                    .map(|v| v.to_string())
                    .unwrap_or_else(|| "-".to_string()),
            ]
        })
        .collect();

    render_aligned_table(&headers, &rows, &right_align)
}

/// Format a baseline-vs-current comparison table with delta columns and summary stats.
pub fn format_compare_table(baseline: &[BenchRecord], current: &[BenchRecord]) -> String {
    let base_map: BTreeMap<(String, String, String), &BenchRecord> =
        baseline.iter().map(|r| (r.key(), r)).collect();

    let headers = [
        "grammar", "input", "mode", "states", "Δstates", "base_med", "curr_med", "speedup", "Δ%",
        "Mtok/s", "peak_stk",
    ];
    let right_align = [
        false, false, false, true, true, true, true, true, true, true, true,
    ];

    let mut rows: Vec<[String; 11]> = Vec::with_capacity(current.len());
    let mut all_speedups: Vec<f64> = Vec::new();
    let mut mode_speedups: BTreeMap<String, Vec<f64>> = BTreeMap::new();
    let mut state_summary: BTreeMap<(String, String), (usize, usize)> = BTreeMap::new();

    for curr in current {
        let key = curr.key();
        let peak = curr
            .peak_stack
            .map(|v| v.to_string())
            .unwrap_or_else(|| "-".to_string());

        if let Some(base) = base_map.get(&key) {
            let d_states = curr.states as isize - base.states as isize;
            let d_states_str = if d_states > 0 {
                format!("+{d_states}")
            } else {
                format!("{d_states}")
            };

            let (speedup_str, delta_pct_str) = if base.median_us > 0.0 && curr.median_us > 0.0 {
                let speedup = base.median_us / curr.median_us;
                let delta_pct = ((curr.median_us - base.median_us) / base.median_us) * 100.0;
                all_speedups.push(speedup);
                mode_speedups
                    .entry(curr.mode.clone())
                    .or_default()
                    .push(speedup);
                (format!("{speedup:.2}x"), format!("{delta_pct:+.1}%"))
            } else {
                ("-".to_string(), "-".to_string())
            };

            let table_kind = if curr.mode == "det" { "det" } else { "glr" };
            state_summary.insert(
                (curr.grammar.clone(), table_kind.to_string()),
                (base.states, curr.states),
            );

            rows.push([
                curr.grammar.clone(),
                curr.input.clone(),
                curr.mode.clone(),
                curr.states.to_string(),
                d_states_str,
                format!("{:.1}", base.median_us),
                format!("{:.1}", curr.median_us),
                speedup_str,
                delta_pct_str,
                format!("{:.2}", curr.throughput_mtok_s),
                peak,
            ]);
        } else {
            rows.push([
                curr.grammar.clone(),
                curr.input.clone(),
                curr.mode.clone(),
                curr.states.to_string(),
                "new".to_string(),
                "-".to_string(),
                format!("{:.1}", curr.median_us),
                "-".to_string(),
                "-".to_string(),
                format!("{:.2}", curr.throughput_mtok_s),
                peak,
            ]);
        }
    }

    let mut out = render_aligned_table(&headers, &rows, &right_align);

    if !all_speedups.is_empty() {
        let _ = writeln!(out);
        let _ = writeln!(
            out,
            "Summary ({} matched cases): geomean speedup = {:.3}x",
            all_speedups.len(),
            geomean(&all_speedups)
        );
        for (mode, vals) in &mode_speedups {
            let _ = writeln!(
                out,
                "  mode {:<7}: geomean speedup = {:.3}x ({} cases)",
                mode,
                geomean(vals),
                vals.len()
            );
        }
        if !state_summary.is_empty() {
            let _ = writeln!(out, "Table states (baseline -> current):");
            for ((grammar, kind), (b_states, c_states)) in &state_summary {
                let diff = *c_states as isize - *b_states as isize;
                let _ = writeln!(
                    out,
                    "  {grammar} ({kind}): {b_states} -> {c_states} ({diff:+})"
                );
            }
        }
    }

    out
}

fn geomean(vals: &[f64]) -> f64 {
    if vals.is_empty() {
        return 1.0;
    }
    let mean_ln = vals.iter().map(|v| v.ln()).sum::<f64>() / vals.len() as f64;
    mean_ln.exp()
}

fn display_width(s: &str) -> usize {
    s.chars().count()
}

fn render_aligned_table<const N: usize>(
    headers: &[&str; N],
    rows: &[[String; N]],
    right_align: &[bool; N],
) -> String {
    let mut widths = [0usize; N];
    for i in 0..N {
        widths[i] = display_width(headers[i]);
    }
    for row in rows {
        for i in 0..N {
            widths[i] = widths[i].max(display_width(&row[i]));
        }
    }

    let mut out = String::new();
    write_row(&mut out, headers, &widths, right_align);
    for (i, w) in widths.iter().enumerate() {
        if i > 0 {
            out.push_str("  ");
        }
        for _ in 0..*w {
            out.push('-');
        }
    }
    out.push('\n');

    for row in rows {
        let refs: [&str; N] = std::array::from_fn(|i| row[i].as_str());
        write_row(&mut out, &refs, &widths, right_align);
    }
    out
}

fn write_row<const N: usize>(
    out: &mut String,
    cols: &[&str; N],
    widths: &[usize; N],
    right_align: &[bool; N],
) {
    for i in 0..N {
        if i > 0 {
            out.push_str("  ");
        }
        let pad = widths[i].saturating_sub(display_width(cols[i]));
        if right_align[i] {
            for _ in 0..pad {
                out.push(' ');
            }
            out.push_str(cols[i]);
        } else {
            out.push_str(cols[i]);
            for _ in 0..pad {
                out.push(' ');
            }
        }
    }
    out.push('\n');
}
