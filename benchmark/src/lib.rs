pub mod harness;
pub mod inputs;
pub mod parsers;
pub mod storage;
pub mod tokens;

#[cfg(test)]
mod tests {
    use crate::harness::{CliConfig, ModeFilter, list_cases, parse_args, verify_all_grammars};
    use crate::storage::{
        BenchRecord, format_compare_table, format_results_table, from_tsv, to_tsv,
    };

    #[test]
    fn all_grammars_and_inputs_match_across_modes() {
        verify_all_grammars();
    }

    #[test]
    fn dangling_else_cases_match_the_listing() {
        let cfg =
            parse_args(["--warmup", "0", "--iters", "1", "--filter", "dangling_else"]).unwrap();
        let rows = crate::harness::run_benchmarks(&cfg);
        let ids = rows
            .iter()
            .map(|row| format!("{}/{}/{}", row.grammar, row.input, row.mode))
            .collect::<Vec<_>>();
        assert_eq!(ids, list_cases(&cfg));
        assert_eq!(rows.len(), 4);
        for (pair, depth) in rows.chunks_exact(2).zip([64, 128]) {
            assert_eq!(pair[0].mode, "glr-dfs");
            assert_eq!(pair[1].mode, "glr-dfs-all");
            for row in pair {
                assert_eq!(row.input, format!("nested_{depth}"));
                assert_eq!(row.tokens, depth + 3);
                assert!(row.peak_stack.is_some_and(|peak| peak > 0));
            }
        }
    }

    #[test]
    fn tsv_roundtrip_and_compare_formatting() {
        let baseline = vec![
            BenchRecord {
                grammar: "json".to_string(),
                input: "small_compact".to_string(),
                mode: "glr-dfs".to_string(),
                states: 120,
                rules: 45,
                tokens: 180,
                median_us: 10.0,
                mean_us: 10.5,
                p95_us: 12.0,
                min_us: 9.5,
                throughput_mtok_s: 18.0,
                peak_stack: Some(14),
            },
            BenchRecord {
                grammar: "ambiguous_glr".to_string(),
                input: "ambig_expr_small".to_string(),
                mode: "glr-dfs-all".to_string(),
                states: 24,
                rules: 10,
                tokens: 12,
                median_us: 50.0,
                mean_us: 52.0,
                p95_us: 58.0,
                min_us: 48.0,
                throughput_mtok_s: 0.24,
                peak_stack: None,
            },
        ];

        let encoded = to_tsv(&baseline);
        let decoded = from_tsv(&encoded).expect("TSV round-trip should succeed");
        assert_eq!(decoded, baseline);

        let mut current = baseline.clone();
        current[0].states = 100;
        current[0].median_us = 8.0;
        current[0].throughput_mtok_s = 22.5;
        current[1].median_us = 50.0;

        let table = format_results_table(&current);
        assert!(table.contains("small_compact"));
        assert!(table.contains("peak_stk"));

        let cmp = format_compare_table(&baseline, &current);
        assert!(cmp.contains("base_med"));
        assert!(cmp.contains("curr_med"));
        assert!(cmp.contains("speedup"));
        assert!(cmp.contains("Δstates"));
        assert!(cmp.contains("-20"));
        assert!(cmp.contains("1.25x"));
        assert!(cmp.contains("-20.0%"));
        assert!(cmp.contains("geomean speedup"));

        // Older results can contain capped prefixes under the same case name.
        current[0].tokens += 1;
        let mismatched = format_compare_table(&baseline, &current);
        assert!(!mismatched.contains("1.25x"));
        assert!(mismatched.contains("token mismatch"));
        assert!(mismatched.contains("-20"));
    }

    #[test]
    fn cli_arg_parsing_and_filtering() {
        let cfg = parse_args([
            "--quick",
            "--mode",
            "dfs",
            "--filter",
            "json",
            "--save",
            "/tmp/out.tsv",
        ])
        .expect("CLI args should parse");
        assert_eq!(
            cfg,
            CliConfig {
                iters: 5,
                warmup: 1,
                filter: Some("json".to_string()),
                mode: ModeFilter::First,
                save: Some("/tmp/out.tsv".into()),
                compare: None,
                list: false,
                help: false,
            }
        );

        let listed = list_cases(&cfg);
        assert_eq!(listed.len(), 5);
        assert!(
            listed
                .iter()
                .all(|c| c.starts_with("json/") && c.ends_with("/glr-dfs"))
        );

        let enumerate = parse_args(["--mode", "enumerate", "--filter", "json"]).unwrap();
        let all = list_cases(&enumerate);
        assert_eq!(all.len(), listed.len());
        assert!(all.iter().all(|id| id.ends_with("/glr-dfs-all")));
        assert!(parse_args(["--iters", "0"]).is_err());
        assert!(parse_args(["--mode", "det"]).is_err());
        assert!(parse_args(["--mode", "invalid"]).is_err());
        assert!(parse_args(["--unknown"]).is_err());
    }
}
