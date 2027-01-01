//! Compare collection on/off and stream the ordinary output for comparison
//! with a pre-change run. Include the path, mode and byte length in the hash.
use rusty_lr_parser::grammar::Grammar;
use serde_json::json;
use std::io::{self, Write};

fn main() -> io::Result<()> {
    let mut args = std::env::args().skip(1);
    let mut evidence = io::BufWriter::new(std::fs::File::create(
        args.next().expect("expected evidence path"),
    )?);
    let mut paths: Vec<_> = args.collect();
    paths.sort();
    assert!(!paths.is_empty(), "expected grammar paths");
    let mut out = io::BufWriter::new(io::stdout().lock());
    let mut cases = 0;
    let mut entries = 0;
    for path in paths {
        let source = std::fs::read_to_string(&path)?;
        let rules = source.split_once("%%").unwrap().1;
        let input = Grammar::parse_args(rules.parse().unwrap()).unwrap();
        for mode in ["balanced", "none", "speed", "size"] {
            let mut args = input.clone();
            args.optimization = mode.parse().unwrap();
            let mut g = Grammar::from_grammar_args(args).unwrap();
            g.optimize(25);
            g.builder = g.create_builder().unwrap();
            g.build_grammar();
            let code = g.emit_compiletime().to_string();
            let (observed, stack) = g.emit_compiletime_with_stack_plans();
            assert!(observed.to_string() == code, "{path} at {mode}");
            cases += 1;
            entries += stack["entries"].as_array().unwrap().len();
            // Keep empty collections so a missing plan is still observable.
            let record = json!({
                "path": path, "mode": mode, "stack": stack, "header": g.certificate_header(),
                "table": g.certificate_table_source()["states"]
            });
            writeln!(evidence, "{record}")?;
            writeln!(out, "{path} {mode} {}", code.len())?;
            out.write_all(code.as_bytes())?;
        }
    }
    evidence.flush()?;
    eprintln!("Matched {cases} emissions, collected {entries} plans");
    out.flush()
}
