//! Export the same symbolic rows the generator hands to table encoding.
use rusty_lr_parser::grammar::Grammar;
use serde_json::json;

fn main() {
    let mut files = std::env::args().skip(1).peekable();
    let emit = files.next_if_eq("--emit").is_some();
    let verified = files.next_if_eq("--verified").is_some();
    for file in files {
        let text = std::fs::read_to_string(&file).unwrap();
        let body = text.trim_start().strip_prefix("%%").expect("no prelude");
        let args = Grammar::parse_args(body.parse().unwrap()).unwrap();
        assert!(args.error_recovered.is_empty());
        Grammar::arg_check_error(&args).unwrap();
        let mut g = Grammar::from_grammar_args(args).unwrap();
        if verified {
            g.prepare_verification(true).unwrap();
        }
        g.optimize(25);
        g.builder = g.create_builder().unwrap();
        g.build_grammar();
        assert!(g.render_conflict_errors().is_empty());

        let source = g.certificate_table_source();
        if !emit && !verified {
            println!("{source}");
            continue;
        }
        let rust = g.emit_compiletime().to_string();
        let records = if verified {
            let text = g.verify_emission().unwrap().unwrap();
            if !emit {
                println!("{text}");
                continue;
            }
            Some(serde_json::from_str::<serde_json::Value>(&text).unwrap())
        } else {
            None
        };
        let names: Vec<_> = (0..g.terminal_classes.len())
            .map(|i| g.class_pretty_name_list(rusty_lr::TerminalSymbol::Terminal(i), 5))
            .collect();
        let reports = g.render_build_conflicts(true).len();
        let packing = g.certificate_packing();
        println!(
            "{}",
            json!({ "source": source, "names": names, "reports": reports, "rust": rust,
                "packing": packing, "records": records })
        );
    }
}
