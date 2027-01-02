use rusty_lr_parser::grammar::Grammar;
use std::{env, fs, path::PathBuf};

// Emit the Rust and the input to table encoding from the very same Grammar.
// Bad is the only rejecting nonterminal. Every reduction of Bad rejects.
fn fixture(name: &str, rules: &str) {
    let input = format!(
        "%tokentype char; %location std::ops::Range<usize>; %error &'static str; %start S; {rules}"
    );
    let mut args = Grammar::parse_args(input.parse().unwrap()).unwrap();
    // Exercise a sparse terminal append as well as the dense chain rows.
    if name == "fold" {
        args.layout = rusty_lr_parser::TableLayout::Sparse;
    }
    Grammar::arg_check_error(&args).unwrap();
    assert!(args.error_recovered.is_empty(), "{name}");
    let mut g = Grammar::from_grammar_args(args).unwrap();
    g.prepare_verification(true).unwrap();
    g.optimize(15);
    g.builder = g.create_builder().unwrap();
    g.build_grammar();
    let bad = g.nonterminals_index.get("Bad");
    let table = g.certificate_table_source();
    let code = g.emit_compiletime();
    let bytes = g
        .verify_emission()
        .unwrap_or_else(|e| panic!("certificate for {name} failed verification. {e}"))
        .expect("required certificate");
    let records: Vec<(String, serde_json::Value)> = serde_json::from_str(&bytes).unwrap();
    let (kind, encoding) = records.last().expect("empty certificate");
    assert_eq!(kind, "encoding", "{name}");
    assert_eq!(encoding["source"], table, "{name}");
    let payload = encoding.to_string();
    // Retain the pre-quotient rows from this exact certificate if present.
    let merge = records
        .into_iter()
        .find(|(kind, w)| kind == "table" && w["pass"] == "Merge")
        .map(|(_, witness)| witness);
    let merge = serde_json::to_string(&merge).unwrap();
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    fs::write(
        out.join(format!("{name}.rs")),
        format!(
            "pub const PAYLOAD: &str = {payload:?}; pub const BAD: Option<usize> = {bad:?};
             pub const MERGE: &str = {merge:?}; {code}"
        ),
    )
    .unwrap();
}

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-env-changed=RUSTYLR_VERIFY");
    // Replacing a verifier in place must invalidate the verified fixtures.
    if let Some(verifier) = env::var_os("RUSTYLR_VERIFY") {
        println!(
            "cargo:rerun-if-changed={}",
            PathBuf::from(verifier).display()
        );
    }
    println!("cargo:rerun-if-changed=../Main.lean");
    println!("cargo:rerun-if-changed=../RustyLR");
    fixture(
        "widened",
        r#"
        S((char,Option<$location>)): 'a' Bad 'd' { ('A', None) }
                           | 'b' Bad 'e' { ('B', None) }
                           | 'a' error 'e' { ('?', Some(@error)) };
        Bad: 'x' Bad { if true { return Err("bad"); } }
           | 'x' { if true { return Err("bad"); } };
    "#,
    );
    fixture(
        "survivor",
        r#"
        %optimize none;
        S((char,Option<$location>)): A 'b' 'x' { ('A', None) } | B 'b' 'y' { ('B', None) }
                           | error 'y' { ('?', Some(@error)) };
        A: 'a';
        B: 'a';
    "#,
    );
    fixture(
        "mixed",
        r#"
        %optimize none;
        S((char,Option<$location>)): A 'b' 'x' { ('A', None) } | B 'b' Bad ['x' 'y'] { ('B', None) }
                           | error 'y' { ('?', Some(@error)) };
        A: 'a';
        B: 'a';
        Bad(()): { if true { return Err("bad"); } };
    "#,
    );
    fixture(
        "nearest",
        r#"
        %optimize none;
        S((char,Option<$location>)): 'p' 'q' 'x' { ('X', None) }
                           | 'p' Gap error ';' { ('N', Some(@error)) }
                           | error '!' { ('F', Some(@error)) };
        Gap: ;
    "#,
    );
    fixture(
        "reject",
        r#"
        %optimize none;
        S((char,Option<$location>)): 'p' Bad error ';' { ('P', Some(@error)) }
                           | 'q' error Bad ';' { ('Q', Some(@error)) }
                           | 'q' error 'x' { ('X', Some(@error)) }
                           | error ';' { ('F', Some(@error)) };
        Bad(()): { if true { return Err("bad"); } };
    "#,
    );
    fixture(
        "nested",
        r#"
        %optimize none;
        S((char,Option<$location>)): A 'b' T { (T.0, T.1) } | B 'b' T { (T.0.to_ascii_lowercase(), T.1) };
        T((char,Option<$location>)): L error [';' 'x'] { ('L', Some(@error)) }
                           | R error [';' 'y'] { ('R', Some(@error)) }
                           | R error Bad 'x' { ('!', Some(@error)) };
        A: 'a';
        B: 'a';
        L: ;
        R: ;
        Bad(()): { if true { return Err("bad"); } };
    "#,
    );
    fixture(
        "end",
        r#"
        %optimize none;
        S((char,Option<$location>)): 'a' 'x' { ('X', None) } | 'a' error { ('?', Some(@error)) };
    "#,
    );
    fixture(
        "selective",
        r#"
        %optimize none;
        S((char,Option<$location>)): A 'b' 'x' { ('A', None) }
          | B 'b' Bad error ';' { ('!', Some(@error)) }
          | B 'b' Good error ';' { ('B', Some(@error)) }
          | C 'b' error ';' { ('C', Some(@error)) };
        A: 'a';
        B: 'a';
        C: 'a';
        Bad(()): { if true { return Err("bad"); } };
        Good: ;
    "#,
    );
    fixture(
        "optional",
        r#"
        S((char,Option<$location>)): E ';' { ('E', None) } | error ';' { ('?', Some(@error)) };
        E: 't' | '!' 't' | '!'?? E '&' E;
    "#,
    );
    // A deliberately different grammar forces the extra split before '!'.
    fixture(
        "split",
        r#"
        %optimize none;
        S((char,Option<$location>)): E ';' { ('E', None) } | error ';' { ('?', Some(@error)) };
        E: 't' | '!' 't' | Take '!' E '&' E | E '&' E;
        Take: ;
    "#,
    );
    fixture(
        "late",
        r#"
        %optimize none;
        S((char,Option<$location>)): Bad 'b' { ('!', None) } | A 'b' { ('A', None) }
          | B 'b' { ('B', None) } | C 'b' { ('C', None) } | 'a' 'b' { ('S', None) }
          | 'a' { ('L', None) } | 'a' { ('R', None) }
          | error ';' { ('?', Some(@error)) };
        Bad: 'a' { if true { return Err("bad"); } };
        A: 'a';
        B: 'a';
        C: 'a';
    "#,
    );
    fixture(
        "chain",
        r#"
        %optimize speed;
        S((char,Option<$location>)): A "xxxxxx" { ('A', None) } | B "xxxxxy" { ('B', None) }
          | Gap error ";;;" { ('G', Some(@error)) }
          | error ";;;" { ('?', Some(@error)) };
        A: 'p';
        B: 'p';
        Gap: ;
    "#,
    );
    fixture(
        "fold",
        r#"
        S((char,Option<$location>)): A $sep('x', ',', +) ';' { ('A', None) }
          | B $sep('x', ',', +) ';' { ('B', None) }
          | error ';' { ('?', Some(@error)) };
        A: 'p';
        B: 'p';
    "#,
    );
}
