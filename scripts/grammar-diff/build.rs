use std::{env, fmt::Write, fs, path::PathBuf};

use rusty_lr_buildscript::{Builder, Optimization, TableLayout};

#[path = "src/grammar.rs"]
mod grammar;
use grammar::{Production, Symbol};

impl std::fmt::Display for Symbol {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Terminal(ch) => write!(f, "'{ch}'"),
            Self::Nonterminal(i) => write!(f, "N{i}"),
        }
    }
}

fn grammar(seed: u64) -> String {
    let mut source = String::from(
        r#"%%
%tokentype char;
%start Root;
%userdata crate::Actions;
%location std::ops::Range<usize>;
%error &'static str;

Root(String)
    : N4 { N4 }
    | Left N4 { N4 }
    | Right N4 { N4 }
    | Reject N4 { N4 }
    | '(' N4 ')' { data.push((4, @$.clone())); N4 }
    | '(' error ')' { data.push((5, @error)); String::new() }
    ;
Reject: ['x' 'y'] { data.push((1, @$.clone())); if true { return Err("rejected"); } };
Left: 'x' { data.push((2, @$.clone())); };
Right: 'x' { data.push((3, @$.clone())); };
N0(String): ch=['a' 'β'] { data.push((0, @$.clone())); ch.to_string() };
"#,
    );

    for (i, [first, second]) in (1..).zip(grammar::levels(seed)) {
        for (prefix, production, action, suffix) in [
            (format!("N{i}(String):"), first, 2 * i + 4, ""),
            ("    |".into(), second, 2 * i + 5, ";"),
        ] {
            let (rhs, value) = match production {
                Production::Empty => (String::new(), "String::new()"),
                Production::One(x @ Symbol::Terminal(_)) => (format!("x={x}"), "x.to_string()"),
                Production::One(x) => (format!("x={x}"), "x"),
                Production::Pair(x, y) => (format!("x={x} y={y}"), r#"format!("{}{}", x, y)"#),
            };
            writeln!(
                source,
                "{prefix} {rhs} {{ data.push(({action}, @$.clone())); {value} }}{suffix}"
            )
            .unwrap();
        }
    }
    source
}

fn main() {
    println!("cargo::rerun-if-env-changed=GRAMMAR_SEED");
    println!("cargo::rerun-if-changed=build.rs");
    println!("cargo::rerun-if-changed=src/grammar.rs");
    let seed = env::var("GRAMMAR_SEED")
        .unwrap_or_else(|_| "42".into())
        .parse::<u64>()
        .unwrap();
    println!("cargo::rustc-env=GRAMMAR_SEED={seed}");
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let input = out.join("grammar.rustylr");
    println!("cargo::rerun-if-env-changed=GRAMMAR_DIFF_FILE");
    let source = match env::var_os("GRAMMAR_DIFF_FILE") {
        Some(path) => {
            let path = PathBuf::from(path);
            println!("cargo::rerun-if-changed={}", path.display());
            fs::read_to_string(path).unwrap()
        }
        None => grammar(seed),
    };
    fs::write(&input, &source).unwrap();
    eprintln!("GRAMMAR_SEED={seed}\n{source}");

    println!("cargo::rerun-if-changed=tests/token_order.rustylr");
    let mut matrix = String::from("[\n");
    for level in [
        Optimization::None,
        Optimization::Balanced,
        Optimization::Speed,
        Optimization::Size,
    ] {
        for layout in [TableLayout::Sparse, TableLayout::Dense] {
            let name = format!("{level:?}_{layout:?}").to_lowercase();
            eprintln!("Generating {name}");
            for (file, prefix) in [
                (input.to_str().unwrap(), ""),
                ("tests/token_order.rustylr", "tokens_"),
            ] {
                Builder::new()
                    .file(file)
                    .note_conflicts(false)
                    .optimization(level)
                    .layout(layout)
                    .build(out.join(format!("{prefix}{name}.rs")).to_str().unwrap());
            }
            writeln!(matrix, "parser!({name}),").unwrap();
        }
    }
    matrix.push(']');
    fs::write(out.join("matrix.rs"), matrix).unwrap();
}
