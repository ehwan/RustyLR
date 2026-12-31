use std::{env, fmt::Write, fs, path::PathBuf};

use rusty_lr_buildscript::{Builder, Optimization, TableLayout};

#[path = "src/grammar.rs"]
mod grammar;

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
        None => grammar::source(seed),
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
                    .require_verification(true)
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
