use std::{env, fmt::Write, fs, path::PathBuf};

use rusty_lr_buildscript::{Builder, Optimization, TableLayout};

fn grammar(mut seed: u64) -> String {
    // Use a fixed sequence across architectures and Rust versions.
    let mut pick = |n: u64| {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        (seed >> 32) % n
    };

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

    // Every edge points to an earlier nonterminal. Keep a path through
    // every level and add at most one character per level on either path.
    for i in 1..=4 {
        let prev = i - 1;
        let other = pick(i);
        let ch = if pick(2) == 0 { 'a' } else { 'β' };
        let concat = r#"format!("{}{}", x, y)"#;
        let first = match pick(3) {
            0 => format!("x=N{prev} y=N0"),
            1 => format!("x=N0 y=N{prev}"),
            _ => format!("x=N{prev} y='{ch}'"),
        };
        let second = match pick(4) {
            0 => ("".to_owned(), "String::new()"),
            1 => (format!("x=N{other}"), "x"),
            2 => (format!("x='{ch}' y=N{other}"), concat),
            _ => (format!("x='{ch}'"), "x.to_string()"),
        };
        for (prefix, rhs, action, value, suffix) in [
            (format!("N{i}(String):"), first, 2 * i + 4, concat, ""),
            ("    |".into(), second.0, 2 * i + 5, second.1, ";"),
        ] {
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
            Builder::new()
                .file(input.to_str().unwrap())
                .note_conflicts(false)
                .optimization(level)
                .layout(layout)
                .build(out.join(format!("{name}.rs")).to_str().unwrap());
            writeln!(matrix, "parser!({name}),").unwrap();
        }
    }
    matrix.push(']');
    fs::write(out.join("matrix.rs"), matrix).unwrap();
}
