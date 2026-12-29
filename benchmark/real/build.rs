use rusty_lr::build::Builder;
use std::{env, fs, path::Path};

fn generate(file: &Path, out: &Path) {
    let output = Builder::new()
        .file(file.to_str().unwrap())
        .note_conflicts(false)
        .note_conflicts_resolving(false)
        .note_optimization(false)
        .note_backtrace(false)
        .build_impl()
        .unwrap();
    let grammar = output.grammar;
    let mut rr = 0;
    let mut shared = 0;
    for state in &grammar.states {
        for (_, rules) in &state.reduce_map {
            if rules.len() < 2 {
                continue;
            }
            rr += 1;
            // Match Grammar::has_shared_reductions, including cells with a shift.
            let shape = |id: &usize| {
                let rule = &grammar.builder.rules[*id].rule;
                (rule.lhs, rule.rhs.len())
            };
            let first = shape(&rules[0]);
            if rules[1..].iter().all(|id| shape(id) == first) {
                shared += 1;
            }
        }
    }
    fs::write(
        out,
        format!(
            "{} {}\npub const TABLE: (usize, usize, usize) = ({}, {rr}, {shared});",
            output.user_stream,
            output.generated_stream,
            grammar.states.len()
        ),
    )
    .unwrap();
}

fn main() {
    let out = env::var_os("OUT_DIR").unwrap();
    let out = Path::new(&out);
    for (name, path) in [
        ("preprocess", "sources/c/src/preprocess"),
        ("ast", "sources/c/src/ast"),
        ("lua", "sources/lua/parser/src"),
    ] {
        let file = Path::new(path).join("parser.rustylr");
        println!("cargo::rerun-if-changed={}", file.display());
        generate(&file, &out.join(format!("{name}.rs")));
    }

    // Keep the original Lua context unchanged for the corpus. Compare empty
    // and populated vectors using the same second context and tables.
    let lua = fs::read_to_string("sources/lua/parser/src/parser.rustylr").unwrap();
    let payload = out.join("payload.rustylr");
    fs::write(&payload, lua.replacen("%%", "%%\n%userdata Vec<u8>;", 1)).unwrap();
    generate(&payload, &out.join("payload.rs"));
}
