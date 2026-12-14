use rusty_lr::build::Builder;

fn build_grammar(grammar_path: &str, out_name: &str, glr: bool) {
    let out_dir = std::env::var("OUT_DIR").expect("OUT_DIR not set");
    let out_path = format!("{out_dir}/{out_name}");
    Builder::new()
        .file(grammar_path)
        .glr(glr)
        .note_conflicts(false)
        .note_conflicts_resolving(false)
        .note_optimization(false)
        .note_backtrace(false)
        .build(&out_path);
}

fn main() {
    let det_and_glr = [
        ("grammars/json.rustylr", "json"),
        ("grammars/calc_u8.rustylr", "calc_u8"),
        ("grammars/token_lang.rustylr", "token_lang"),
        ("grammars/repetition_stress.rustylr", "repetition_stress"),
    ];

    for (path, stem) in det_and_glr {
        println!("cargo::rerun-if-changed={path}");
        build_grammar(path, &format!("{stem}_det.rs"), false);
        build_grammar(path, &format!("{stem}_glr.rs"), true);
    }

    let glr_only = "grammars/ambiguous_glr.rustylr";
    println!("cargo::rerun-if-changed={glr_only}");
    build_grammar(glr_only, "ambiguous_glr.rs", true);
}
