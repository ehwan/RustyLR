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
        ("grammars/calc_range_loc.rustylr", "calc_range_loc"),
        ("grammars/token_lang.rustylr", "token_lang"),
        ("grammars/repetition_stress.rustylr", "repetition_stress"),
        ("grammars/ast_lang.rustylr", "ast_lang"),
        ("grammars/large_dsl_sparse.rustylr", "large_dsl_sparse"),
        ("grammars/error_recovery.rustylr", "error_recovery"),
        ("grammars/deep_reduce_chain.rustylr", "deep_reduce_chain"),
    ];

    for (path, stem) in det_and_glr {
        println!("cargo::rerun-if-changed={path}");
        build_grammar(path, &format!("{stem}_det.rs"), false);
        build_grammar(path, &format!("{stem}_glr.rs"), true);
    }

    let glr_only = [
        ("grammars/ambiguous_glr.rustylr", "ambiguous_glr.rs"),
        ("grammars/c_ambig_glr.rustylr", "c_ambig_glr.rs"),
    ];
    for (path, out_name) in glr_only {
        println!("cargo::rerun-if-changed={path}");
        build_grammar(path, out_name, true);
    }
}
