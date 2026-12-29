use std::{env, fmt::Write, fs, path::PathBuf, process::Command};

fn run(cmd: &mut Command) {
    assert!(cmd.status().unwrap().success(), "{cmd:?}");
}

fn main() {
    println!("cargo:rustc-check-cfg=cfg(bison_comparison)");
    println!("cargo:rustc-cfg=bison_comparison");
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let mut bindings = String::new();
    let mut archive = Command::new("ar");
    archive.arg("crs").arg(out.join("libparsers.a"));
    println!("cargo:rerun-if-changed=../grammars");
    for file in [
        "input.h",
        "parse.h",
        "alternatives.h",
        "ast.h",
        "trees.h",
        "build.rs",
    ] {
        println!("cargo:rerun-if-changed={file}");
    }
    println!("cargo:rerun-if-env-changed=CC");
    println!("cargo:rerun-if-env-changed=BISON_GLR");
    let force_glr = env::var_os("BISON_GLR").is_some();
    for name in [
        "json",
        "calc_u8",
        "calc_range_loc",
        "token_lang",
        "repetition_stress",
        "large_dsl_sparse",
        "error_recovery",
        "deep_reduce_chain",
        "ambiguous_glr",
        "c_ambig_glr",
        "ast_lang",
    ] {
        let path = format!("../grammars/{name}.rustylr");
        let speed = cfg!(feature = "speed");
        rusty_lr::build::Builder::new()
            .file(&path)
            .optimization(if speed {
                rusty_lr::build::Optimization::Speed
            } else {
                rusty_lr::build::Optimization::Balanced
            })
            .note_conflicts(false)
            .note_conflicts_resolving(false)
            .note_optimization(false)
            .note_backtrace(false)
            .build(out.join(format!("{name}.rs")).to_str().unwrap());
        let grammar = fs::read_to_string(path).unwrap();
        let mut source = String::new();
        if force_glr && !name.ends_with("_glr") {
            source.push_str("%glr-parser\n");
        }
        let mut arms = String::new();
        let mut ty = "";
        // Give Bison and the untimed Rust adapter the same explicit token numbers.
        for (index, token) in grammar
            .lines()
            .filter_map(|line| line.strip_prefix("%token "))
            .enumerate()
        {
            let mut parts = token.trim_end_matches(';').split_whitespace();
            let symbol = parts.next().unwrap();
            let pattern = parts.next().unwrap();
            ty = pattern.split_once("::").unwrap().0;
            let code = 258 + index;
            writeln!(source, "%token {symbol} {code}").unwrap();
            let value = if pattern.ends_with("(_)") {
                if matches!(name, "c_ambig_glr" | "ast_lang")
                    && matches!(symbol, "ident" | "str_lit")
                {
                    "strings.push(std::ffi::CString::new(v.as_str()).unwrap()); strings.last().unwrap().as_ptr() as u64"
                } else {
                    "*v as u64"
                }
            } else {
                "0"
            };
            writeln!(
                arms,
                "{} => Token({code}, {{ {value} }}),",
                pattern.replace("(_)", "(v)")
            )
            .unwrap();
        }
        if !arms.is_empty() {
            writeln!(
                bindings,
                r#"
                #[allow(unused_variables, unused_braces)]
                impl Encode for {ty} {{
                    fn encode(&self, strings: &mut Vec<std::ffi::CString>) -> Token {{
                        match self {{ {arms} }}
                    }}
                }}"#
            )
            .unwrap();
        }
        writeln!(bindings, r#"
            unsafe extern "C" {{
                pub(super) fn {name}(data: *const u8, len: usize, results: *mut u64, capacity: usize, strict: bool) -> usize;
                pub(super) fn {name}_states() -> usize;
            }}"#).unwrap();
        if ty.is_empty() {
            source.push_str("%code top {\n#define BYTES 1\n}\n");
        }
        if name == "calc_range_loc" {
            source.push_str("%locations\n%initial-action { @$.first_column = @$.last_column = 0; }\n%code top {\n#define TRACK 1\n}\n");
        }
        source.push_str("%code top {\n#include <stdint.h>\n#ifdef BYTES\nstatic int classify(unsigned);\n#endif\n}\n%define api.value.type {uint64_t}\n%code {\n#include \"input.h\"\n}\n");
        let file = if name == "calc_range_loc" {
            "calc_u8"
        } else {
            name
        };
        println!("cargo:rerun-if-changed={file}.y");
        source.push_str(&fs::read_to_string(format!("{file}.y")).unwrap());
        writeln!(
            source,
            "\n%%\n#define ENTRY {name}\n#define STATES {name}_states\n#include \"parse.h\""
        )
        .unwrap();
        if name == "calc_range_loc" {
            source = source.replace("/* span */", "$$ += @$.last_column - @$.first_column;");
        }
        let y = out.join(format!("{name}.y"));
        let c = y.with_extension("c");
        let obj = y.with_extension("o");
        fs::write(&y, source).unwrap();
        run(Command::new("bison")
            .arg("-Werror=conflicts-sr")
            .arg("-Werror=conflicts-rr")
            .arg("-p")
            .arg(format!("b_{name}_"))
            .arg("-o")
            .arg(&c)
            .arg(&y));
        run(Command::new(env::var("CC").unwrap_or("gcc".into()))
            .args(["-O3", "-std=c11", "-I.", "-c"])
            .arg(&c)
            .arg("-o")
            .arg(&obj));
        archive.arg(obj);
    }
    run(&mut archive);
    fs::write(out.join("bindings.rs"), bindings).unwrap();
    println!("cargo:rustc-link-search=native={}", out.display());
    println!("cargo:rustc-link-lib=static=parsers");
}
