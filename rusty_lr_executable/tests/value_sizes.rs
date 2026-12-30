use std::fs;
use std::path::Path;
use std::process::Command;

#[test]
fn value_sizes_is_a_generation_option() {
    let dir = tempfile::tempdir().unwrap();
    fs::write(
        dir.path().join("input.rustylr"),
        "%%\n%tokentype char; %start S; S: 'a';",
    )
    .unwrap();
    let run = |args: &[&str]| {
        Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(dir.path())
            .args(args)
            .output()
            .unwrap()
            .status
            .code()
    };
    let path = dir.path().join("out.tab.rs");
    assert_eq!(run(&["input.rustylr"]), Some(0));
    let plain = fs::read_to_string(&path).unwrap();
    assert!(!plain.contains("value_sizes"));
    assert_eq!(run(&["--value-sizes", "--check", "input.rustylr"]), Some(1));
    assert_eq!(fs::read_to_string(&path).unwrap(), plain);
    assert_eq!(run(&["--value-sizes", "input.rustylr"]), Some(0));
    let report = fs::read_to_string(&path).unwrap();
    assert!(report.contains("fn value_sizes()"));
    assert_eq!(run(&["--check", "--value-sizes", "input.rustylr"]), Some(0));
    assert_eq!(
        run(&[
            "--check",
            "--value-sizes",
            "--explain-optimization",
            "input.rustylr"
        ]),
        Some(0)
    );
    assert_eq!(run(&["--check", "input.rustylr"]), Some(1));
    for args in [
        &["--value-sizes"][..],
        &["--value-sizes", "--analyze", "input.rustylr"],
        &["--value-sizes", "--save-conflicts", "file", "input.rustylr"],
        &[
            "--value-sizes",
            "--check-conflicts",
            "file",
            "--track-ambiguity",
            "input.rustylr",
        ],
    ] {
        assert_eq!(run(args), Some(2), "{args:?}");
    }
    assert_eq!(fs::read_to_string(path).unwrap(), report);
}

#[test]
fn measure_generated_values_on_the_target() {
    // Compile the actual CLI output against the local no_std runtime. A private
    // target directory keeps this independent of the outer Cargo build.
    let dir = tempfile::tempdir().unwrap();
    let root = dir.path();
    let runtime = Path::new(env!("CARGO_MANIFEST_DIR")).join("../rusty_lr");
    fs::write(
        root.join("Cargo.toml"),
        format!(
            r#"
[workspace]
[package]
name = "value_sizes"
version = "0.0.0"
edition = "2024"
[lib]
path = "lib.rs"
[dependencies]
rusty_lr = {{ path = {runtime:?}, default-features = false }}
"#
        ),
    )
    .unwrap();
    let generate = |name: &str, input: &str| {
        fs::write(root.join("input.rustylr"), input).unwrap();
        let output = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(root)
            .args(["--value-sizes", "input.rustylr", &format!("{name}.rs")])
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
    };
    let grammar = "%%
%tokentype char;
%start S;
S(usize): a=Big b=Other v='c'+ { a[0] as usize + b[0] as usize + v.len() };
Big([u8; 256]): 'a' 'a' { [1; 256] };
Other([u8; 256]): 'b' 'b' { [2; 256] };
";
    generate("inline", grammar);
    generate("boxed", &grammar.replace("([u8;", "(box [u8;"));
    generate("empty", "%%\n%tokentype char; %start S; S: 'a';");
    generate(
        "columns",
        "%%
%optimize speed;
%tokentype box u8;
%start Expr;
%start Digit;
%start Width;
%left b'+';
Expr([u64; 12]): b'x' { [1; 12] } | l=Expr b'+' r=Expr { [l[0]+r[0]; 12] };
Digit(box u8): ch=[b'0'-b'9'] { ch };
Width(usize): ds=Digit+ { ds.len() };
",
    );
    fs::write(
        root.join("lib.rs"),
        r#"#![no_std]
extern crate alloc;
extern crate std;
use alloc::boxed::Box;
use alloc::string::ToString;
use core::alloc::Layout;
use std::alloc::System;
mod inline;
mod boxed;
mod columns;
mod empty;

const BYTES: usize = inline::Parser::value_sizes().slot.size();

#[test]
fn layouts() {
    assert!(empty::Parser::value_sizes().variants.is_empty());
    let split = columns::Parser::value_sizes();
    assert!(split.typed_stack);
    assert!(split.to_string().contains("separate typed columns"));
    assert!(split.variants.iter().any(|v| v.is_boxed && v.symbols == ["%tokentype", "Digit"]));
    assert!(split.variants.iter().any(|v| v.ty == "usize" && v.symbols == ["Digit+", "Width"]));

    let before = inline::Parser::value_sizes();
    assert_eq!(BYTES, size_of::<inline::Data>());
    assert_eq!(before.slot.align(), align_of::<inline::Data>());
    let big = before.variants.iter().find(|v| v.symbols.contains(&"Big")).unwrap();
    assert_eq!(big.symbols, ["Big", "Other"]);
    assert!(!big.is_boxed);
    assert_eq!(big.stored(), Layout::new::<[u8; 256]>());
    assert_eq!(big.with_box, Layout::new::<Box<[u8; 256]>>());
    assert!(before.to_string().lines().nth(2).unwrap().contains("Big, Other"));
    assert!(before.variants.iter().any(|v| v.symbols == ["'c'+"]));

    let after = boxed::Parser::value_sizes();
    assert_eq!(after.slot, Layout::new::<boxed::Data>());
    assert!(after.slot.size() < BYTES);
    let custom = boxed::Parser::value_sizes_in::<&System>();
    assert_eq!(custom.slot, Layout::new::<boxed::__Data<&System>>());
    let small = custom.variants.iter().find(|v| v.is_boxed).unwrap();
    assert_eq!(small.inline, big.inline);
    assert_eq!(small.stored(), Layout::new::<Box<[u8; 256], &System>>());
    assert_eq!(inline::SContext::new(()).parse("aabbcc").unwrap().0, 5);
    assert_eq!(boxed::SContext::new_in((), &System).parse("aabbcc").unwrap().0, 5);
}
"#,
    )
    .unwrap();
    let output = Command::new(env!("CARGO"))
        .current_dir(root)
        .env("CARGO_TARGET_DIR", root.join("target"))
        .args(["test", "--offline", "--lib"])
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
}
