use std::fs;
use std::path::Path;
use std::process::Command;

#[test]
fn ordinary_generation_includes_sizes_and_rejects_the_removed_flag() {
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
    let generated = fs::read_to_string(&path).unwrap();
    assert!(generated.contains("__rusty_lr_value_sizes!"));
    assert!(!generated.contains("pub mod value_sizes"));
    assert_eq!(run(&["--check", "input.rustylr"]), Some(0));
    assert_eq!(run(&["--value-sizes", "input.rustylr"]), Some(2));
    assert_eq!(fs::read_to_string(path).unwrap(), generated);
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
            .args(["input.rustylr", &format!("{name}.rs")])
            .output()
            .unwrap();
        assert!(output.status.success(), "{output:?}");
    };
    let grammar = "pub mod value_sizes {}
%%
%tokentype char;
%start S;
S(usize): a=Big b=Other v='c'+ { a[0] as usize + b[0] as usize + v.len() };
Big([u8; 256]): 'a' 'a' { [1; 256] };
Other([u8; 256]): 'b' 'b' { [2; 256] };
";
    generate("inline", grammar);
    generate("boxed", &grammar.replace("([u8;", "(box [u8;"));
    // The call in this copy consumes the vector. The layout and the name
    // in the report must follow the same decision as the parser.
    let consuming = "trait Score { fn len(self) -> usize; }
impl<A: core::alloc::Allocator> Score for alloc::vec::Vec<char, A> {
    fn len(self) -> usize { 100 + alloc::vec::Vec::len(&self) }
}
";
    let optional = "%start Maybe;
Maybe(usize): xs=('('! 'c'+ ')'!)? ';' { xs.map_or(0usize, |v| v.len()) };
";
    generate("consuming", &format!("{consuming}{grammar}{optional}"));
    generate("empty", "%%\n%tokentype char; %start S; S: 'a';");
    generate(
        "columns",
        "%%
%optimize speed;
%tokentype box u8;
%start Expr;
%start Digit;
%start Width;
%start Optional;
%left b'+';
Expr([u64; 12]): b'x' { [1; 12] } | l=Expr b'+' r=Expr { [l[0]+r[0]; 12] };
Digit(box u8): ch=[b'0'-b'9'] { ch };
Width(usize): ds=Digit+ { ds.len() };
Optional(usize): ds=(b'('! Digit+ b')'!)? b';' { ds.map_or(0usize, |v| v.len()) };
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
mod consuming;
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
    // A counter and the returned integer occupy separate typed columns
    // even when they have the same layout.
    let digits = split.variants.iter().find(|v| v.symbols.contains(&"Digit+")).unwrap();
    assert_eq!(digits.ty, "Count");
    assert_eq!(digits.stored(), Layout::new::<usize>());
    let width = split.variants.iter().find(|v| v.symbols == ["Optional", "Width"]).unwrap();
    assert_eq!(width.ty, "usize");
    assert_eq!(width.stored(), digits.stored());
    let optional = split.variants.iter().find(|v| v.ty == "Option<Count>").unwrap();
    assert_eq!(optional.stored(), Layout::new::<Option<usize>>());
    assert_eq!(columns::WidthContext::new().parse(&b"123"[..]).unwrap(), 3);
    assert_eq!(columns::OptionalContext::new().parse(&b"(12);"[..]).unwrap(), 2);

    let before = inline::Parser::value_sizes();
    assert_eq!(BYTES, size_of::<inline::Data>());
    assert_eq!(before.slot.align(), align_of::<inline::Data>());
    let big = before.variants.iter().find(|v| v.symbols.contains(&"Big")).unwrap();
    assert_eq!(big.symbols, ["Big", "Other"]);
    assert!(!big.is_boxed);
    assert_eq!(big.stored(), Layout::new::<[u8; 256]>());
    assert_eq!(big.with_box, Layout::new::<Box<[u8; 256]>>());
    assert!(before.to_string().lines().nth(2).unwrap().contains("Big, Other"));
    let count = before.variants.iter().find(|v| v.symbols == ["'c'+"]).unwrap();
    assert_eq!(count.ty, "Count");
    assert_eq!(count.stored(), Layout::new::<usize>());

    let fallback = consuming::Parser::value_sizes_in::<&System>();
    let vector = fallback.variants.iter().find(|v| v.symbols.contains(&"'c'+")).unwrap();
    assert_eq!(vector.ty, "Vec<char, $allocator>");
    assert_eq!(vector.stored(), Layout::new::<alloc::vec::Vec<char, &System>>());
    let maybe = fallback.variants.iter().find(|v| v.ty == "Option<Vec<char, $allocator>>").unwrap();
    assert_eq!(maybe.stored(), Layout::new::<Option<alloc::vec::Vec<char, &System>>>());
    assert_eq!(consuming::SContext::new_in(&System).parse("aabbcc").unwrap(), 105);
    assert_eq!(consuming::MaybeContext::new_in(&System).parse("(ccc);").unwrap(), 103);

    let after = boxed::Parser::value_sizes();
    assert_eq!(after.slot, Layout::new::<boxed::Data>());
    assert!(after.slot.size() < BYTES);
    let custom = boxed::Parser::value_sizes_in::<&System>();
    assert_eq!(custom.slot, Layout::new::<boxed::__Data<&System>>());
    let from_trait = <boxed::Parser as rusty_lr::parser::Parser>::value_sizes_in::<&System>();
    assert_eq!(custom.to_string(), from_trait.to_string());
    let small = custom.variants.iter().find(|v| v.is_boxed).unwrap();
    assert_eq!(small.inline, big.inline);
    assert_eq!(small.stored(), Layout::new::<Box<[u8; 256], &System>>());
    assert_eq!(inline::SContext::new().parse("aabbcc").unwrap(), 5);
    assert_eq!(boxed::SContext::new_in(&System).parse("aabbcc").unwrap(), 5);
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
