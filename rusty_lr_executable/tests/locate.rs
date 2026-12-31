use std::fs;
use std::path::Path;
use std::process::{Command, Output};

fn run(dir: &Path, options: &[&str]) -> Output {
    Command::new(env!("CARGO_BIN_EXE_rustylr"))
        .current_dir(dir)
        .args(options)
        .args(["input.rustylr", "parser.rs"])
        .output()
        .unwrap()
}

fn position(code: &str, offset: usize) -> String {
    let before = &code[..offset];
    let line = before.matches('\n').count() + 1;
    let column = before.rsplit('\n').next().unwrap().chars().count() + 1;
    format!("{line}:{column}")
}

#[test]
fn repeated_actions_and_type_references_in_both_renderings() {
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    let grammar = r#"fn prelude() { let _ = missing; }
%%
%start S;
%tokentype char;
S(MissingType): 'a' { let _ = "🦀한"; missing }
              | 'b' { let _ = "🦀한"; missing }
              | 'c' { let _: u32 = "wrong"; todo!() }
              | 'd' { let _: $tokentype = $1; stringify!(missing); todo!() }
              | 'e' { match $1 { 'e' => todo!(), _ => missing_arm } }
              | 'f' { let _: &'undeclared str = ""; r#type(false) };
"#;
    fs::write(dir.join("input.rustylr"), grammar.replace('\n', "\r\n")).unwrap();

    for options in [&[][..], &["--no-format"]] {
        let result = run(dir, options);
        assert!(result.status.success(), "{result:?}");
        let path = dir.join("parser.rs");
        let code = fs::read_to_string(&path).unwrap();
        let check = |offset, expected: Option<&str>| {
            let at = position(&code, offset);
            let args = [options, &["--locate", &at]].concat();
            let result = run(dir, &args);
            if let Some(origin) = expected {
                assert!(result.status.success(), "{args:?} {result:?}");
                assert_eq!(
                    String::from_utf8(result.stdout)
                        .unwrap()
                        .lines()
                        .last()
                        .unwrap(),
                    format!("input.rustylr:{origin}"),
                    "{args:?}"
                );
            } else {
                assert_eq!(result.status.code(), Some(1), "{args:?} {result:?}");
                assert!(
                    String::from_utf8_lossy(&result.stderr).contains("No exact grammar location")
                );
            }
        };

        let offsets: Vec<_> = code.match_indices("missing").map(|(i, _)| i).collect();
        assert_eq!(offsets.len(), 5);
        check(offsets[0], None); // prelude
        check(offsets[1], Some("5:37"));
        check(offsets[1] + 1, None); // inside a token
        check(offsets[2], Some("6:37"));
        check(offsets[3], None); // macro argument
        check(offsets[4], Some("9:55")); // prettyplease adds a comma
        check(code.find("\"wrong\"").unwrap(), Some("7:36"));
        check(code.find("MissingType").unwrap(), None); // generated documentation
        // Target a return type. The layout macro also contains the type and
        // its display name, both outside lookup's scope.
        let result = code.find("-> MissingType").unwrap() + "-> ".len();
        check(result, Some("5:3"));
        let report = code.find("__rusty_lr_value_sizes").unwrap();
        for argument in ["MissingType", "\"MissingType\""] {
            check(report + code[report..].find(argument).unwrap(), None);
        }
        // $tokentype preserves the type provider's token, $1 becomes a fresh identifier.
        let stringify = offsets[3];
        check(code[..stringify].rfind("char").unwrap(), Some("4:12"));
        check(code.find("'undeclared").unwrap(), None);
        let raw_ident = code.find("r#type").unwrap();
        check(raw_ident, Some("10:53"));
        check(
            raw_ident + code[raw_ident..].find("false").unwrap(),
            Some("10:60"),
        );
        check(code.find("__res").unwrap(), None);
        check(code.rfind("__rustylr_data_0").unwrap(), None);
        assert_eq!(fs::read_to_string(path).unwrap(), code);
    }
}

#[test]
fn lookup_requires_a_matching_output_and_valid_coordinates() {
    let dir = tempfile::tempdir().unwrap();
    let dir = dir.path();
    fs::write(
        dir.join("input.rustylr"),
        "%%\n%start S; %tokentype char; S: 'a' { missing };",
    )
    .unwrap();
    let path = dir.join("parser.rs");
    let lookup = &["--locate", "1:1"];
    assert_eq!(run(dir, lookup).status.code(), Some(1));
    assert!(!path.exists());
    assert!(run(dir, &[]).status.success());
    let mut code = fs::read_to_string(&path).unwrap();
    let at = position(&code, code.find("missing").unwrap());
    let both = run(dir, &["--check", "--locate", &at]);
    assert!(both.status.success(), "{both:?}");
    assert!(String::from_utf8_lossy(&both.stdout).contains("input.rustylr:2:"));
    code.push('\n');
    fs::write(&path, &code).unwrap();
    let result = run(dir, &["--locate", &at]);
    assert_eq!(result.status.code(), Some(1));
    assert!(String::from_utf8_lossy(&result.stderr).contains("out of date"));
    for extra in [
        &["--analyze"][..],
        &["--save-conflicts", "baseline"],
        &["--check-conflicts", "baseline"],
    ] {
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .current_dir(dir)
            .args(["--locate", &at, "input.rustylr"])
            .args(extra)
            .output()
            .unwrap();
        assert_eq!(result.status.code(), Some(2), "{result:?}");
    }
    for bad in ["0:1", "1:0", "1", "1:2:3", "a:b"] {
        assert_eq!(run(dir, &["--locate", bad]).status.code(), Some(2));
    }
    assert_eq!(fs::read_to_string(path).unwrap(), code);
}
