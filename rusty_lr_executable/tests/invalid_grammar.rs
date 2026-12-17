use std::fs;
use std::process::Command;

#[test]
fn invalid_grammar_fails_without_overwriting_output() {
    let dir = std::env::temp_dir().join(format!("rustylr-invalid-{}", std::process::id()));
    fs::create_dir(&dir).unwrap();
    let input = dir.join("input.rustylr");
    let output = dir.join("out.rs");
    fs::write(&output, "original").unwrap();
    for (rule, message) in [
        ("A: A;", "cannot derive a finite token sequence"),
        ("A: A | 'x';", "without consuming input"),
    ] {
        fs::write(
            &input,
            format!("%%\n%glr; %tokentype char; %start A; {rule}\n"),
        )
        .unwrap();
        let result = Command::new(env!("CARGO_BIN_EXE_rustylr"))
            .arg(&input)
            .arg(&output)
            .output()
            .unwrap();
        let text = String::from_utf8_lossy(&result.stdout).to_string()
            + &String::from_utf8_lossy(&result.stderr);
        assert_eq!(result.status.code(), Some(1), "{text}");
        assert!(text.contains(message), "{text}");
        assert_eq!(fs::read_to_string(&output).unwrap(), "original");
    }
    fs::remove_file(input).unwrap();
    fs::remove_file(output).unwrap();
    fs::remove_dir(dir).unwrap();
}
