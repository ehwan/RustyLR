mod parser;

// Select the constructor by runtime so the change in #179 cannot mask a
// separate incompatibility in the generated module.
fn context() -> parser::LetterContext {
    #[cfg(feature = "release-runtime")]
    return parser::LetterContext::new(()).unwrap();
    #[cfg(not(feature = "release-runtime"))]
    parser::LetterContext::new()
}

fn main() {
    let result = context().parse("a").unwrap();
    #[cfg(feature = "release-runtime")]
    let result = result.0;
    assert_eq!(result, 'a');
    let error = context().parse("b").unwrap_err();
    // An inferred error can work even when the public alias is wrong (#186).
    #[cfg(feature = "typed")]
    let error: parser::ParseError = error;
    match error {
        rusty_lr::parser::Failure::Syntax(error) => assert_eq!(error.input_index, 0),
        _ => panic!("expected a syntax error"),
    }
}
