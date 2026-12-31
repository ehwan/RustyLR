#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Token {
    Plus,
    Num(u8),
    Unknown,
}

#[derive(Debug, PartialEq, Eq)]
enum Class {
    Other,
    Zero,
    Fallback,
    Late,
}

// Classify before consulting the grammar, including when a terminal shares
// the fallback class or a later, narrower pattern is unreachable.
#[allow(unreachable_patterns)]
fn classify(token: Token) -> Class {
    match token {
        Token::Plus => Class::Other,
        Token::Num(0) => Class::Zero,
        Token::Num(1) => Class::Fallback,
        Token::Num(_) => Class::Other,
        Token::Num(2) => Class::Late,
        _ => Class::Fallback,
    }
}

const INPUTS: [Token; 6] = [
    Token::Plus,
    Token::Num(0),
    Token::Num(1),
    Token::Num(2),
    Token::Num(3),
    Token::Unknown,
];

macro_rules! parser {
    ($name:ident) => {{
        mod $name {
            include!(concat!(
                env!("OUT_DIR"),
                "/tokens_",
                stringify!($name),
                ".rs"
            ));
        }

        fn check() {
            use Class::*;
            use $name::{AnyContext, ExceptContext, PairContext, SingleContext};

            eprintln!("Checking {}", stringify!($name));
            for token in INPUTS {
                let class = classify(token);
                let single = match class {
                    Other => Ok("other"),
                    Zero => Ok("zero"),
                    Late => Ok("late"),
                    Fallback => Err(0),
                };
                let actual = SingleContext::new()
                    .parse([token])
                    .map_err(|e| e.into_syntax().unwrap().input_index);
                assert_eq!(actual, single, "{token:?}");
                assert_eq!(AnyContext::new().parse([token]).unwrap(), token);
                assert_eq!(
                    ExceptContext::new().parse([token]).ok(),
                    (class != Other).then_some(token)
                );

                for next in std::iter::once(None).chain(INPUTS.map(Some)) {
                    let expected = match (&class, next.map(classify)) {
                        (Zero, None) => Ok("zero"),
                        (Other, Some(Other)) => Ok("pair"),
                        (Other | Zero, _) => Err(1),
                        _ => Err(0),
                    };
                    let input = std::iter::once(token).chain(next);
                    let actual = PairContext::new()
                        .parse(input)
                        .map_err(|e| e.into_syntax().unwrap().input_index);
                    assert_eq!(actual, expected, "{token:?} {next:?}");
                }
            }
        }
        check as fn()
    }};
}

#[test]
fn declaration_order() {
    for check in include!(concat!(env!("OUT_DIR"), "/matrix.rs")) {
        check();
    }
}
