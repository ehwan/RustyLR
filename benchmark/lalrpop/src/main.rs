use std::ops::Range;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Token {
    Number(u32),
    Plus,
    Star,
    Open,
    Close,
}

type Spanned = (usize, Token, usize);

#[derive(Clone, Debug, PartialEq, Eq)]
enum Node {
    Number(Range<usize>, u32),
    Add(Range<usize>, Box<Node>, Box<Node>),
    Mul(Range<usize>, Box<Node>, Box<Node>),
    Group(Range<usize>, Box<Node>),
}

lalrpop_util::lalrpop_mod!(expr);

mod rustylr {
    use super::{Node, Token};

    rusty_lr::lr1! {
        %tokentype Token;
        %location std::ops::Range<usize>;
        %start Expr;
        %deny conflicts;
        %token number Token::Number(_);
        %token plus Token::Plus;
        %token star Token::Star;
        %token open Token::Open;
        %token close Token::Close;

        Expr(Node)
            : a=Expr plus! b=Term { Node::Add(@$.clone(), Box::new(a), Box::new(b)) }
            | Term
            ;
        Term(Node)
            : a=Term star! b=Atom { Node::Mul(@$.clone(), Box::new(a), Box::new(b)) }
            | Atom
            ;
        Atom(Node)
            : n=number {
                let Token::Number(value) = n else { unreachable!() };
                Node::Number(@$.clone(), value)
            }
            | open! e=Expr close! { Node::Group(@$.clone(), Box::new(e)) }
            ;
    }
}

// Compare only the first unexpected token and its byte span. None denotes EOF.
type Outcome = Result<Node, (Option<Token>, Range<usize>)>;

fn parse_rustylr(input: &[Spanned]) -> Outcome {
    rustylr::ExprContext::new(())
        .parse_with_locations(input.iter().map(|&(l, token, r)| (token, l..r)))
        .map(|(node, ())| node)
        .map_err(|e| {
            (
                e.term().unwrap().to_term().copied(),
                e.location().unwrap().clone(),
            )
        })
}

fn parse_lalrpop(input: &[Spanned]) -> Outcome {
    use lalrpop_util::ParseError::*;
    expr::ExprParser::new()
        .parse(input.iter().copied())
        .map_err(|e| match e {
            UnrecognizedEof { location, .. } => (None, location..location),
            UnrecognizedToken { token, .. } | ExtraToken { token } => {
                (Some(token.1), token.0..token.2)
            }
            _ => panic!("unexpected lexer error: {e:?}"),
        })
}

// Fixtures use one space between tokens so byte positions differ from token indices.
fn tokens(source: &str) -> Vec<Spanned> {
    let mut start = 0;
    source
        .split_terminator(' ')
        .map(|word| {
            let token = match word {
                "+" => Token::Plus,
                "*" => Token::Star,
                "(" => Token::Open,
                ")" => Token::Close,
                n => Token::Number(n.parse().unwrap()),
            };
            let end = start + word.len();
            let item = (start, token, end);
            start = end + 1;
            item
        })
        .collect()
}

fn verified_cases() -> [(&'static str, Vec<Spanned>); 2] {
    use Node::*;
    // Independent expectations guard against making the same mistake in both grammars.
    let inner = Add(
        11..17,
        Box::new(Number(11..13, 45)),
        Box::new(Number(16..17, 6)),
    );
    let product = Mul(
        5..19,
        Box::new(Number(5..6, 3)),
        Box::new(Group(9..19, Box::new(inner))),
    );
    let sum = Add(0..19, Box::new(Number(0..2, 12)), Box::new(product));
    let expected = Add(0..24, Box::new(sum), Box::new(Number(22..24, 78)));
    for parse in [parse_rustylr, parse_lalrpop] {
        assert_eq!(
            parse(&tokens("12 + 3 * ( 45 + 6 ) + 78")).unwrap(),
            expected
        );
        for (source, token, span) in [
            ("", None, 0..0),
            ("12 +", None, 4..4),
            ("( 12", None, 4..4),
            ("12 + * 45", Some(Token::Star), 5..6),
            ("12 345", Some(Token::Number(345)), 3..6),
            ("12 )", Some(Token::Close), 3..4),
        ] {
            assert_eq!(parse(&tokens(source)), Err((token, span)), "{source}");
        }
    }

    let flat = ["12 + 3 * 456"; 128].join(" + ");
    let nested = format!("{}42{}", "12 * ( ".repeat(96), " + 345 )".repeat(96));
    let cases = [("flat", tokens(&flat)), ("nested", tokens(&nested))];
    for (name, input) in &cases {
        assert_eq!(
            parse_rustylr(input).unwrap(),
            parse_lalrpop(input).unwrap(),
            "{name}"
        );
    }
    cases
}

const WARMUPS: usize = 6;
const PAIRS: usize = 30;
const BATCH: usize = 16;

fn sample(parse: fn(&[Spanned]) -> Outcome, input: &[Spanned]) -> u128 {
    use std::hint::black_box;
    let start = std::time::Instant::now();
    for _ in 0..BATCH {
        drop(black_box(parse(black_box(input)).unwrap()));
    }
    start.elapsed().as_nanos()
}

fn main() {
    if cfg!(debug_assertions) {
        eprintln!("Build with --release to collect samples.");
        std::process::exit(2);
    }
    let cases = verified_cases();
    println!("case\ttokens\tpair\tfirst\tparses\trustylr_ns\tlalrpop_ns");
    let parsers = [parse_rustylr, parse_lalrpop];
    for (name, input) in cases {
        // Alternate execution order but keep the TSV columns fixed. Defer all I/O.
        let mut rows = [[0; 2]; WARMUPS + PAIRS];
        for (i, ns) in rows.iter_mut().enumerate() {
            for j in [i % 2, 1 - i % 2] {
                ns[j] = sample(parsers[j], &input);
            }
        }
        for (i, [rusty, lalr]) in rows.iter().enumerate().skip(WARMUPS) {
            let first = ["rustylr", "lalrpop"][i % 2];
            let pair = i - WARMUPS;
            println!(
                "{name}\t{}\t{pair}\t{first}\t{BATCH}\t{rusty}\t{lalr}",
                input.len()
            );
        }
    }
}

#[test]
fn fixtures() {
    let [(_, flat), (_, nested)] = verified_cases();
    assert_eq!(flat.len(), 767);
    assert_eq!(nested.len(), 577);
    for input in [flat, nested] {
        let expected = parse_lalrpop(&input).unwrap();
        let mut ctx = rustylr::ExprContext::new(());
        let mut results = ctx
            .parse_all_with_locations(input.into_iter().map(|(l, token, r)| (token, l..r)))
            .unwrap();
        assert_eq!(results.next().unwrap().unwrap().0, expected);
        assert!(results.next().is_none());
    }
}

#[test]
fn all_short_inputs() {
    use Token::*;
    let mut input = Vec::new();
    for len in 0..=4 {
        for mut code in 0..5usize.pow(len) {
            input.clear();
            for i in 0..len as usize {
                let token = [Number(42), Plus, Star, Open, Close][code % 5];
                input.push((3 * i, token, 3 * i + 2));
                code /= 5;
            }
            assert_eq!(parse_rustylr(&input), parse_lalrpop(&input), "{input:?}");
        }
    }
}
