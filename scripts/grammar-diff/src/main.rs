use std::ops::Range;

use rusty_lr::{TerminalSymbol, parser::terminalclass::TerminalClass};

type Actions = Vec<(u8, Range<usize>)>;
type Success = (String, Actions);

#[derive(Debug, PartialEq)]
struct Failure {
    token: TerminalSymbol<char>,
    index: usize,
    span: Range<usize>,
    expected: Option<String>,
    branches: Vec<(Option<&'static str>, Actions)>,
}

#[derive(Debug, PartialEq)]
struct Observation {
    results: Result<Vec<Success>, Failure>,
    prefixes: Vec<String>,
}

fn tokens(input: &str) -> impl Iterator<Item = (char, Range<usize>)> {
    input
        .char_indices()
        .map(|(i, ch)| (ch, i..i + ch.len_utf8()))
}

// Optimizations may merge terminal classes and renumber states. Compare
// concrete tokens, one representative of the fallback, EOF and recovery.
fn expected<T: TerminalClass<Term = char> + PartialEq>(classes: &[T]) -> String {
    let mut set: String = "aβxy()!"
        .chars()
        .filter(|ch| classes.contains(&T::from_term(ch)))
        .collect();
    if classes.contains(&T::EOF) {
        set.push('$');
    }
    if classes.contains(&T::ERROR) {
        set.push('#');
    }
    set
}

macro_rules! parser {
    ($name:ident) => {{
        mod $name {
            include!(concat!(env!("OUT_DIR"), "/", stringify!($name), ".rs"));
        }

        fn failure(err: $name::ParseError) -> Failure {
            let err = err.into_syntax().unwrap();
            Failure {
                token: err.term,
                index: err.input_index,
                span: err.location.clone(),
                expected: err.expected_tokens().map(expected),
                branches: err
                    .branch_errors
                    .iter()
                    .map(|b| (b.reduce_action_error().copied(), b.userdata().clone()))
                    .collect(),
            }
        }

        fn observe(input: &str) -> Observation {
            use $name::RootContext;
            let first = RootContext::new(Vec::new())
                .parse_with_locations(tokens(input))
                .map_err(failure);
            let results = RootContext::new(Vec::new())
                .parse_all_with_locations(tokens(input))
                .map(|iter| iter.map(Result::unwrap).collect::<Vec<_>>())
                .map_err(failure);
            assert_eq!(
                first.as_ref(),
                results.as_ref().map(|all| &all[0]),
                "{} {input:?}",
                stringify!($name)
            );

            let mut ctx = RootContext::new(Vec::new());
            let mut prefixes = vec![expected(&ctx.expected_token().0)];
            for (ch, span) in tokens(input) {
                if ctx.feed_location(ch, span).is_err() {
                    break;
                }
                prefixes.push(expected(&ctx.expected_token().0));
            }
            Observation { results, prefixes }
        }
        (stringify!($name), observe as fn(&str) -> Observation)
    }};
}

fn inputs() -> impl Iterator<Item = String> {
    // The leading one is a sentinel, so 1..64 covers every binary
    // word of length zero through five, including leading zeroes.
    (1..64).flat_map(|bits| {
        let word = format!("{bits:b}")[1..].replace('0', "a").replace('1', "β");
        [
            format!("x{word}"),
            format!("y{word}"),
            format!("({word})"),
            format!("({word}!!)"),
            format!("({word}"),
            format!("{word}!"),
            word,
        ]
    })
}

fn main() {
    let parsers = include!(concat!(env!("OUT_DIR"), "/matrix.rs"));
    let seed = env!("GRAMMAR_SEED");
    println!(
        "GRAMMAR_SEED={seed}\n{}",
        include_str!(concat!(env!("OUT_DIR"), "/grammar.rustylr"))
    );
    let (mut ambiguous, mut recovered, mut rejected, mut syntax) = (0, 0, 0, 0);
    let mut count = 0;
    for input in inputs() {
        let reference = parsers[0].1(&input);
        for (name, observe) in &parsers[1..] {
            assert_eq!(
                reference,
                observe(&input),
                "GRAMMAR_SEED={seed} {input:?} {} vs {name}",
                parsers[0].0
            );
        }
        match &reference.results {
            Ok(all) => {
                ambiguous += usize::from(all.len() > 1);
                recovered += usize::from(
                    all.iter()
                        .any(|(_, actions)| actions.iter().any(|(id, _)| *id == 5)),
                );
            }
            Err(err) if err.branches.iter().any(|(source, _)| source.is_some()) => rejected += 1,
            Err(_) => syntax += 1,
        }
        count += 1;
    }
    println!(
        "{ambiguous} ambiguous, {recovered} recovered, {rejected} action errors, {syntax} syntax errors"
    );
    assert!(ambiguous > 0 && recovered > 0 && rejected > 0 && syntax > 0);
    println!(
        "Matched {count} inputs across {} configurations",
        parsers.len()
    );
}
