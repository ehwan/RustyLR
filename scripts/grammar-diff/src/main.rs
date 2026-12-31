use std::ops::Range;

use rusty_lr::{TerminalSymbol, parser::terminalclass::TerminalClass};

mod grammar;
mod oracle;
mod probe;

type Actions = Vec<(u8, Range<usize>)>;
type Success = (String, Actions);

fn join(mut left: Success, right: Success) -> Success {
    left.0.push_str(&right.0);
    left.1.extend(right.1);
    left
}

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

impl Failure {
    fn rejected(&self) -> bool {
        self.branches.iter().any(|(source, _)| source.is_some())
    }
}

fn recovered(all: &[Success]) -> bool {
    all.iter()
        .any(|(_, actions)| actions.iter().any(|(id, _)| *id == 5))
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
                    .map(|b| {
                        b.reduce_action_error()
                            .map(|(reason, trace)| (Some(*reason), trace.clone()))
                            .unwrap_or_default()
                    })
                    .collect(),
            }
        }

        fn observe(input: &str) -> Observation {
            use $name::RootContext;
            let first = RootContext::new()
                .parse_with_locations(tokens(input))
                .map_err(failure);
            let results = RootContext::new()
                .parse_all_with_locations(tokens(input))
                .map(|iter| iter.map(Result::unwrap).collect::<Vec<_>>())
                .map_err(failure);
            assert_eq!(
                first.as_ref(),
                results.as_ref().map(|all| &all[0]),
                "{} {input:?}",
                stringify!($name)
            );

            let mut ctx = RootContext::new();
            let mut prefixes = vec![expected(&ctx.expected_token().0)];
            for (ch, span) in tokens(input) {
                if ctx.feed_location(ch, span).is_err() {
                    break;
                }
                prefixes.push(expected(&ctx.expected_token().0));
            }
            if option_env!("GRAMMAR_DIFF_FILE").is_none() {
                if let Ok(all) = &results {
                    let incremental: Vec<_> =
                        ctx.accept_all().unwrap().map(Result::unwrap).collect();
                    assert_eq!(
                        &incremental,
                        all,
                        "{} incremental {input:?}",
                        stringify!($name)
                    );
                    if !recovered(all) {
                        // Insert a gap before every real token. Nonempty reductions
                        // start with a token. Empty reductions stay at the prior end.
                        let mut expected = all.clone();
                        for (_, trace) in &mut expected {
                            for (_, span) in trace {
                                let gap = usize::from(span.start < span.end);
                                *span = (2 * span.start + gap)..(2 * span.end);
                            }
                        }
                        let spaced = tokens(input).map(|(ch, r)| (ch, 2 * r.start + 1..2 * r.end));
                        let observed: Vec<_> = RootContext::new()
                            .parse_all_with_locations(spaced)
                            .unwrap()
                            .map(Result::unwrap)
                            .collect();
                        assert_eq!(observed, expected, "{} spaced {input:?}", stringify!($name));
                    }
                } else if !ctx.is_invalid() {
                    assert!(
                        ctx.accept_all().is_err(),
                        "{} incremental {input:?}",
                        stringify!($name)
                    );
                }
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
    let source = include_str!(concat!(env!("OUT_DIR"), "/grammar.rustylr"));
    let args: Vec<_> = std::env::args().skip(1).collect();
    let oracle = || oracle::Oracle::new(seed.parse().unwrap(), source);
    let shared = |input: &str| {
        let reference = parsers[0].1(input);
        for (name, observe) in &parsers[1..] {
            assert_eq!(
                reference,
                observe(input),
                "GRAMMAR_SEED={seed} {input:?} {} vs {name}",
                parsers[0].0
            );
        }
        reference
    };
    if let [flag, config, input] = args.as_slice()
        && flag == "--probe"
    {
        if config == "oracle" {
            let actual = shared(input);
            let expected = oracle().predict(input);
            let signature = probe::oracle_signature(&expected, &actual);
            if signature != "match" {
                eprintln!("oracle: {expected:?}\nall parsers: {actual:?}");
            }
            print!("{signature}\n{source}");
            return;
        }
        let (_, observe) = parsers[1..]
            .iter()
            .find(|(name, _)| name == config)
            .expect("unknown comparison configuration");
        let reference = parsers[0].1(input);
        let actual = observe(input);
        if reference != actual {
            eprintln!("none_sparse: {reference:?}\n{config}: {actual:?}");
        }
        print!("{}\n{source}", probe::signature(&reference, &actual));
        return;
    }
    assert!(
        args.is_empty(),
        "usage: grammar-diff [--probe CONFIG INPUT]"
    );
    println!("GRAMMAR_SEED={seed}\n{source}");
    // Hand-edited files may not belong to the seed template. Only the
    // explicit oracle probe requires such a file to be a valid subset.
    let oracle = option_env!("GRAMMAR_DIFF_FILE").is_none().then(oracle);
    let (mut ambiguous, mut recoveries, mut rejected, mut syntax) = (0, 0, 0, 0);
    let mut count = 0;
    for input in inputs() {
        let reference = shared(&input);
        if let Some(oracle) = &oracle {
            let expected = oracle.predict(&input);
            let signature = probe::oracle_signature(&expected, &reference);
            assert!(
                signature == "match",
                "GRAMMAR_SEED={seed} {input:?} {signature}\noracle: {expected:?}\nall parsers: {reference:?}"
            );
        }
        match &reference.results {
            Ok(all) => {
                ambiguous += usize::from(all.len() > 1);
                recoveries += usize::from(recovered(all));
            }
            Err(err) if err.rejected() => rejected += 1,
            Err(_) => syntax += 1,
        }
        count += 1;
    }
    println!(
        "{ambiguous} ambiguous, {recoveries} recovered, {rejected} action errors, {syntax} syntax errors"
    );
    assert!(ambiguous > 0 && recoveries > 0 && rejected > 0 && syntax > 0);
    println!(
        "Matched {count} inputs across {} configurations",
        parsers.len()
    );
}
