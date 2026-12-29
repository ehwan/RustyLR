//! Compare completed searches. A batch can defer actions past a chunk boundary.
#![cfg(feature = "derive")]

use std::fmt::Debug;

#[derive(Clone, Copy, Debug)]
enum Input<'a> {
    Whole,
    Singles,
    // Absolute UTF-8 byte offsets, including both ends. Repeats feed empty chunks.
    Chunks(&'a [usize]),
}

fn partitions(text: &str, mut seed: u64) -> Vec<Vec<usize>> {
    let offsets: Vec<_> = text
        .char_indices()
        .map(|(i, _)| i)
        .chain([text.len()])
        .collect();
    let n = offsets.len() - 1;
    let mut plans = vec![vec![0, 0, text.len(), text.len()]];
    if n <= 6 {
        // Choose every subset of the interior scalar boundaries.
        for mask in 0..1 << n.saturating_sub(1) {
            let mut cuts = vec![0];
            for (i, &offset) in offsets.iter().enumerate().take(n).skip(1) {
                if mask & (1 << (i - 1)) != 0 {
                    cuts.push(offset);
                }
            }
            cuts.push(text.len());
            plans.push(cuts);
        }
    } else {
        for _ in 0..16 {
            let mut cuts = vec![0];
            let mut i = 0;
            while i < n {
                seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
                i = n.min(i + 1 + (seed >> 32) as usize % 48);
                cuts.push(offsets[i]);
            }
            plans.push(cuts);
        }
    }
    if n > 1 {
        let mut cuts = offsets;
        cuts.insert(1, cuts[1]);
        plans.push(cuts);
    }
    plans
}

#[test]
fn scalar_boundaries() {
    let plans = partitions("aβ🦀", 42);
    for cuts in [
        vec![0, 7],
        vec![0, 1, 7],
        vec![0, 3, 7],
        vec![0, 1, 3, 7],
        vec![0, 0, 7, 7],
        vec![0, 1, 1, 3, 7],
    ] {
        assert!(plans.contains(&cuts));
    }
}

fn cases(mut check: impl FnMut(&str, u64, &[Vec<usize>])) {
    let seed = std::env::var("CHUNK_SEED").map_or(42, |s| s.parse().unwrap());
    let mut visit = |text: &str| check(text, seed, &partitions(text, seed));
    visit("");
    // Every word of up to three letters, followed by a valid terminator,
    // recoverable junk, unexpected trailing input or a missing terminator.
    for bits in 1..16 {
        let word = format!("{bits:b}")[1..].replace('0', "a").replace('1', "β");
        for suffix in [";", "!;", ";!", ""] {
            visit(&format!("x{word}{suffix}"));
        }
    }
    visit("yβ;");
    let long = "aβ한🦀".repeat(64);
    for suffix in [";", "!!;", ";!", ""] {
        visit(&format!("x{long}{suffix}"));
    }
}

fn compare<T: Debug + PartialEq, E: Debug + PartialEq>(
    text: &str,
    seed: u64,
    plans: &[Vec<usize>],
    reference: Input,
    run: impl Fn(Input, bool) -> Result<Vec<T>, E>,
) {
    let expected = run(reference, true);
    let check = |input, all| {
        let actual = run(input, all);
        let values = expected
            .as_ref()
            .map(|v| if all { &v[..] } else { &v[..1] });
        assert_eq!(
            actual.as_deref(),
            values,
            "CHUNK_SEED={seed} {text:?} {reference:?} vs {input:?} all={all}"
        );
    };
    check(reference, false);
    if matches!(reference, Input::Whole) {
        check(Input::Singles, false);
        check(Input::Singles, true);
    }
    for cuts in plans {
        check(Input::Chunks(cuts), false);
        check(Input::Chunks(cuts), true);
    }
}

mod contiguous {
    use super::*;
    use rusty_lr::parser::semantic_value::SemanticValue;

    rusty_lr::lr1! {
        %tokentype char;
        %optimize speed;
        %start Record;
        Record(Vec<char, $allocator>): xs=[^';' '!']+ ';' { xs };
    }

    fn run(text: &str, input: Input, all: bool) -> Result<Vec<(Vec<char>, ())>, ParseError> {
        let mut ctx = RecordContext::with_default_userdata();
        match input {
            Input::Whole => {
                return if all {
                    ctx.parse_all(text.chars())
                        .map(|it| it.map(Result::unwrap).collect())
                } else {
                    ctx.parse(text.chars()).map(|v| vec![v])
                };
            }
            Input::Singles => {
                for ch in text.chars() {
                    ctx.feed(ch)?;
                }
            }
            Input::Chunks(cuts) => {
                for pair in cuts.windows(2) {
                    ctx.feed_many(&text[pair[0]..pair[1]])?;
                }
            }
        }
        if all {
            ctx.accept_all().map(|it| it.map(Result::unwrap).collect())
        } else {
            ctx.accept().map(|v| vec![v])
        }
    }

    #[test]
    fn borrowed_runs() {
        assert!(Data::HAS_BYTE_RUNS && Data::ELIDE_NOOP_LOCATION_STACK);
        assert!(<Parser as rusty_lr::parser::Parser>::DIRECT.is_some());
        cases(|text, seed, plans| {
            compare(text, seed, plans, Input::Whole, |input, all| {
                run(text, input, all).map_err(|err| {
                    let err = err.into_syntax().unwrap();
                    (err.term, err.input_index, err.location)
                })
            });
        });
    }
}

mod located {
    use super::*;
    use std::ops::Range;

    type Log = Vec<(char, Range<usize>)>;

    rusty_lr::lr1! {
        %tokentype char;
        %location std::ops::Range<usize>;
        %allow reduce_reduce_conflict;
        %userdata Log;
        %error &'static str;
        %start Record;

        Record(usize)
            : Choice xs=['a' 'β' '한' '🦀']* ';' { data.push((';', @$.clone())); Choice + xs.len() }
            | Choice error ';' { data.push(('!', @error)); Choice }
            ;
        // Reject first so the surviving branches must roll back its log.
        Choice(usize): Reject {{ 2 }} | A {{ 0 }} | B {{ 1 }} | C {{ 0 }};
        Reject: ['x' 'y'] { data.push(('r', @$.clone())); if true { return Err("reject"); } };
        A: 'x' { data.push(('a', @$.clone())); };
        B: 'x' { data.push(('b', @$.clone())); };
        C: 'x' { data.push(('a', @$.clone())); };
    }

    fn run(
        text: &str,
        input: Input,
        all: bool,
        explicit: bool,
    ) -> Result<Vec<(usize, Log)>, ParseError> {
        let mut ctx = RecordContext::new(vec![]);
        let tokens = |start: usize, end: usize| {
            text[start..end].char_indices().map(move |(i, ch)| {
                let at = start + i;
                (ch, at..at + ch.len_utf8())
            })
        };
        match input {
            Input::Whole => {
                return if all {
                    ctx.parse_all_with_locations(tokens(0, text.len()))
                        .map(|it| it.map(Result::unwrap).collect())
                } else {
                    ctx.parse_with_locations(tokens(0, text.len()))
                        .map(|v| vec![v])
                };
            }
            Input::Singles => {
                for (ch, span) in tokens(0, text.len()) {
                    ctx.feed_location(ch, span)?;
                }
            }
            Input::Chunks(cuts) => {
                for pair in cuts.windows(2) {
                    ctx.feed_many_with_locations(tokens(pair[0], pair[1]))?;
                }
            }
        }
        let eof = text.len() + 7;
        match (explicit, all) {
            (true, true) => ctx
                .accept_all_location(eof..eof)
                .map(|it| it.map(Result::unwrap).collect()),
            (false, true) => ctx.accept_all().map(|it| it.map(Result::unwrap).collect()),
            (true, false) => ctx.accept_location(eof..eof).map(|v| vec![v]),
            (false, false) => ctx.accept().map(|v| vec![v]),
        }
    }

    #[test]
    fn fixture_exercises_duplicates_recovery_and_rejection() {
        let results = run("xβ;", Input::Whole, true, false).unwrap();
        assert_eq!(
            results,
            [
                (1, vec![('a', 0..1), (';', 0..4)]),
                (2, vec![('b', 0..1), (';', 0..4)]),
                (1, vec![('a', 0..1), (';', 0..4)]),
            ]
        );
        let recovered = run("xβ!;", Input::Whole, true, false).unwrap();
        assert_eq!(recovered[0].1.last().unwrap().0, '!');
        let rejected = run("yβ;", Input::Whole, true, false)
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!(
            rejected.branch_errors[0].reduce_action_error(),
            Some(&"reject")
        );
        let missing = run("xβ", Input::Singles, true, true)
            .unwrap_err()
            .into_syntax()
            .unwrap();
        assert_eq!((missing.input_index, missing.location), (2, 10..10));
    }

    #[test]
    fn branches_and_recovery() {
        cases(|text, seed, plans| {
            // parse_with_locations infers EOF. For a distinct EOF span use
            // single-token feeds with the same explicit EOF as the reference.
            for (explicit, reference) in [(false, Input::Whole), (true, Input::Singles)] {
                compare(text, seed, plans, reference, |input, all| {
                    run(text, input, all, explicit).map_err(|err| {
                        let err = err.into_syntax().unwrap();
                        let branches = err
                            .branch_errors
                            .iter()
                            .map(|b| (b.reduce_action_error().copied(), b.userdata().clone()))
                            .collect::<Vec<_>>();
                        (err.term, err.input_index, err.location, branches)
                    })
                });
            }
        });
    }
}
