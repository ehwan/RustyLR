//! One release executable holds both parsers for each grammar in a group.
#![allow(dead_code, unused_imports, unused_variables, unreachable_patterns)]
use rusty_lr::parser::{Parser, nonterminal::NonTerminal, table::ParserTables};
use std::hint::black_box;
use std::time::Instant;

// MODULES

#[inline(never)]
fn time_pair(mut a: impl FnMut(), mut b: impl FnMut(), batch: usize) -> [f64; 2] {
    let mut samples = [[0u128; 30]; 2];
    for i in 0..36 {
        for side in [i % 2, 1 - i % 2] {
            let start = Instant::now();
            if side == 0 {
                for _ in 0..batch {
                    a();
                }
            } else {
                for _ in 0..batch {
                    b();
                }
            }
            if i >= 6 {
                samples[side][i - 6] = start.elapsed().as_nanos();
            }
        }
    }
    samples.map(|mut v| {
        v.sort_unstable();
        (v[14] + v[15]) as f64 / 2.0 / batch as f64
    })
}

macro_rules! items {
    (u8, $s:expr) => {
        $s.iter().copied()
    };
    (char, $s:expr) => {
        $s.chars()
    };
}

// Error types belong to different generated modules. Compare their public
// observations, excluding state numbers and private helper names.
macro_rules! failure {
    ($err:expr) => {{
        let e = $err;
        let s = e.as_syntax().unwrap();
        format!(
            "{:?}",
            (
                e.kind(),
                e.input_index(),
                e.term(),
                e.location(),
                e.action_errors().collect::<Vec<_>>(),
                s.expected_token_str().map(|x| x.collect::<Vec<_>>()),
                s.invalid_context
            )
        )
    }};
}

#[cfg(check_prefixes)]
macro_rules! probes {
    (u8) => {
        0..=255u8
    };
    (char) => {
        "019bαωηζ한汉🍃🫧😉😀;?.\0".chars()
    };
}

macro_rules! pair {
    ($name:literal, $a:ident, $b:ident, $ctx:ident, $token:ident, $data:expr) => {{
        #[inline(never)]
        fn run(name: &str, cases: &[(&str, &SOURCE, bool)]) {
            for &(id, input, valid) in cases {
                let len = items!($token, input).count();
                let mut a = $a::$ctx::new();
                let mut b = $b::$ctx::new();
                if valid {
                    let values = a
                        .parse_all(input)
                        .unwrap()
                        .map(Result::unwrap)
                        .collect::<Vec<_>>();
                    let other = b
                        .parse_all(input)
                        .unwrap()
                        .map(Result::unwrap)
                        .collect::<Vec<_>>();
                    assert_eq!(values, other, "{name} {id}");
                    a.reset();
                    b.reset();
                    let av = a.parse(input).unwrap();
                    assert_eq!(av, b.parse(input).unwrap(), "{name} {id}");
                    assert_eq!(av, values[0]);
                } else {
                    assert_eq!(
                        failure!(a.parse(input).unwrap_err()),
                        failure!(b.parse(input).unwrap_err()),
                        "{name} {id}"
                    );
                }
                #[cfg(check_prefixes)]
                {
                    let mut peaks = [1, 1];
                    let mut prefixes = 0;
                    a.try_reset().unwrap();
                    b.try_reset().unwrap();
                    macro_rules! observe {
                        ($c:ident) => {{
                            $c.try_debug_check().unwrap();
                            let terms = $c.expected_token_str().0.collect::<Vec<_>>();
                            let named = $c
                                .try_expected_token()
                                .unwrap()
                                .1
                                .into_iter()
                                .filter(|n| !n.is_auto_generated())
                                .map(|n| n.as_str())
                                .collect::<Vec<_>>();
                            let seen = probes!($token)
                                .into_iter()
                                .map(|k| $c.can_feed(&k))
                                .collect::<Vec<_>>();
                            let mut eof = $c.try_clone().unwrap();
                            let result = eof.accept().map_err(|e| failure!(e));
                            let mut misses = Vec::new();
                            for t in "0A9a,;:.!?[]()xy#".chars().map(|t| t as $token) {
                                if !$c.can_feed(&t) {
                                    let feed = $c.clone().feed(t).map_err(|e| failure!(e));
                                    let parse =
                                        $c.clone().parse([t]).map(|_| ()).map_err(|e| failure!(e));
                                    misses.push((feed, parse));
                                }
                            }
                            (
                                $c.can_accept(),
                                $c.can_panic(),
                                terms,
                                named,
                                seen,
                                result,
                                misses,
                            )
                        }};
                    }
                    for next in items!($token, input).map(Some).chain([None]) {
                        assert_eq!(observe!(a), observe!(b), "{name} {id} prefix {prefixes}");
                        peaks[0] = peaks[0].max(a.state_stack().count());
                        peaks[1] = peaks[1].max(b.state_stack().count());
                        prefixes += 1;
                        let Some(t) = next else { break };
                        let left = a.feed(t).map_err(|e| failure!(e));
                        let right = b
                            .feed_many_with_locations([(t, Default::default())])
                            .map_err(|e| failure!(e));
                        assert_eq!(left, right, "{name} {id}");
                        if left.is_err() {
                            break;
                        }
                    }
                    let x = $a::Parser::get_tables().state_count();
                    let y = $b::Parser::get_tables().state_count();
                    let [l, r] = peaks;
                    println!("{name}\t{id}\t{len}\t{x}\t{y}\t{l}\t{r}\t{prefixes}");
                }
                #[cfg(not(check_prefixes))]
                for mode in ["first", "all", "iter", "reuse", "feed", "error"] {
                    if (mode == "error") == valid {
                        continue;
                    }
                    let batch = (1024 / len.max(1)).clamp(4, 64);
                    macro_rules! call {
                        ($m:ident, $c:ident) => {{
                            || match mode {
                                "first" => {
                                    black_box($m::$ctx::new().parse(black_box(input)).unwrap());
                                }
                                "all" => {
                                    for v in $m::$ctx::new().parse_all(black_box(input)).unwrap() {
                                        black_box(v.unwrap());
                                    }
                                }
                                "feed" => {
                                    let mut c = $m::$ctx::new();
                                    for t in items!($token, black_box(input)) {
                                        c.feed(t).unwrap();
                                    }
                                    black_box(c.accept().unwrap());
                                }
                                "iter" => {
                                    black_box(
                                        $m::$ctx::new()
                                            .parse(items!($token, black_box(input)))
                                            .unwrap(),
                                    );
                                }
                                "reuse" => {
                                    $c.reset();
                                    black_box($c.parse(black_box(input)).unwrap());
                                }
                                _ => {
                                    black_box($m::$ctx::new().parse(black_box(input)).unwrap_err());
                                }
                            }
                        }};
                    }
                    let [x, y] = time_pair(call!($a, a), call!($b, b), batch);
                    println!("{name}\t{id}\t{mode}\t{x}\t{y}");
                }
            }
        }
        run($name, $data);
    }};
}

fn main() {
    // MAIN
}
