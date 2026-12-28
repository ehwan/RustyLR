//! Compare borrowed input with an iterator on identical parser tables.
use std::hint::black_box;
use std::time::Instant;

use rusty_lr::parser::semantic_value::SemanticValue;
use rusty_lr::parser::table::ParserTables;

mod bytes {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Rows;
        Rows(usize): rows=Row+ { rows.len() };
        Row(usize): [b' ' b'\t' b'\n' b'\r']*! b'x' { 1 };
    }
}

mod text {
    rusty_lr::lr1! {
        %tokentype char;
        %start Rows;
        Rows(usize): rows=Row+ { rows.len() };
        Row(usize): [' ' '\t' '\n' '\r']*! 'x' { 1 };
    }
}

mod digits {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Rows;
        Rows(usize): rows=Row+ { rows.into_iter().sum() };
        Row(usize): xs=[b'0'-b'9']+ b';' { xs.len() };
    }
}

mod separated {
    rusty_lr::lr1! {
        %tokentype u8;
        %start Rows;
        Rows(usize): rows=Row+ { rows.into_iter().sum() };
        Row(usize): xs=$sep([b'0'-b'9'], b',', +) b';' { xs.len() };
    }
}

mod quoted {
    rusty_lr::lr1! {
        %tokentype char;
        %start Rows;
        Rows(usize): rows=Row+ { rows.len() };
        Row(usize): '"' [^'"' '\\']*! '"' { 1 };
    }
}

mod lines {
    rusty_lr::lr1! {
        %tokentype char;
        %start Rows;
        Rows(usize): rows=Row+ { rows.len() };
        Row(usize): [^'\n']*! '\n' { 1 };
    }
}

const ROWS: usize = 256;

fn compare(mode: &str, expected: usize, iter: impl Fn() -> usize, borrowed: impl Fn() -> usize) {
    assert_eq!(iter(), expected);
    assert_eq!(borrowed(), expected);
    let mut samples = [[0u128; 30]; 2];
    for i in 0..36 {
        for j in [i % 2, 1 - i % 2] {
            let start = Instant::now();
            black_box(if j == 0 { iter() } else { borrowed() });
            if i >= 6 {
                samples[j][i - 6] = start.elapsed().as_nanos();
            }
        }
    }
    let [a, b] = samples.map(|mut s| {
        s.sort_unstable();
        (s[14] + s[15]) as f64 / 2.
    });
    println!("{mode}\t{a:.1}\t{b:.1}\t{:.3}", a / b);
}

macro_rules! measure {
    ($parser:ident,$input:expr,$iter:expr,$length:expr,$expected:expr) => {{
        use $parser::{Data, Parser, RowsContext};
        assert!(Data::HAS_BYTE_RUNS);
        let mut ctx = RowsContext::with_default_userdata().unwrap();
        let mut peak = 0;
        let mut tokens = 0;
        for t in $iter {
            tokens += 1;
            ctx.feed(t).unwrap();
            peak = peak.max(ctx.state_stack().count());
        }
        assert_eq!(ctx.accept().unwrap().0, $expected);
        let states = <Parser as rusty_lr::parser::Parser>::get_tables().state_count();
        let prefix = format!(
            "{}\t{}\t{}\t{states}\t{peak}",
            stringify!($parser),
            $length,
            tokens
        );
        let mut ctx = RowsContext::with_default_userdata().unwrap();
        assert_eq!(
            ctx.parse_all($input)
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [($expected, ())]
        );
        ctx.reset(()).unwrap();
        assert_eq!(
            ctx.parse_all($iter)
                .unwrap()
                .map(Result::unwrap)
                .collect::<Vec<_>>(),
            [($expected, ())]
        );
        for all in [false, true] {
            let name = if all { "parse_all" } else { "parse" };
            macro_rules! run {
                ($tokens:expr) => {{
                    let mut ctx = RowsContext::with_default_userdata().unwrap();
                    if all {
                        ctx.parse_all($tokens)
                            .unwrap()
                            .map(Result::unwrap)
                            .map(|v| v.0)
                            .sum::<usize>()
                    } else {
                        ctx.parse($tokens).unwrap().0
                    }
                }};
            }
            compare(
                &format!("{prefix}\t{name}"),
                $expected,
                || run!(black_box($iter)),
                || run!(black_box($input)),
            );
        }
    }};
}

fn main() {
    println!("input\trun\ttokens\tstates\tpeak\tmode\titer_ns\tborrowed_ns\tspeedup");
    for n in [0, 4, 16, 32, 128, 1024] {
        let mut row: String = " \t\r\n".chars().cycle().take(n).collect();
        row.push('x');
        let data = row.repeat(ROWS);
        let s = data.as_str();
        measure!(bytes, s.as_bytes(), s.bytes(), n, ROWS);
        measure!(text, s, s.chars(), n, ROWS);
    }

    // Short runs inside large buffers still need a cheap scalar path.
    for n in [1, 2, 4, 8, 16, 32, 256] {
        let numbers = ("7".repeat(n) + ";").repeat(ROWS);
        measure!(digits, numbers.as_bytes(), numbers.bytes(), n, n * ROWS);
        let list = ("7,".repeat(n - 1) + "7;").repeat(ROWS);
        measure!(separated, list.as_bytes(), list.bytes(), n, n * ROWS);
        let line = ("x".repeat(n) + "\n").repeat(ROWS);
        measure!(lines, line.as_str(), line.chars(), n, ROWS);
        let body: String = "a한3🦀é".chars().cycle().take(n).collect();
        let text = format!("\"{body}\"").repeat(ROWS);
        measure!(quoted, text.as_str(), text.chars(), n, ROWS);
    }
}
