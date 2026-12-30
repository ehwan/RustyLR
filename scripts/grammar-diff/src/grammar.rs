use std::fmt::Write;

// The build script renders these productions as RustyLR source. The test
// evaluates the same choices directly, without reading any parser tables.
#[derive(Clone, Copy)]
pub enum Symbol {
    Terminal(char),
    Nonterminal(usize),
}

pub enum Production {
    Empty,
    One(Symbol),
    Pair(Symbol, Symbol),
}

pub fn levels(mut seed: u64) -> impl Iterator<Item = [Production; 2]> {
    use Production::*;
    use Symbol::{Nonterminal as N, Terminal as T};

    // Use a fixed sequence across architectures and Rust versions.
    let mut pick = move |n: usize| {
        seed = seed.wrapping_mul(6364136223846793005).wrapping_add(1);
        (seed >> 32) as usize % n
    };

    // Every edge points to an earlier nonterminal. Keep a path through
    // every level and add at most one character per level on either path.
    (1..=4).map(move |i| {
        let prev = N(i - 1);
        let other = N(pick(i));
        let ch = T(if pick(2) == 0 { 'a' } else { 'β' });
        let first = match pick(3) {
            0 => Pair(prev, N(0)),
            1 => Pair(N(0), prev),
            _ => Pair(prev, ch),
        };
        let second = match pick(4) {
            0 => Empty,
            1 => One(other),
            2 => Pair(ch, other),
            _ => One(ch),
        };
        [first, second]
    })
}

impl std::fmt::Display for Symbol {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Terminal(ch) => write!(f, "'{ch}'"),
            Self::Nonterminal(i) => write!(f, "N{i}"),
        }
    }
}

pub fn source(seed: u64) -> String {
    let mut source = String::from(
        r#"%%
%tokentype char;
%start Root;
%userdata crate::Actions;
%location std::ops::Range<usize>;
%error &'static str;

Root(String)
    : N4 { N4 }
    | Left N4 { N4 }
    | Right N4 { N4 }
    | Reject N4 { N4 }
    | '(' N4 ')' { data.push((4, @$.clone())); N4 }
    | '(' error ')' { data.push((5, @error)); String::new() }
    ;
Reject: ['x' 'y'] { data.push((1, @$.clone())); if true { return Err("rejected"); } };
Left: 'x' { data.push((2, @$.clone())); };
Right: 'x' { data.push((3, @$.clone())); };
N0(String): ch=['a' 'β'] { data.push((0, @$.clone())); ch.to_string() };
"#,
    );

    for (i, [first, second]) in (1..).zip(levels(seed)) {
        for (prefix, production, action, suffix) in [
            (format!("N{i}(String):"), first, 2 * i + 4, ""),
            ("    |".into(), second, 2 * i + 5, ";"),
        ] {
            let (rhs, value) = match production {
                Production::Empty => (String::new(), "String::new()"),
                Production::One(x @ Symbol::Terminal(_)) => (format!("x={x}"), "x.to_string()"),
                Production::One(x) => (format!("x={x}"), "x"),
                Production::Pair(x, y) => (format!("x={x} y={y}"), r#"format!("{}{}", x, y)"#),
            };
            writeln!(
                source,
                "{prefix} {rhs} {{ data.push(({action}, @$.clone())); {value} }}{suffix}"
            )
            .unwrap();
        }
    }
    source
}
