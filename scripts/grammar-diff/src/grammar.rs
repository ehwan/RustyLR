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
        r#"use crate::{Actions, Success};
%%
%tokentype char;
%start Root;
%location std::ops::Range<usize>;
%error (&'static str, Actions);

Root(Success)
    : N4 { N4 }
    | Left N4 { Left.extend(N4.1); (N4.0, Left) }
    | Right N4 { Right.extend(N4.1); (N4.0, Right) }
    | Reject N4 { N4 }
    | '(' N4 ')' { N4.1.push((4, @$.clone())); N4 }
    | '(' error ')' { (String::new(), vec![(5, @error)]) }
    ;
Reject: ['x' 'y'] { Err(("rejected", vec![(1, @$.clone())]))? };
Left(Actions): 'x' { vec![(2, @$.clone())] };
Right(Actions): 'x' { vec![(3, @$.clone())] };
N0(Success): ch=['a' 'β'] { (ch.to_string(), vec![(0, @$.clone())]) };
"#,
    );

    for (i, [first, second]) in (1..).zip(levels(seed)) {
        for (prefix, production, action, suffix) in [
            (format!("N{i}(Success):"), first, 2 * i + 4, ""),
            ("    |".into(), second, 2 * i + 5, ";"),
        ] {
            let child = |name: &str, sym| match sym {
                Symbol::Terminal(_) => format!("({name}.to_string(), vec![])"),
                Symbol::Nonterminal(_) => name.to_owned(),
            };
            let (rhs, value) = match production {
                Production::Empty => (String::new(), "(String::new(), vec![])".to_owned()),
                Production::One(x) => (format!("x={x}"), child("x", x)),
                Production::Pair(x, y) => (
                    format!("x={x} y={y}"),
                    format!("crate::join({}, {})", child("x", x), child("y", y)),
                ),
            };
            writeln!(source,
                "{prefix} {rhs} {{ let mut node: Success = {value}; node.1.push(({action}, @$.clone())); node }}{suffix}"
            ).unwrap();
        }
    }
    source
}
