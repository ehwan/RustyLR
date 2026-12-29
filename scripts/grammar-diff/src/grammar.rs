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
