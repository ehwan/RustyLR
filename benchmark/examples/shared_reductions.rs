//! Measure planning at EOF separately from the cost of enumerating all results.
use std::hint::black_box;
use std::time::Instant;

rusty_lr::lr1! {
    %tokentype char;
    %start S;
    %allow reduce_reduce_conflict($);
    S(usize): 'x' s=S { 2 * s } | 'x' s=S { 2 * s + 1 } | 'x' {{ 0 }};
}

fn run(input: &str, all: bool) -> usize {
    let mut ctx = SContext::new(());
    if all {
        ctx.parse_all(input).unwrap().map(|r| r.unwrap().0).sum()
    } else {
        ctx.parse(input).unwrap().0
    }
}

fn verify(input: &str) {
    let mut ctx = SContext::new(());
    let mut values = ctx.parse_all(input).unwrap().map(|r| r.unwrap().0);
    assert_eq!(Some(run(input, false)), values.next());
    assert!(values.eq(1..1 << (input.len() - 1)));
}

fn main() {
    println!("tokens\tresults\tmode\tmedian_ns");
    for n in [8, 12, 16] {
        let input = "x".repeat(n);
        verify(&input);
        for all in [false, true] {
            for _ in 0..5 {
                black_box(run(black_box(&input), all));
            }
            let mut samples = [0; 30];
            for sample in &mut samples {
                let start = Instant::now();
                black_box(run(black_box(&input), all));
                *sample = start.elapsed().as_nanos();
            }
            samples.sort_unstable();
            let median = (samples[14] + samples[15]) as f64 / 2.;
            let mode = if all { "parse_all" } else { "parse" };
            println!("{n}\t{}\t{mode}\t{median:.1}", 1 << (n - 1));
        }
    }
}

#[test]
fn choices_are_binary_digits_in_dfs_order() {
    verify("xxxxxxxx");
}
