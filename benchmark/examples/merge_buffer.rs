//! Measure replay buffer trimming while a greedy repetition has live alternatives.
use std::hint::black_box;
use std::time::Instant;

rusty_lr::lr1! {
    %tokentype u8;
    %start S;
    %merge Label { lhs + rhs };
    %allow reduce_reduce_conflict(b'x');
    %allow shift_reduce_conflict(b'x');
    S(usize): Label b'x'+! b'x' Body { Label + Body };
    Label(usize): b'a' {{ 1 }} | b'a' {{ 2 }};
    Body(usize): Body b'y' { Body + 1 } | b'y' {{ 1 }};
}

fn feed(input: &[u8]) -> SContext {
    let mut ctx = SContext::new(());
    // Feed one token at a time so preview cannot rule out earlier splits.
    for &token in input {
        ctx.feed(token).unwrap();
    }
    ctx
}

fn run(input: &[u8], all: bool) -> usize {
    let mut ctx = feed(input);
    if all {
        ctx.accept_all().unwrap().map(|r| r.unwrap().0).sum()
    } else {
        ctx.accept().unwrap().0
    }
}

fn main() {
    println!("prefix\tbody\tmode\tmedian_ns");
    for prefix in [16, 64, 256, 1024] {
        let body = 8192;
        let mut input = vec![b'a'];
        input.extend(std::iter::repeat_n(b'x', prefix));
        input.extend(std::iter::repeat_n(b'y', body));
        let mut ctx = feed(&input);
        assert_eq!(ctx.checkpoint_count(), prefix - 2);
        assert!(
            ctx.accept_all()
                .unwrap()
                .map(|r| r.unwrap().0)
                .eq([body + 3])
        );
        for all in [false, true] {
            for _ in 0..5 {
                assert_eq!(run(&input, all), 3 + body);
            }
            let mut samples = [0; 30];
            for sample in &mut samples {
                let start = Instant::now();
                black_box(run(black_box(&input), all));
                *sample = start.elapsed().as_nanos();
            }
            samples.sort_unstable();
            let median = (samples[14] + samples[15]) as f64 / 2.;
            let mode = if all { "accept_all" } else { "accept" };
            println!("{prefix}\t{body}\t{mode}\t{median:.1}");
        }
    }
}
