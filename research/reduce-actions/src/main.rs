//! Measure allocations through the parser's context allocator. Each grammar
//! computes the same ordered splits with a different use of the two lists.
use std::alloc::{AllocError, Allocator, Layout, System};
use std::cell::Cell;
use std::ptr::NonNull;

mod slices {
    // The generator cannot inspect this callee, so it must pass real lists.
    fn lengths(first: &[char], second: &[char]) -> (usize, usize) {
        (first.len(), second.len())
    }

    rusty_lr::lr1! {
        %tokentype char;
        %start LazySplit;
        %start GreedySplit;
        %allow shift_reduce_conflict('a');
        LazySplit((usize, usize)): first='a'+? second='a'+ { lengths(&first, &second) };
        GreedySplit((usize, usize)): first='a'+ second='a'+ { lengths(&first, &second) };
    }
}

mod direct {
    rusty_lr::lr1! {
        %tokentype char;
        %start LazySplit;
        %start GreedySplit;
        %allow shift_reduce_conflict('a');
        LazySplit((usize, usize)): first='a'+? second='a'+ { (first.len(), second.len()) };
        GreedySplit((usize, usize)): first='a'+ second='a'+ { (first.len(), second.len()) };
    }
}

mod locals {
    rusty_lr::lr1! {
        %tokentype char;
        %start LazySplit;
        %start GreedySplit;
        %allow shift_reduce_conflict('a');
        LazySplit((usize, usize)): first='a'+? second='a'+ {
            let l = first.len();
            let r = second.len();
            (l, r)
        };
        GreedySplit((usize, usize)): first='a'+ second='a'+ {
            let l = first.len();
            let r = second.len();
            (l, r)
        };
    }
}

#[derive(Clone, Copy, Default, Debug, PartialEq, Eq)]
struct Metrics {
    requests: usize,
    live: usize,
    peak: usize,
}

#[derive(Clone, Copy, Debug)]
struct Meter<'a>(&'a Cell<Metrics>);

// SAFETY: All copies delegate to System with the original pointer and layout.
// They share counters that outlive the entire context, including its results.
unsafe impl Allocator for Meter<'_> {
    fn allocate(&self, layout: Layout) -> Result<NonNull<[u8]>, AllocError> {
        let memory = Allocator::allocate(&System, layout)?;
        let mut stats = self.0.get();
        stats.requests += 1;
        stats.live += layout.size();
        stats.peak = stats.peak.max(stats.live);
        self.0.set(stats);
        Ok(memory)
    }

    unsafe fn deallocate(&self, ptr: NonNull<u8>, layout: Layout) {
        let mut stats = self.0.get();
        stats.live -= layout.size();
        self.0.set(stats);
        unsafe { Allocator::deallocate(&System, ptr, layout) }
    }
}

type Split = (usize, usize);

fn measure(expected: &[Split], run: impl Fn(Meter<'_>) -> Vec<Split>) -> Metrics {
    let mut seen = None;
    for i in 0..35 {
        let stats = Cell::new(Metrics::default());
        let actual = run(Meter(&stats));
        assert_eq!(actual, expected);
        let sample = stats.get();
        assert_eq!(sample.live, 0);
        if i >= 5 {
            assert_eq!(*seen.get_or_insert(sample), sample);
        }
    }
    seen.unwrap()
}

fn main() {
    println!(
        "start,tokens,mode,slices_requests,direct_requests,locals_requests,slices_peak,direct_peak,locals_peak"
    );
    for n in [16, 128, 512] {
        let input = "a".repeat(n);
        let mut splits: Vec<_> = (1..n).map(|i| (i, n - i)).collect();
        macro_rules! compare {
            ($context:ident) => {
                for mode in ["first", "all"] {
                    let expected = if mode == "first" {
                        &splits[..1]
                    } else {
                        &splits[..]
                    };
                    macro_rules! sample {
                        ($grammar:ident) => {
                            measure(expected, |meter| {
                                let mut ctx = $grammar::$context::new_in(meter);
                                if mode == "first" {
                                    vec![ctx.parse(input.as_str()).unwrap()]
                                } else {
                                    ctx.parse_all(input.as_str())
                                        .unwrap()
                                        .map(Result::unwrap)
                                        .collect()
                                }
                            })
                        };
                    }
                    let control = sample!(slices);
                    let a = sample!(direct);
                    let b = sample!(locals);
                    assert_eq!(a, b);
                    assert!(a.requests < control.requests);
                    println!(
                        "{},{n},{mode},{},{},{},{},{},{}",
                        stringify!($context),
                        control.requests,
                        a.requests,
                        b.requests,
                        control.peak,
                        a.peak,
                        b.peak
                    );
                }
            };
        }
        compare!(LazySplitContext);
        splits.reverse();
        compare!(GreedySplitContext);
    }
}
