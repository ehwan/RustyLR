//! Count action calls by source position for the same sum under three conflict policies.
use std::cell::Cell;
use std::rc::Rc;

// Cloning the user data must share the counters so we see work on every branch.
#[derive(Debug)]
pub struct Calls {
    by_token: Vec<Cell<usize>>,
    merges: Cell<usize>,
}

impl Calls {
    fn record(&self, index: usize) {
        let count = &self.by_token[index];
        count.set(count.get() + 1);
    }
}

struct Counts {
    max_sample: usize,
    values: Vec<usize>,
    reduce_calls: Vec<usize>,
    merge_calls: usize,
}

impl Counts {
    fn total_reductions(&self) -> usize {
        self.reduce_calls.iter().sum()
    }
}

macro_rules! grammar {
    ($name:ident, $($policy:tt)*) => {
        mod $name {
            use super::{Calls, Cell, Counts, Rc};

            rusty_lr::lr1! {
                %tokentype char;
                %location std::ops::Range<usize>;
                %userdata Rc<Calls>;
                %start Expr;
                $($policy)*

                Expr(usize)
                    : left=Expr '+' right=Expr { data.record(@2.start); left * right }
                    | 'n' { data.record(@1.start); 1 }
                    ;
            }

            pub(super) fn count(input: &str) -> Counts {
                let calls = Rc::new(Calls {
                    // Both terminals are ASCII, so byte offsets index tokens directly.
                    by_token: vec![Cell::new(0); input.len()],
                    merges: Cell::new(0),
                });
                let mut ctx = ExprContext::new(calls.clone());
                let mut max_sample = ctx.checkpoint_count();
                // Use incremental input so we can sample between single tokens.
                for (i, c) in input.char_indices() {
                    ctx.feed_location(c, i..i + c.len_utf8()).unwrap();
                    max_sample = max_sample.max(ctx.checkpoint_count());
                }
                let values = ctx.accept_all().unwrap().map(|r| r.unwrap().0).collect();
                Counts {
                    max_sample,
                    values,
                    reduce_calls: calls.by_token.iter().map(Cell::get).collect(),
                    merge_calls: calls.merges.get(),
                }
            }
        }
    };
}

grammar!(enumerate, %allow shift_reduce_conflict('+'););
grammar!(merged,
    %allow shift_reduce_conflict('+');
    %allow recursive_merge(Expr);
    %merge Expr {
        lhs_data.merges.set(lhs_data.merges.get() + 1);
        (lhs + rhs, lhs_data)
    };
);
grammar!(left, %left '+';);

fn main() {
    println!(concat!(
        "input\tpolicy\tmax_sampled_checkpoints\titems\tvalue_sum\t",
        "merge_calls\treduce_calls\treduce_calls_by_token"
    ));
    for input in ["n+n+n", "n+n+n+n", "n+n+n+n+n+n", "n+n+n+n+n+n+n+n"] {
        for (policy, counts) in [
            ("enumerate", enumerate::count(input)),
            ("merge", merged::count(input)),
            ("left", left::count(input)),
        ] {
            println!(
                "{input}\t{policy}\t{}\t{}\t{}\t{}\t{}\t{:?}",
                counts.max_sample,
                counts.values.len(),
                counts.values.iter().sum::<usize>(),
                counts.merge_calls,
                counts.total_reductions(),
                counts.reduce_calls
            );
        }
    }
}

#[test]
fn two_groupings_can_yield_equal_items_or_one_merged_item() {
    let all = enumerate::count("n+n+n");
    assert_eq!(all.values, [1, 1]);
    assert_eq!(all.merge_calls, 0);
    assert!(all.max_sample > 0);
    // Check the documented example. The exact work can change with parser optimizations.
    assert_eq!(all.reduce_calls, [1, 2, 1, 2, 2]);

    let merged = merged::count("n+n+n");
    assert_eq!(merged.values, [2]);
    assert_eq!(merged.merge_calls, 1);
    assert_eq!(merged.reduce_calls, all.reduce_calls);

    let fixed = left::count("n+n+n");
    assert_eq!(fixed.values, [1]);
    assert_eq!(fixed.merge_calls, 0);
    assert_eq!(fixed.max_sample, 0);
    assert_eq!(fixed.reduce_calls, [1; 5]);
}

#[test]
fn merging_a_subexpression_saves_later_reductions() {
    let all = enumerate::count("n+n+n+n");
    let merged = merged::count("n+n+n+n");
    assert_eq!(all.values, [1; 5]);
    assert_eq!(merged.values, [5]);
    assert!(merged.total_reductions() < all.total_reductions());
}
