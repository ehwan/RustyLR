#![cfg(all(feature = "derive", feature = "witness"))]

mod forks {
    rusty_lr::lr1! {
        %tokentype char;
        %start Pair;
        %start Filter;
        %start Empty;
        %allow reduce_reduce_conflict('!');
        Pair(u8): a=Item b=Item { 10 * a + b };
        Item(u8): A '!' {{1}} | B '!' {{2}};
        Filter(u8): A '!' 'x' {{1}} | B '!' 'y' {{2}} | C '!' 'y' {{3}};
        Empty: ;
        A: 'a';
        B: 'a';
        C: 'a';
    }
}

#[test]
fn nested_replay_restores_prefixes_and_discard_preserves_the_survivor() {
    let mut ctx = forks::PairContext::new();
    ctx.begin_witness().unwrap();
    ctx.feed_many("a!").unwrap();
    assert!(ctx.can_feed(&'a'));
    assert!(!ctx.can_accept());
    let mut other = ctx.try_clone().unwrap();
    let mut third = ctx.clone();
    assert!(other.try_discard_branch().unwrap());
    let first = other.parse_with_witness("a!").unwrap();
    assert_eq!(first.value, 21);
    assert_eq!(first.witness.slots, [1, 0]);
    let results = ctx
        .parse_all_with_witness("a!")
        .unwrap()
        .map(|answer| {
            let a = answer.unwrap();
            (a.value, a.witness.slots)
        })
        .collect::<Vec<_>>();
    assert_eq!(
        results,
        [
            (11, vec![0, 0]),
            (12, vec![0, 1]),
            (21, vec![1, 0]),
            (22, vec![1, 1])
        ]
    );
    assert_eq!(
        third.parse_with_witness("a!").unwrap().witness.slots,
        [0, 0]
    );
}

#[test]
fn pruning_keeps_the_original_cell_indices() {
    let mut ctx = forks::FilterContext::new();
    let results = ctx
        .parse_all_with_witness("a!y")
        .unwrap()
        .map(|answer| {
            let a = answer.unwrap();
            (a.value, a.witness.start, a.witness.slots)
        })
        .collect::<Vec<_>>();
    assert_eq!(results, [(2, 1, vec![1]), (3, 1, vec![2])]);
    ctx.reset();
    let first = ctx.parse_with_witness("a!x").unwrap();
    assert_eq!(first.witness.slots, [0]);
    let empty = forks::EmptyContext::new().parse_with_witness("").unwrap();
    assert_eq!(
        empty.witness.to_string(),
        r#"{"version":1,"start":2,"slots":[]}"#
    );
}

mod expr {
    rusty_lr::lr1! {
        %tokentype char;
        %start E;
        %location std::ops::Range<usize>;
        %allow shift_reduce_conflict('-');
        E(i32): l=E '-' r=E { l-r } | 'x' {{1}};
    }
}

#[test]
fn delayed_shift_and_explicit_eof() {
    let mut ctx = expr::EContext::new();
    ctx.begin_witness().unwrap();
    for (i, c) in "x-x-x".chars().enumerate() {
        ctx.feed_location(c, i..i + 1).unwrap();
    }
    let mut one = ctx.try_clone().unwrap();
    let results = ctx
        .accept_all_location_with_witness(5..5)
        .unwrap()
        .map(|answer| {
            let a = answer.unwrap();
            (a.value, a.witness.slots)
        })
        .collect::<Vec<_>>();
    assert_eq!(results.len(), 2);
    assert_ne!(results[0].0, results[1].0);
    assert_eq!(results[0].1, [0]);
    assert_eq!(results[1].1, [1]);
    assert_eq!(
        one.accept_location_with_witness(5..5).unwrap().value,
        results[0].0
    );
}

mod ordered {
    rusty_lr::lr1! {
        %tokentype char;
        %start Greedy;
        %start Lazy;
        %start Reject;
        %start Nullable;
        %allow shift_reduce_conflict('a');
        %allow reduce_reduce_conflict;
        %error &'static str;
        Greedy(usize): xs='a'{2,4} 'a'+! { xs.len() };
        Lazy(usize): xs='a'{2,4}? 'a'+! { xs.len() };
        Reject(usize): l=Side '/' r=Side {
            if l == r { return Err("equal"); }
            10 * l + r
        };
        Side(usize): A {{ 1 }} | B {{ 2 }};
        A: 'x';
        B: 'x';
        Nullable(usize): xs=('x'?)? 'y' { usize::from(xs.is_some()) };
    }
}

// Prefer the uninstrumented parser as the oracle for value order. A
// chunk boundary changes preview information, never the original slot.
macro_rules! compare_partitions {
    ($context:ty, $word:literal, $expected:expr) => {{
        let word = $word;
        let ordinary = <$context>::new()
            .parse_all(word)
            .unwrap()
            .collect::<Result<Vec<_>, _>>()
            .unwrap();
        assert_eq!(ordinary, $expected);
        let recorded = <$context>::new()
            .parse_all_with_witness(word)
            .unwrap()
            .map(|item| {
                let v = item.unwrap();
                (v.value, v.witness.to_string())
            })
            .collect::<Vec<_>>();
        assert_eq!(recorded.iter().map(|x| x.0).collect::<Vec<_>>(), ordinary);
        let mut distinct = recorded.iter().map(|x| &x.1).collect::<Vec<_>>();
        distinct.sort();
        distinct.dedup();
        assert_eq!(distinct.len(), ordinary.len());
        let first = <$context>::new().parse_with_witness(word).unwrap();
        assert_eq!((first.value, first.witness.to_string()), recorded[0]);
        for mask in 0..(1 << (word.len() - 1)) {
            let mut ctx = <$context>::new();
            ctx.begin_witness().unwrap();
            let mut start = 0;
            for end in 1..word.len() {
                if mask & (1 << (end - 1)) != 0 {
                    ctx.feed_many(&word[start..end]).unwrap();
                    ctx.begin_witness().unwrap();
                    ctx.feed_many("").unwrap();
                    start = end;
                }
            }
            let mut pending = ctx.try_clone().unwrap();
            let split = ctx
                .parse_all_with_witness(&word[start..])
                .unwrap()
                .map(|item| {
                    let v = item.unwrap();
                    (v.value, v.witness.to_string())
                })
                .collect::<Vec<_>>();
            assert_eq!(split, recorded, "partition {mask}");

            pending.feed_many(&word[start..]).unwrap();
            pending.feed_many("").unwrap();
            let saved = pending.try_clone().unwrap();
            for mut branch in [pending, saved] {
                let from_eof = branch
                    .accept_all_with_witness()
                    .unwrap()
                    .map(|item| {
                        let v = item.unwrap();
                        (v.value, v.witness.to_string())
                    })
                    .collect::<Vec<_>>();
                assert_eq!(from_eof, recorded, "cloned partition {mask}");
            }
        }
    }};
}

#[test]
fn preferences_and_eof_rejection_survive_all_short_partitions() {
    compare_partitions!(ordered::GreedyContext, "aaaaa", [4, 3, 2]);
    compare_partitions!(ordered::LazyContext, "aaaaa", [2, 3, 4]);
    compare_partitions!(ordered::RejectContext, "x/x", [12, 21]);
    compare_partitions!(ordered::NullableContext, "y", [1, 0]);
    compare_partitions!(ordered::NullableContext, "xy", [1]);
}
