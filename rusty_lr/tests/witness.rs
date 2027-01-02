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
