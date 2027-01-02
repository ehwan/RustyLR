//! Synthetic rows isolate cases that the successful DSL component does not
//! exercise. These are table tests, independent of grammar reachability.
use super::*;
use serde_json::{Value, json};

fn row(dst: Option<u16>, term: u16) -> Value {
    let shifts = dst.map(|q| json!({"term":[0,0], "dst":q, "push":true, "fold":[0,0,0]}));
    json!({
        "shifts": shifts.into_iter().collect::<Vec<_>>(), "gotos": [],
        "reductions": [{"term":[0,term], "rules":[1], "first":false}],
        "preferences": [], "chain": null
    })
}

fn encode(rows: Vec<Value>) -> Image {
    let s: Source = serde_json::from_value(json!({
        "terminals": 36, "starts": 2, "nonterms": 1, "states": rows,
    }))
    .unwrap();
    let (control, image) = s.encode().unwrap();
    s.check(&control, &image);
    image
}

#[test]
fn align_permutations_and_drop_a_twisted_cycle() {
    // The two directions must agree even though each individually is bijective.
    let mut rows = vec![
        row(None, 1),
        row(Some(4), 1),
        row(Some(3), 2),
        row(Some(2), 3),
        row(Some(1), 4),
    ];
    for r in &mut rows[3..] {
        r["shifts"][0]["push"] = json!(false);
    }
    let image = encode(rows.clone());
    assert_eq!(image.blocks(), 3);
    assert_eq!(image.members(1), &[1, 2]);
    assert_eq!(image.members(2), &[4, 3]);
    assert_eq!(image.action((1, 0), 0).unwrap().shift, Some(((4, 0), true)));
    assert!(image.action((1, 0), 2).is_none());
    assert_eq!(image.action((2, 0), 2).unwrap().rules, &[1]);
    rows[3]["shifts"][0]["dst"] = json!(1);
    rows[4]["shifts"][0]["dst"] = json!(2);
    assert_eq!(encode(rows).blocks(), 5);
}

#[test]
fn partial_targets_do_not_invent_a_context() {
    let rows = vec![
        row(None, 1),
        row(Some(3), 1),
        row(Some(4), 2),
        row(None, 3),
        row(None, 4),
        row(None, 5),
    ];
    let image = encode(rows);
    assert_eq!(image.blocks(), 4);
    assert_eq!(image.members(1), &[1]);
    assert_eq!(image.members(2), &[2]);
    assert_eq!(image.members(3), &[3, 4, 5]);
}

#[test]
fn last_mask_bit_and_first_unsupported_caller_count() {
    let mut rows = (1..=33).map(|k| row(None, k)).collect::<Vec<_>>();
    let image = encode(rows.clone());
    assert_eq!(image.blocks(), 2);
    assert!(image.action((32, 0), 33).is_some());
    assert!(image.action((31, 0), 33).is_none());
    assert!(image.state((1, 32)).is_none());
    rows.push(row(None, 34));
    assert_eq!(encode(rows).blocks(), 34);
}

#[test]
fn mixed_cells_and_chain_offsets() {
    let mut conflict = row(Some(0), 0);
    conflict["reductions"][0]["rules"] = json!([7, 3, 7]);
    conflict["reductions"][0]["first"] = json!(true);
    conflict["preferences"] = json!([[0, 0]]);
    conflict["gotos"] = json!([{"nt":0,"dst":0,"push":false,"fold":[0,0,0]}]);
    let mut chain = row(None, 1);
    chain["reductions"] = json!([]);
    chain["chain"] = json!({"steps":[[[0,5],true], [[0,6],false]],"dst":2});
    let mut folded = row(Some(1), 1);
    folded["shifts"][0]["fold"] = json!([2, 3, 1]);
    let image = encode(vec![conflict, chain, folded]);
    assert_eq!(image.goto((0, 0), 0), Some(((0, 0), false)));
    assert_eq!(image.goto((1, 0), 0), None);
    let a = image.action((0, 0), 0).unwrap();
    assert!(a.shift_first);
    assert_eq!(a.rules, &[7, 3, 7]);
    assert_eq!(image.action((1, 0), 5).unwrap().shift, Some(((1, 1), true)));
    assert_eq!(
        image.action((1, 1), 6).unwrap().shift,
        Some(((2, 0), false))
    );
    assert_eq!(image.action((2, 0), 0).unwrap().fold, [2, 3, 1]);
    assert_eq!(image.action((1, 2), 5), None);
    assert_eq!(image.action((2, 1), 0), None);
}
