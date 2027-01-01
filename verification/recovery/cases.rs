use rusty_lr::parser::{Failure, Parser as _, terminalclass::TerminalClass};
use rusty_lr_core::parser::nondeterministic::dfs::verification::{
    Covered, Resumed, Saved, Segment, Snapshot, Step, record,
};
use serde_json::{Value, json};

fn path(nodes: &[Segment]) -> Vec<Value> {
    nodes
        .iter()
        .map(|n| {
            json!({
                "id": n.id, "states": n.states, "offset": n.offset, "pins": n.pins
            })
        })
        .collect()
}

fn span(s: Option<Covered>) -> Option<Value> {
    s.map(|covered| json!({ "bounds": covered.bounds }))
}

fn saved(c: &Saved) -> Value {
    json!({
        "path": path(&c.path), "index": c.index, "kind": c.kind,
        "rules": c.rules, "shift": c.shift, "span": span(c.span)
    })
}

fn resumed(r: &Resumed) -> Value {
    json!({
        "node": r.node, "index": r.index, "kind": r.kind, "rule": r.rule,
        "shift": r.shift, "span": span(r.span), "last": r.last, "depth": r.depth, "pins": r.pins
    })
}

fn step(s: Step) -> Value {
    json!({"position": s.at, "before": s.before.iter().map(saved).collect::<Vec<_>>(),
           "event": resumed(&s.resumed), "after": s.after.iter().map(saved).collect::<Vec<_>>()})
}

fn snapshot(s: Snapshot) -> Value {
    let saved = s.saved.iter().map(saved).collect::<Vec<_>>();
    let resumed = s.resumed.iter().map(resumed).collect::<Vec<_>>();
    let cut = s.cut.map(|c| {
        json!({
            "node": c.node, "keep": c.keep, "popped": c.popped, "routes": c.routes, "after": path(&c.after),
            "saved": c.saved.iter().map(|p| path(p)).collect::<Vec<_>>()
        })
    });
    json!({ "active": path(&s.active), "start": s.start, "next": s.next, "buffer": s.buffer,
            "saved": saved, "resumed": resumed, "alternatives": s.alternatives, "cut": cut })
}

fn tokens(s: &str) -> impl Iterator<Item = (char, std::ops::Range<usize>)> {
    s.char_indices().map(|(i, c)| (c, i..i + 1))
}

// A token whose span is 0..0 still contributes to the recovery. An
// insertion before retrying a token has no contributing input yet.
fn zero_width(name: &str, sample: impl FnOnce(&str) -> (Snapshot, Step)) {
    let (input, covered) = match name {
        "chain" => ("pxxx?", true),
        "nested" => ("ab?", false),
        _ => return,
    };
    let (s, live) = sample(input);
    let stored = s.saved.last().unwrap();
    assert_eq!(stored.kind, "error");
    assert_eq!(
        stored.span,
        covered.then_some(Covered {
            bounds: Some((0, 0))
        })
    );
    assert_eq!(s.resumed[0].span, stored.span);
    assert_eq!(live.resumed.kind, "error");
    assert_eq!(
        live.resumed.span,
        covered.then_some(Covered { bounds: None })
    );
}

// One printable representative per class, including the fallback.
fn short_words<C: TerminalClass<Term = char>>() -> Vec<String> {
    let mut alphabet = std::collections::BTreeMap::new();
    for c in std::iter::once('?').chain('!'..='~') {
        alphabet.entry(C::from_term(&c).to_usize()).or_insert(c);
    }
    assert_eq!(alphabet.len(), C::ERROR.to_usize());
    let mut words = vec![String::new()];
    let mut start = 0;
    for _ in 0..4 {
        let end = words.len();
        for i in start..end {
            for c in alphabet.values() {
                words.push(format!("{}{c}", words[i]));
            }
        }
        start = end;
    }
    words
}

// The strings pin observable values, including equal answers, and selected
// failure reasons for these parsers. A range identifies a recovered result.
macro_rules! probe {
    ($name:ident, $($input:literal => $want:literal),+ $(,)?) => {{
        // These are template specializations in the emitted parser, including
        // constant offsets and an empty array when there are no chain steps.
        #[allow(
            clippy::identity_op,
            clippy::manual_range_patterns,
            clippy::redundant_closure_call,
            clippy::unit_arg,
            clippy::unnecessary_cast,
            clippy::zero_repeat_side_effects
        )]
        mod $name { include!(concat!(env!("OUT_DIR"), "/", stringify!($name), ".rs")); }
        use $name::{BAD, MERGE, PAYLOAD, Parser, SContext, TerminalClasses};
        zero_width(stringify!($name), |input| {
            let mut ctx = SContext::new();
            for token in input.chars() {
                ctx.feed_location(token, 0..0).unwrap();
            }
            let snapshot = ctx.verification_snapshot().unwrap();
            let (_, log) = record(true, || ctx.try_discard_branch().unwrap());
            (snapshot, log.steps.unwrap().into_iter().next().unwrap())
        });
        let mut cases = Vec::new();
        let mut samples = std::collections::BTreeMap::new();
        let pinned = [$(($input, $want)),+];
        let words = short_words::<TerminalClasses>();
        for input in pinned.iter().map(|p| p.0).chain(words.iter().map(String::as_str)
            .filter(|s| !pinned.iter().any(|p| p.0 == *s))) {
            let mut want = pinned.iter().find(|p| p.0 == input).map(|p| p.1.to_owned());
            let mut recovered = Vec::new();
            let mut gates = None;
            let mut steps = Vec::new();
            let named = want.is_some();
            for cut in 0..=input.len() {
                recovered.clear();
                let mut ctx = SContext::new();
                // Record the full iteration to include alternatives popped
                // while processing EOF, after the first result was returned.
                let (observed, log) = record(cut == 0, || {
                    let result = ctx.feed_many_with_locations(tokens(input).take(cut))
                        .and_then(|()| ctx.parse_all_with_locations(tokens(input).skip(cut)));
                    match result {
                        Ok(all) => {
                            let values: Vec<_> = all.map(|v| {
                                let (tag, range) = v.unwrap();
                                recovered.push(range.is_some());
                                match range {
                                    Some(span) => format!("{tag}@{span:?}"),
                                    None => tag.to_string(),
                                }
                            }).collect();
                            values.join(" ")
                        }
                        // The general split comparison intentionally ignores diagnostic detail.
                        Err(Failure::Syntax(_)) if !named => "failed".into(),
                        Err(Failure::Syntax(e)) if e.action_errors().next().is_some() => "action".into(),
                        Err(Failure::Syntax(e)) if e.term.is_eof() => "eof".into(),
                        Err(Failure::Syntax(_)) => "syntax".into(),
                        Err(Failure::Allocation(_)) => panic!("allocation failed"),
                    }
                });
                if let Some(pops) = log.steps {
                    steps = pops.into_iter().map(step).collect();
                }
                if let Some(expected) = &gates {
                    assert_eq!(&log.gates, expected, "recovery gate {} {input:?} at cut {cut}", stringify!($name));
                } else {
                    gates = Some(log.gates);
                }
                if let Some(expected) = &want {
                    assert_eq!(&observed, expected, "{} {input:?} at cut {cut}", stringify!($name));
                } else {
                    want = Some(observed);
                }
            }
            let word: Vec<_> = input.chars().map(|c| TerminalClasses::from_term(&c).to_usize()).collect();
            // Compare the active branch after every successful incremental
            // feed, including prefixes of inputs that eventually fail.
            let mut ctx = SContext::new();
            let mut stacks = vec![ctx.state_stack().collect::<Vec<_>>()];
            samples.entry(Vec::new()).or_insert_with(|| snapshot(ctx.verification_snapshot().unwrap()));
            for (i, (token, span)) in tokens(input).enumerate() {
                match ctx.feed_location(token, span) {
                    Ok(()) => {
                        stacks.push(ctx.state_stack().collect());
                        samples.entry(word[..=i].to_vec())
                            .or_insert_with(|| snapshot(ctx.verification_snapshot().unwrap()));
                    }
                    Err(Failure::Syntax(_)) => break,
                    Err(Failure::Allocation(_)) => panic!("allocation failed"),
                }
            }
            cases.push(json!({ "input": input, "word": word, "recovered": recovered, "stacks": stacks,
                               "gates": gates.unwrap(), "steps": steps }));
        }
        json!({"name": stringify!($name), "payload": serde_json::from_str::<Value>(PAYLOAD).unwrap(),
               "merge": serde_json::from_str::<Value>(MERGE).unwrap(),
               "bad": BAD, "enabled": Parser::ERROR_USED, "cases": cases,
               "samples": samples.into_iter().collect::<Vec<_>>()})
    }};
}

fn main() {
    let fixtures = [
        probe!(widened, "axxxe" => "?@1..4", "axxxd" => "action", "bxe" => "action", "bxd" => "syntax"),
        probe!(survivor,
            "abx" => "A", "aby" => "B", "ab?y" => "?@0..3 ?@0..3",
            "ab??y" => "?@0..4 ?@0..4", "abxy" => "?@0..3", "ab?" => "eof"),
        probe!(mixed, "aby" => "action", "abxy" => "?@0..3", "abx" => "A"),
        probe!(nearest, "pq;" => "N@1..2", "p;" => "N@1..1", "pq!" => "eof",
            "pq!?;" => "N@1..4", "!" => "F@0..0"),
        probe!(reject, "p;" => "action", "q;x" => "action", "qx" => "X@1..1"),
        probe!(nested, "ab?;" => "L@2..3 R@2..3 l@2..3 r@2..3",
            "ab;" => "L@2..2 R@2..2 l@2..2 r@2..2",
            "ab?x" => "L@2..3 l@2..3", "ab?y" => "R@2..3 r@2..3",
            "ab?xy" => "eof", "ab?xyx" => "L@2..5 l@2..5"),
        probe!(end, "a" => "eof", "a?" => "?@1..2", "?" => "syntax"),
        probe!(selective, "ab?;" => "B@2..3 C@2..3", "ab;" => "B@2..2 C@2..2"),
        probe!(optional, "!;" => "?@0..1", "!t;" => "E"),
        probe!(split, "!;" => "?@0..1 ?@0..1", "!t;" => "E"),
        probe!(late, "a" => "L R", "ab" => "A B C S", "ab;" => "?@0..2 ?@0..2 ?@0..2 ?@0..2"),
        probe!(chain, "pxxxxxx" => "A", "pxxxxxy" => "B",
            "pxxx?;;;" => "G@0..5 ?@0..5 G@0..5 ?@0..5", "pxx;;;" => "G@0..3 ?@0..3 G@0..3 ?@0..3"),
        probe!(fold, "px,x,x;" => "A B", "px,x,?;" => "?@0..6 ?@0..6",
            "px,x,x,x,x,x,x,x?;" => "?@0..17 ?@0..17"),
    ];
    println!("{}", json!(fixtures));
}
