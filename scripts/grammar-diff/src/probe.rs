use std::collections::{BTreeMap, BTreeSet};

use super::{Observation, Success};

fn outcome(obs: &Observation) -> &'static str {
    match &obs.results {
        Ok(all) if super::recovered(all) => "recovery",
        Ok(_) => "success",
        Err(err) if err.rejected() => "rejection",
        Err(_) => "syntax",
    }
}

// Count duplicates too. The seeded grammars have only a few parses per word.
pub(super) fn permutation<T: PartialEq>(left: &[T], right: &[T]) -> bool {
    left.len() == right.len()
        && left.iter().all(|item| {
            left.iter().filter(|x| *x == item).count()
                == right.iter().filter(|x| *x == item).count()
        })
}

// Keep the direction and kind of disagreement stable while the input,
// production traces, token positions and expected sets shrink.
pub(super) fn signature(left: &Observation, right: &Observation) -> String {
    if left == right {
        return "match".into();
    }
    let mut fields = vec![outcome(left), outcome(right)];
    let divergence;
    match (&left.results, &right.results) {
        (Ok(a), Ok(b)) if a != b => {
            if a.len() != b.len() {
                fields.push(if a.len() > b.len() {
                    "missing"
                } else {
                    "extra"
                });
            } else if permutation(a, b) {
                fields.push("order");
            } else {
                if a.iter().zip(b).any(|(x, y)| x.0 != y.0) {
                    fields.push("value");
                }
                if a.iter().zip(b).any(|(x, y)| x.1 != y.1) {
                    fields.push("actions");
                }
            }
            // Different ambiguities in the same grammar can both reorder
            // results. Pin the first divergent pair of production IDs.
            if let Some((x, y)) = a.iter().zip(b).find(|(x, y)| x != y)
                && let Some((l, r)) = x.1.iter().zip(&y.1).find(|(l, r)| l != r)
            {
                divergence = format!("{}-{}", l.0, r.0);
                fields.push(&divergence);
            }
        }
        (Err(a), Err(b)) => {
            for (different, field) in [
                (a.token != b.token, "token"),
                (a.index != b.index, "index"),
                (a.span != b.span, "span"),
                (a.expected != b.expected, "expected"),
                (a.branches != b.branches, "branches"),
            ] {
                if different {
                    fields.push(field);
                }
            }
        }
        _ => {}
    }
    if left.prefixes != right.prefixes {
        fields.push("prefixes");
    }
    fields.join("/")
}

// At a fixed input, the postorder production IDs uniquely identify a
// derivation. Match by those IDs even when the result count changes so
// dropping a parse cannot conceal an unrelated span error.
fn parses(expected: &[Success], actual: &[Success], fields: &mut Vec<String>) {
    if permutation(expected, actual) {
        if expected
            .iter()
            .zip(actual)
            .any(|(a, b)| matches!(a.1[0].0, 2 | 3) && a.1[0].0 != b.1[0].0)
        {
            fields.push("order".into());
        }
        return;
    }
    let mut spans = BTreeSet::new();
    let ids = |trace: &crate::Actions| trace.iter().map(|x| x.0).collect::<Vec<_>>();
    let traces: BTreeMap<_, _> = expected.iter().map(|(_, t)| (ids(t), t)).collect();
    let mut seen = BTreeSet::new();
    let mut extra = BTreeSet::new();
    let mut duplicate = false;
    for (_, trace) in actual {
        let key = ids(trace);
        if let Some(actions) = traces.get(&key) {
            for ((id, span), (_, observed)) in actions.iter().zip(trace) {
                if span != observed {
                    spans.insert(*id);
                }
            }
        }
        if !seen.insert(key.clone()) {
            duplicate = true;
            extra.insert(key);
        } else if !traces.contains_key(&key) {
            extra.insert(key);
        }
    }
    if duplicate {
        fields.push("duplicate".into());
    }
    if expected.len() > actual.len() {
        fields.push("missing".into());
    } else if expected.len() < actual.len() {
        fields.push("extra".into());
    }
    if actual.iter().any(|x| x.0 != expected[0].0) {
        fields.push("value".into());
    }
    if let Some(a) = traces.keys().find(|k| !seen.contains(*k))
        && let Some(b) = extra.first()
    {
        if let Some((x, y)) = a.iter().zip(b).find(|(x, y)| x != y) {
            fields.push(format!("actions-{x}-{y}"));
        } else if a.len() > b.len() {
            fields.push("missing-action".into());
        } else {
            fields.push("extra-action".into());
        }
    }
    fields.extend(spans.into_iter().map(|id| format!("span-{id}")));
}

fn terminals(field: &str, expected: Option<&str>, actual: Option<&str>, fields: &mut Vec<String>) {
    match (expected, actual) {
        (Some(a), Some(b)) if a != b => {
            let missing: String = a.chars().filter(|&c| !b.contains(c)).collect();
            let extra: String = b.chars().filter(|&c| !a.contains(c)).collect();
            fields.push(format!("{field}-{missing}+{extra}"));
        }
        (Some(_), None) => fields.push(format!("missing-{field}")),
        (None, Some(_)) => fields.push(format!("extra-{field}")),
        _ => {}
    }
}

fn recovery(expected: &Success, actual: &[Success], fields: &mut Vec<String>) {
    // Multiple stacks may unwind. Every result must finish with one
    // recovery action over the discarded input, returning an empty value.
    let mut differences = BTreeSet::new();
    for (value, actions) in actual {
        if !value.is_empty() {
            differences.insert("value");
        }
        let mut count = 0;
        for action in actions.iter().filter(|x| x.0 == 5) {
            count += 1;
            if action != &expected.1[0] {
                differences.insert("span-5");
            }
        }
        if count == 0 {
            differences.insert("missing-recovery");
        } else if count > 1 {
            differences.insert("duplicate-recovery");
        } else if actions.last().unwrap().0 != 5 {
            differences.insert("misplaced-recovery");
        }
    }
    fields.extend(differences.into_iter().map(str::to_owned));
}

fn oracle_outcome(obs: &Observation) -> &'static str {
    if let Err(err) = &obs.results
        && err.rejected()
        && err.branches.iter().any(|(source, _)| source.is_none())
    {
        return "mixed";
    }
    outcome(obs)
}

pub(super) fn oracle_signature(expected: &Observation, actual: &Observation) -> String {
    let mut fields = vec![];
    let (left, right) = (oracle_outcome(expected), oracle_outcome(actual));
    match (&expected.results, &actual.results) {
        (Ok(a), Ok(b)) if left == "recovery" => recovery(&a[0], b, &mut fields),
        (Ok(a), Ok(b)) => parses(a, b, &mut fields),
        (Err(a), Err(b)) => {
            if a.token != b.token {
                fields.push("token".into());
            }
            if a.index != b.index {
                fields.push("index".into());
            }
            if a.span != b.span {
                fields.push("span".into());
            }
            terminals(
                "expected",
                a.expected.as_deref(),
                b.expected.as_deref(),
                &mut fields,
            );
            if a.rejected() {
                if a.branches.len() != b.branches.len() {
                    fields.push("branch-count".into());
                }
                if let Some((source, actions)) = b.branches.first() {
                    if *source != Some("rejected") {
                        fields.push("source".into());
                    }
                    if actions != &a.branches[0].1 {
                        fields.push(
                            if matches!(actions.as_slice(), [(1, _)]) {
                                "span-1"
                            } else {
                                "userdata"
                            }
                            .into(),
                        );
                    }
                }
            } else if b.branches.is_empty() {
                fields.push("missing-branches".into());
            } else if b
                .branches
                .iter()
                .any(|(_, actions)| actions.iter().any(|a| a.0 == 1))
            {
                fields.push("leaked-rejection".into());
            }
        }
        _ => {}
    }
    if expected.prefixes.len() != actual.prefixes.len() {
        fields.push(
            if expected.prefixes.len() > actual.prefixes.len() {
                "missing-prefix"
            } else {
                "extra-prefix"
            }
            .into(),
        );
    }
    if let Some((a, b)) = expected
        .prefixes
        .iter()
        .zip(&actual.prefixes)
        .find(|(a, b)| a != b)
    {
        terminals("prefix", Some(a), Some(b), &mut fields);
    }
    if left == right && fields.is_empty() {
        return "match".into();
    }
    let mut signature = format!("oracle/{left}/{right}");
    if let Some(err) = expected
        .results
        .as_ref()
        .err()
        .or_else(|| actual.results.as_ref().err())
    {
        signature.push_str(if err.token.is_eof() {
            "/eof"
        } else {
            "/terminal"
        });
    }
    for field in fields {
        signature.push('/');
        signature.push_str(&field);
    }
    signature
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{Failure, TerminalSymbol};

    fn success(ids: &[u8]) -> Observation {
        Observation {
            results: Ok(ids
                .iter()
                .map(|&id| ("a".into(), vec![(id, 0..1)]))
                .collect()),
            prefixes: vec![],
        }
    }

    fn failure(error: Option<&'static str>) -> Observation {
        Observation {
            results: Err(Failure {
                token: TerminalSymbol::Eof,
                index: 0,
                span: 0..0,
                expected: None,
                branches: vec![(error, vec![])],
            }),
            prefixes: vec![],
        }
    }

    #[test]
    fn preserves_the_reordered_pair_and_duplicate_counts() {
        let a = success(&[2, 3, 3]);
        let order = signature(&a, &success(&[3, 2, 3]));
        assert_eq!(order, "success/success/order/2-3");
        assert_ne!(order, signature(&success(&[11, 0]), &success(&[0, 11])));
        assert_ne!(order, signature(&a, &success(&[3, 2, 2])));
        assert_ne!(order, signature(&a, &success(&[3, 2])));
        assert_eq!(signature(&a, &a), "match");
    }

    #[test]
    fn distinguishes_outcomes_and_observed_fields() {
        let syntax = failure(None);
        let rejected = failure(Some("rejected"));
        assert_eq!(signature(&syntax, &rejected), "syntax/rejection/branches");
        assert_eq!(signature(&success(&[5]), &syntax), "recovery/syntax");
        let mut other = failure(None);
        other.prefixes.push("a".into());
        assert_eq!(signature(&syntax, &other), "syntax/syntax/prefixes");
        other.results.as_mut().unwrap_err().index += 1;
        assert_eq!(signature(&syntax, &other), "syntax/syntax/index/prefixes");
    }

    #[test]
    fn oracle_ignores_inner_order_but_preserves_duplicates_ids_and_spans() {
        let expected = success(&[6, 7]);
        let signature = |actual: Observation| oracle_signature(&expected, &actual);
        assert_eq!(signature(success(&[7, 6])), "match");
        assert_eq!(signature(success(&[6])), "oracle/success/success/missing");
        assert_eq!(
            signature(success(&[7, 6, 7])),
            "oracle/success/success/duplicate/extra"
        );
        assert_eq!(
            signature(success(&[7, 6, 8])),
            "oracle/success/success/extra"
        );
        assert_eq!(
            signature(success(&[6, 6])),
            "oracle/success/success/duplicate/actions-7-6"
        );
        assert_eq!(
            signature(success(&[6, 8])),
            "oracle/success/success/actions-7-8"
        );
        let mut changed = success(&[7, 6]);
        changed.results.as_mut().unwrap()[0].1[0].1 = 0..2;
        assert_eq!(signature(changed), "oracle/success/success/span-7");
        let mut value = success(&[7, 6]);
        value.results.as_mut().unwrap()[0].0.clear();
        assert_eq!(signature(value), "oracle/success/success/value");
        assert_eq!(
            oracle_signature(&success(&[2, 3]), &success(&[3, 2])),
            "oracle/success/success/order"
        );
    }

    #[test]
    fn oracle_keeps_span_errors_when_counts_change() {
        let mut extra = success(&[6, 6]);
        for i in [0, 1] {
            extra.results.as_mut().unwrap()[i].1[0].1.end = 2;
            assert_eq!(
                oracle_signature(&success(&[6]), &extra),
                "oracle/success/success/duplicate/extra/span-6"
            );
        }
        extra.results.as_mut().unwrap().pop();
        assert_eq!(
            oracle_signature(&success(&[6, 7]), &extra),
            "oracle/success/success/missing/span-6"
        );
    }

    #[test]
    fn oracle_separates_syntax_rejection_and_diagnostic_fields() {
        let oracle = crate::oracle::Oracle::new(42, &crate::grammar::source(42));
        let expected = oracle.predict("yβ");
        let signature = |actual: Observation| oracle_signature(&expected, &actual);
        let mut changed = oracle.predict("yβ");
        changed.results.as_mut().unwrap_err().branches[0]
            .1
            .push((2, 0..1));
        assert_eq!(
            signature(changed),
            "oracle/rejection/rejection/terminal/userdata"
        );
        let mut mixed = oracle.predict("yβ");
        mixed
            .results
            .as_mut()
            .unwrap_err()
            .branches
            .push((None, vec![]));
        assert_eq!(
            signature(mixed),
            "oracle/rejection/mixed/terminal/branch-count"
        );
        let mut wrong = oracle.predict("yβ");
        wrong.results.as_mut().unwrap_err().branches[0].0 = Some("wrong");
        assert_eq!(
            signature(wrong),
            "oracle/rejection/rejection/terminal/source"
        );
        let syntax = oracle.predict("y!");
        assert!(signature(syntax).starts_with("oracle/rejection/syntax/terminal/"));
        let expected = oracle.predict("a!");
        let mut changed = oracle.predict("a!");
        changed.results.as_mut().unwrap_err().span = 1..3;
        assert_eq!(
            oracle_signature(&expected, &changed),
            "oracle/syntax/syntax/terminal/span"
        );
        let mut changed = oracle.predict("a!");
        changed.results.as_mut().unwrap_err().expected = None;
        changed.prefixes.pop();
        assert_eq!(
            oracle_signature(&expected, &changed),
            "oracle/syntax/syntax/terminal/missing-expected/missing-prefix"
        );
    }

    #[test]
    fn oracle_keeps_terminal_directions_and_failed_branch_data() {
        let oracle = crate::oracle::Oracle::new(42, &crate::grammar::source(42));
        let expected = oracle.predict("a!");
        let mut actual = oracle.predict("a!");
        actual.prefixes[1] = "β$)".into();
        actual.results.as_mut().unwrap_err().expected = Some("a$".into());
        assert_eq!(
            oracle_signature(&expected, &actual),
            "oracle/syntax/syntax/terminal/expected-β+/prefix-a+)"
        );
        let mut actual = oracle.predict("a!");
        actual.results.as_mut().unwrap_err().branches.clear();
        assert!(oracle_signature(&expected, &actual).ends_with("/missing-branches"));
        actual
            .results
            .as_mut()
            .unwrap_err()
            .branches
            .push((None, vec![(1, 0..1)]));
        assert!(oracle_signature(&expected, &actual).ends_with("/leaked-rejection"));
    }

    #[test]
    fn oracle_checks_every_recovery_span_without_counting_unwind_stacks() {
        let oracle = crate::oracle::Oracle::new(42, &crate::grammar::source(42));
        let expected = oracle.predict("(β!!)");
        let mut actual = oracle.predict("(β!!)");
        actual
            .results
            .as_mut()
            .unwrap()
            .push((String::new(), vec![(0, 1..3), (5, 1..5)]));
        assert_eq!(oracle_signature(&expected, &actual), "match");
        actual.results.as_mut().unwrap()[1].1[1].1 = 1..4;
        assert_eq!(
            oracle_signature(&expected, &actual),
            "oracle/recovery/recovery/span-5"
        );
        actual.results.as_mut().unwrap()[1].1.push((5, 1..5));
        assert!(oracle_signature(&expected, &actual).ends_with("/duplicate-recovery/span-5"));
        actual.results.as_mut().unwrap()[1].1.clear();
        assert!(oracle_signature(&expected, &actual).ends_with("/missing-recovery"));
    }
}
