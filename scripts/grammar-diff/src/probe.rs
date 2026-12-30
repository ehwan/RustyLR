use super::Observation;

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
}
