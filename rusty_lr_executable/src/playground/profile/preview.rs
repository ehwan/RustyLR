//! Rebuild a grammar with a written list preference changed. Unlike a
//! permutation of one LR cell, this can affect several callers and tables.
use super::{ListHint, Occurrence, Project, Sample, Site, Trace, outcome};
use crate::playground::lists::Lists;
use crate::playground::timeline::Event;
use serde::Serialize;

#[derive(Serialize)]
pub struct Preview {
    pub before: String,
    pub after: String,
    /// Exact, validated ranges in the original grammar. Never include
    /// the entire grammar (which may contain arbitrary Rust) in a report.
    pub edits: Vec<Occurrence>,
    pub comparisons: Vec<Comparison>,
    pub weighted: Option<Work>,
}

#[derive(Serialize)]
pub struct Work {
    /// [original, edited] counts of shifts and reductions.
    pub first: [u64; 2],
    pub all: [u64; 2],
}

#[derive(Serialize)]
pub struct Comparison {
    pub sample: usize,
    pub before: Run,
    pub after: Run,
    pub change: Change,
    pub first_changed: bool,
    /// Original one-based success number for each edited success. New
    /// results have no match. Each original can be used at most once.
    pub order: Vec<Option<usize>>,
}

#[derive(Serialize, Debug, PartialEq, Eq)]
#[serde(rename_all = "snake_case")]
pub enum Change {
    Same,
    Reordered,
    ResultsChanged,
    NowAccepts,
    NowRejects,
    BothReject,
    FailureChanged,
}

#[derive(Serialize)]
pub struct Run {
    pub first: usize,
    pub all: usize,
    pub results: Vec<String>,
    pub rejected: usize,
    pub failure: Option<Failure>,
}

#[derive(Serialize, PartialEq, Eq)]
pub struct Failure {
    pub position: usize,
    pub expected: Vec<String>,
}

// Compare the complete syntax trees, never the clipped human previews,
// branch numbers or state IDs. A preference can rename generated list
// helpers and change their numbering. Keep list item boundaries and
// distinguish written alternatives even when they print identically.
#[derive(PartialEq, Eq)]
enum Part {
    Token(usize),
    Rule(String, usize, usize, usize),
    List(usize, usize, Vec<[usize; 2]>),
    End,
}

struct Snapshot {
    run: Run,
    keys: Vec<Vec<Part>>,
}

fn record(project: &Project, view: &Lists, id: usize, key: &mut Vec<Part>) {
    let n = &view.trace.nodes[id];
    let Some(children) = &n.children else {
        key.push(Part::Token(n.from));
        return;
    };
    if let Some(list) = view.matched(id) {
        key.push(Part::List(n.from, n.to, list.spans));
        for child in view.children(id) {
            record(project, view, child, key);
        }
    } else {
        // The only permitted edit changes a quantifier's preference.
        // The order of written alternatives within a rule is unchanged.
        let Event::Reduce { rule } = view.trace.steps[n.step].event else {
            unreachable!("unoptimized syntax trees contain only shifts and reductions")
        };
        let (_, local) = project.grammar.get_rule_by_id(rule).unwrap();
        key.push(Part::Rule(n.label.clone(), local, n.from, n.to));
        for &child in children {
            record(project, view, child, key);
        }
    }
    key.push(Part::End);
}

// An enclosing list can hide the entire difference, for example
// translation_unit(external_declaration* ["auto ident semicolon"]).
// Show the caller of the edited list with its matched neighbors instead.
fn reading(view: &Lists, index: usize, hint: &ListHint) -> String {
    let t = view.trace;
    let mut todo = t.steps[t.branches[index].end].stack.clone();
    let mut out = String::new();
    while let Some(id) = todo.pop() {
        let node = &t.nodes[id];
        let Some(children) = &node.children else {
            continue;
        };
        if view.is_list(id) {
            todo.extend(view.children(id).into_iter().rev());
            continue;
        }
        if children.iter().any(|&c| {
            let label = &t.nodes[c].label;
            (label == &hint.before || label == &hint.after) && view.is_list(c)
        }) {
            if !out.is_empty() {
                out.push_str(" · ");
            }
            out.push_str(&node.label);
            out.push('(');
            for (i, &child) in children.iter().enumerate() {
                if i > 0 {
                    out.push(' ');
                }
                let n = &t.nodes[child];
                if let Some(list) = view.matched(child) {
                    out.push_str(&list.to_string());
                } else if n.children.is_some() {
                    out.push_str(&n.label);
                    if n.from == n.to {
                        out.push_str(" ε");
                    } else {
                        let raw =
                            t.chars[n.from..n.to].join(if t.mode == "char" { "" } else { " " });
                        out.push_str(&format!(" {raw:?}"));
                    }
                } else {
                    out.push_str(&n.label);
                }
            }
            out.push(')');
            if out.len() > 384 {
                return out.chars().take(380).chain(['…']).collect();
            }
        }
        todo.extend(children.iter().rev().copied());
    }
    if out.is_empty() {
        outcome(view, &[index]).detail
    } else {
        out
    }
}

fn snapshot(project: &Project, t: &Trace, list: &ListHint) -> Snapshot {
    let view = Lists::new(project, t);
    let mut keys = vec![];
    let mut results = vec![];
    let mut failure: Option<Failure> = None;
    let mut first = None;
    let mut all = 0;
    for step in &t.steps {
        match step.event {
            Event::Shift { .. } | Event::Reduce { .. } => all += 1,
            Event::Accept => {
                first.get_or_insert(all);
            }
            _ => {}
        }
    }
    for (i, b) in t.branches.iter().enumerate() {
        let end = &t.steps[b.end];
        if b.accepted {
            let mut key = vec![];
            for &id in &end.stack {
                record(project, &view, id, &mut key);
            }
            keys.push(key);
            results.push(reading(&view, i, list));
        } else if first.is_none() {
            let f = failure.get_or_insert_with(|| Failure {
                position: end.pos,
                expected: vec![],
            });
            if end.pos > f.position {
                f.position = end.pos;
                f.expected.clear();
            }
            if end.pos == f.position {
                f.expected.extend(end.expected.iter().cloned());
            }
        }
    }
    if let Some(f) = &mut failure {
        f.expected.sort();
        f.expected.dedup();
    }
    Snapshot {
        keys,
        run: Run {
            first: first.unwrap_or(all),
            all,
            rejected: t.branches.len() - results.len(),
            results,
            failure,
        },
    }
}

fn compare(sample: usize, before: Snapshot, after: Snapshot) -> Comparison {
    let a = &before.keys;
    let b = &after.keys;
    let mut taken = vec![false; a.len()];
    let order: Vec<_> = b
        .iter()
        .map(|key| {
            let i = a
                .iter()
                .enumerate()
                .position(|(i, old)| !taken[i] && old == key)?;
            taken[i] = true;
            Some(i + 1)
        })
        .collect();
    let change = match (a.is_empty(), b.is_empty()) {
        (true, true) if before.run.failure != after.run.failure => Change::FailureChanged,
        (true, true) => Change::BothReject,
        (true, false) => Change::NowAccepts,
        (false, true) => Change::NowRejects,
        _ if a == b => Change::Same,
        _ if a.len() == b.len() && order.iter().all(Option::is_some) => Change::Reordered,
        _ => Change::ResultsChanged,
    };
    Comparison {
        sample,
        first_changed: a.first() != b.first(),
        change,
        order,
        before: before.run,
        after: after.run,
    }
}

fn edit(
    source: &str,
    list: &ListHint,
    occurrence: Option<usize>,
) -> Result<(String, Vec<Occurrence>), String> {
    let edits = if let Some(n) = occurrence {
        let count = list.occurrences.len();
        if !(1..=count).contains(&n) {
            return Err(format!(
                "Choose an occurrence from 1 to {count} for {}.",
                list.before
            ));
        }
        vec![list.occurrences[n - 1].clone()]
    } else {
        list.occurrences.clone()
    };
    let mut changed = String::with_capacity(source.len());
    let mut end = 0;
    for e in &edits {
        let next = e.byte + list.before.len();
        if e.byte < end || source.get(e.byte..next) != Some(&list.before) {
            return Err("The list no longer matches the grammar. Refresh the profile.".into());
        }
        changed.push_str(&source[end..e.byte]);
        changed.push_str(&list.after);
        end = next;
    }
    changed.push_str(&source[end..]);
    Ok((changed, edits))
}

pub(super) fn rebuild(
    source: &str,
    start: &str,
    sites: &[Site],
    samples: &[Sample],
    original: &Project,
    pattern: &str,
    occurrence: Option<usize>,
) -> Result<Preview, String> {
    let mut hints = sites.iter().filter_map(|site| site.list.as_ref());
    let list = hints
        .find(|l| pattern.is_empty() || l.before == pattern)
        .ok_or_else(|| {
            let mut names = sites
                .iter()
                .filter_map(|s| s.list.as_ref().map(|l| l.before.as_str()))
                .collect::<Vec<_>>();
            names.sort();
            names.dedup();
            if names.is_empty() {
                "No written list hint is available for these inputs. Try a successful input with a single shift/reduce decision on a list.".to_owned()
            } else {
                format!(
                    "No hint for {pattern:?}. Available list patterns include {}.",
                    names.join(", ")
                )
            }
        })?;
    let (edited, edits) = edit(source, list, occurrence)?;
    // Re-run the same inputs and start. Generating fresh witnesses here
    // would change the workload and lose counterexamples to the edit.
    let candidate =
        Project::build(&edited).map_err(|e| format!("Could not build the edited grammar · {e}"))?;
    let mut comparisons = vec![];
    let mut weighted = samples[0].weight.map(|_| Work {
        first: [0, 0],
        all: [0, 0],
    });
    for (i, sample) in samples.iter().enumerate() {
        // Hold only this input's full tree keys, regardless of corpus size.
        let base = snapshot(original, &original.parse(&sample.input, Some(start))?, list);
        let t = candidate
            .parse(&sample.input, Some(start))
            .map_err(|e| format!("Preview inconclusive for input {} · {e}", i + 1))?;
        let row = compare(i, base, snapshot(&candidate, &t, list));
        debug_assert_eq!(
            (sample.first, sample.all),
            (row.before.first, row.before.all)
        );
        if let (Some(total), Some(weight)) = (&mut weighted, sample.weight) {
            for (k, side) in [&row.before, &row.after].iter().enumerate() {
                total.first[k] += u64::from(weight) * side.first as u64;
                total.all[k] += u64::from(weight) * side.all as u64;
            }
        }
        comparisons.push(row);
    }
    Ok(Preview {
        before: list.before.clone(),
        after: list.after.clone(),
        edits,
        comparisons,
        weighted,
    })
}
