//! Compare priorities on a complete syntax walk. Reorder whole sibling
//! subtrees, never individual results. No Rust code or recovery runs here.
pub mod preview;
mod search;

use super::lists::{Lists, MatchedList};
use super::timeline::{Action, Event, Trace, classify};
use super::{Project, arguments};
use rusty_lr_core::TerminalSymbol;
use rusty_lr_parser::{GrammarArgs, PatternArgs};
use search::Search;
use serde::Serialize;
use std::collections::{BTreeMap, BTreeSet};

#[derive(Serialize)]
pub struct Report {
    pub start: String,
    pub mode: &'static str,
    pub samples: Vec<Sample>,
    pub sites: Vec<Site>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub search: Option<Search>,
    pub caveat: &'static str,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub preview: Option<preview::Preview>,
}

#[derive(Serialize)]
pub struct Sample {
    pub input: String,
    pub weight: Option<u32>,
    pub accepted: usize,
    pub first: usize,
    pub all: usize,
}

#[derive(Serialize)]
pub struct Site {
    pub state: usize,
    pub lookahead: String,
    pub actions: Vec<String>,
    /// Short column names follow DFS order, even for lazy lists.
    pub priorities: Vec<String>,
    pub hint: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub list: Option<ListHint>,
    // Fold evidence across all samples before picking a source pattern.
    #[serde(skip)]
    owners: BTreeSet<String>,
    pub visits: Vec<Visit>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub examples: Option<Examples>,
    pub restores: usize,
    pub repeated_shifts: usize,
    pub costs: Vec<Cost>,
    pub weighted_first: Option<Vec<u64>>,
    pub weighted_all: Option<u64>,
}

#[derive(Serialize)]
pub struct ListHint {
    pub before: String,
    pub after: String,
    pub occurrences: Vec<Occurrence>,
}

#[derive(Clone, Serialize)]
pub struct Occurrence {
    /// Byte offset into the unmodified grammar.
    pub byte: usize,
    pub line: usize,
    /// Zero-based UTF-16 column for selecting the pattern in a textarea.
    pub column: usize,
}

/// Index the exact visits, not just the input. A single input can hit
/// the same cell again with a different set of surviving alternatives.
#[derive(Serialize)]
pub struct Examples {
    pub shift_only: Option<usize>,
    pub reduce_only: Option<usize>,
    pub both: Option<usize>,
}

#[derive(Serialize)]
pub struct Cost {
    pub sample: usize,
    /// Whole-input costs with each alternative tried first at this cell.
    pub first: Vec<usize>,
    /// One-based branch IDs in the original trace. None means rejection.
    pub branches: Vec<Option<usize>>,
}

#[derive(Serialize)]
pub struct Visit {
    pub sample: usize,
    pub position: usize,
    pub fork: usize,
    pub outcomes: Vec<Outcome>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub reading: Option<Reading>,
}

#[derive(Serialize)]
pub struct Outcome {
    pub successes: usize,
    pub branch: Option<usize>,
    pub detail: String,
    /// The repetition at the fork and any other list involved in the split.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub lists: Vec<MatchedList>,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub group: Option<Group>,
}

/// The first differing group around the lookahead in an accepted tree.
#[derive(Serialize)]
pub struct Group {
    pub label: String,
    pub from: usize,
    pub to: usize,
    pub text: String,
    /// Half-open UTF-16 range of the lookahead in the clipped text.
    pub highlight: [usize; 2],
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord, Serialize)]
#[serde(rename_all = "snake_case")]
pub enum Reading {
    ShiftOnly,
    ReduceOnly,
    Both,
    Neither,
}

// Check complete accepting descendants of this exact fork. An unrelated
// success elsewhere in the trace is not evidence for either action here.
fn reading(trace: &Trace, fork: usize) -> Option<Reading> {
    let Event::Fork { actions, .. } = &trace.steps[fork].event else {
        return None;
    };
    let shift = actions
        .iter()
        .position(|a| matches!(a, Action::Shift { .. }))?;
    let mut shifted = false;
    let mut reduced = false;
    for b in trace.branches.iter().filter(|b| b.accepted) {
        if let Some(p) = b.path.iter().find(|p| p.fork == fork) {
            if p.choice == shift {
                shifted = true;
            } else {
                reduced = true;
            }
        }
    }
    Some(match (shifted, reduced) {
        (true, false) => Reading::ShiftOnly,
        (false, true) => Reading::ReduceOnly,
        (true, true) => Reading::Both,
        _ => Reading::Neither,
    })
}

type Key = (usize, Option<usize>);

struct Fork {
    key: Key,
    // Prefix work at each action boundary plus the end of this fork.
    boundaries: Vec<usize>,
    branches: Vec<Vec<usize>>,
}

fn action_label(project: &Project, t: &Trace, action: &Action) -> String {
    match *action {
        Action::Shift { target, .. } => format!("Shift to {target}"),
        Action::Reduce { id } => {
            let r = &t.rules[id];
            let rhs = if r.rhs.is_empty() {
                "ε".into()
            } else {
                r.rhs.join(" ")
            };
            let g = &project.grammar;
            let mut label = format!("Reduce #{id} {} → {rhs}", r.lhs);
            if let Some((nt, index)) = g.get_rule_by_id(id)
                && !nt.is_auto_generated()
            {
                let loc = nt.rules[index].separator_location;
                if g.span_manager.get_byterange(&loc).is_some() {
                    let line = g.span_manager.get_span_in_location(&loc).start().line;
                    label.push_str(&format!(" · line {line}"));
                }
            }
            label
        }
    }
}

fn decision_hint(actions: &[Action]) -> &'static str {
    if !actions.iter().any(|a| matches!(a, Action::Shift { .. })) {
        "Compare the competing reductions and their callers. Changing rule order can reorder successful trees. Keep every alternative."
    } else if actions.len() > 2 {
        "Inspect each reduction and its callers. A list preference alone may leave other reductions ahead of the intended path."
    } else {
        "Inspect the competing production and the token where the other path stops. Consider moving a distinguishing token before the fork or separating callers. Precedence can remove an alternative."
    }
}

// The generated reduction can belong to a different pattern. In particular
// a nonempty X* uses X+ internally. Only suggest a confirmed written owner.
fn list_hint(source: &str, args: &GrammarArgs, name: &str) -> Option<(String, ListHint)> {
    let mut occurrences = Vec::new();
    for rule in &args.rules {
        for line in &rule.rule_lines {
            for (_, p) in &line.tokens {
                if matches!(p, PatternArgs::Plus { .. } | PatternArgs::Star { .. })
                    && let Some(range) = args.span_manager.get_byterange(&p.location())
                    && source.get(range.clone()) == Some(name)
                {
                    let prefix = &source[..range.start];
                    occurrences.push(Occurrence {
                        byte: range.start,
                        line: args
                            .span_manager
                            .get_span_in_location(&p.location())
                            .start()
                            .line,
                        column: prefix
                            .rsplit('\n')
                            .next()
                            .unwrap_or_default()
                            .encode_utf16()
                            .count(),
                    });
                }
            }
        }
    }
    if !occurrences.is_empty() {
        occurrences.sort_by_key(|o| (o.line, o.column));
        let mut lines = occurrences.iter().map(|o| o.line).collect::<Vec<_>>();
        lines.dedup();
        let location = if lines.len() == 1 { "line" } else { "lines" };
        let goal = if name.ends_with('?') {
            "extending"
        } else {
            "finishing"
        };
        let other = name
            .strip_suffix('?')
            .map_or_else(|| format!("{name}?"), str::to_owned);
        let message = format!(
            "To try {goal} the list first, review {name} → {other} on {location} {}. Other conflicts can change. Recheck result order, errors and Rust actions.",
            lines
                .iter()
                .map(usize::to_string)
                .collect::<Vec<_>>()
                .join(", ")
        );
        return Some((
            message,
            ListHint {
                before: name.to_owned(),
                after: other,
                occurrences,
            },
        ));
    }
    None
}

fn outcome(view: &Lists, ids: &[usize]) -> Outcome {
    let t = view.trace;
    let mut successes = ids.iter().copied().filter(|&i| t.branches[i].accepted);
    if let Some(first) = successes.next() {
        let end = &t.steps[t.branches[first].end];
        let mut detail = String::new();
        // Bounded tree preview. The branch ID remains available even when
        // distinct derivations have identical visible labels.
        fn tree(view: &Lists, node: usize, out: &mut String) {
            if out.len() > 384 {
                return;
            }
            if let Some(list) = view.matched(node) {
                out.push_str(&list.to_string());
                return;
            }
            let n = &view.trace.nodes[node];
            out.push_str(&n.label);
            if let Some(children) = &n.children {
                out.push('(');
                for (i, &child) in children.iter().enumerate() {
                    if out.len() > 384 {
                        break;
                    }
                    if i > 0 {
                        out.push(' ');
                    }
                    tree(view, child, out);
                }
                out.push(')');
            }
        }
        for &node in &end.stack {
            tree(view, node, &mut detail);
        }
        if detail.len() > 384 {
            detail = detail.chars().take(380).collect();
            detail.push('…');
        }
        Outcome {
            lists: vec![],
            group: None,
            successes: 1 + successes.count(),
            branch: Some(first + 1),
            detail,
        }
    } else {
        let failed = &t.steps[t.branches[ids[0]].end];
        let token = t
            .chars
            .get(failed.pos)
            .map_or("EOF".into(), |s| format!("{s:?}"));
        Outcome {
            lists: vec![],
            group: None,
            successes: 0,
            branch: None,
            detail: format!(
                "First failure at token {} ({token}), state {}",
                failed.pos, failed.state
            ),
        }
    }
}

// A root-first tree preview often truncates a large declaration before
// the decision. Follow the lookahead instead. Different node IDs can
// still describe the same group, so compare names and half-open spans.
fn outcomes(view: &Lists, branches: &[Vec<usize>], fork: usize) -> Vec<Outcome> {
    let t = view.trace;
    let pos = t.steps[fork].pos;
    let mut results: Vec<_> = branches.iter().map(|ids| outcome(view, ids)).collect();
    let mut paths = vec![];
    for (i, item) in results.iter_mut().enumerate() {
        let Some(branch) = item.branch else { continue };
        let roots = &t.steps[t.branches[branch - 1].end].stack;
        let list = view.at_fork(roots, fork);
        if let Some(matched) = list.and_then(|id| view.matched(id)) {
            item.lists.push(matched);
        }
        let mut nodes = roots.clone();
        let mut path = vec![];
        while let Some(&id) = nodes.iter().find(|&&id| {
            let n = &t.nodes[id];
            n.children.is_some() && n.from <= pos && pos < n.to
        }) {
            let n = &t.nodes[id];
            path.push(((&n.label, n.from, n.to), id));
            nodes = view.children(id);
        }
        if !path.is_empty() {
            paths.push((i, path, list));
        }
    }
    let Some((_, first, _)) = paths.first() else {
        return results;
    };
    let shared = first
        .iter()
        .enumerate()
        .take_while(|(depth, group)| {
            paths
                .iter()
                .all(|(_, path, _)| path.get(*depth).is_some_and(|p| p.0 == group.0))
        })
        .count();
    // When the lookahead can belong to either of two adjacent lists,
    // align both operands in both previews. Require the same production
    // and slot in the common parent, not just a matching spelling.
    let neighbors: BTreeMap<_, _> = paths
        .iter()
        .filter_map(|(i, path, list)| {
            let parent = path.get(shared.checked_sub(1)?)?.1;
            let (slot, right) = view.neighbor(parent, (*list)?)?;
            Some((*i, (slot, right, path.get(shared)?.1 == right)))
        })
        .collect();
    for (i, path, list) in paths {
        // For identical groups or one successful action, show the closest
        // parent. Branch numbers still distinguish duplicate derivations.
        let ((label, from, to), id) = path[shared.min(path.len() - 1)];
        if list != Some(id)
            && let Some(other) = view.matched(id)
        {
            results[i].lists.push(other);
        } else if list == Some(id)
            && let Some((slot, right, _)) = neighbors.get(&i)
            && neighbors
                .values()
                .any(|(s, _, received)| s == slot && *received)
            && let Some(next) = view.matched(*right)
        {
            results[i].lists.push(next);
        }
        let start = from.max(pos.saturating_sub(6));
        let end = to.min(pos + 7);
        let sep = if t.mode == "char" { "" } else { " " };
        let text = t.chars[start..end].join(sep);
        let at = usize::from(start > from)
            + t.chars[start..pos]
                .iter()
                .map(|s| s.encode_utf16().count() + sep.len())
                .sum::<usize>();
        results[i].group = Some(Group {
            label: label.clone(),
            from,
            to,
            highlight: [at, at + t.chars[pos].encode_utf16().count()],
            text: format!(
                "{}{}{}",
                if start > from { "…" } else { "" },
                text,
                if end < to { "…" } else { "" }
            ),
        });
    }
    results
}

// Each branch has a path of (fork, choice) pairs. The first differing
// choice determines DFS order. Promoting action k leaves its siblings in
// their original relative order, including all duplicate derivations.
fn first(
    t: &Trace,
    forks: &BTreeMap<usize, Fork>,
    key: Key,
    k: usize,
    prefix: &[usize],
) -> (usize, Option<usize>) {
    let rank = |fork: usize, choice: usize| {
        if forks[&fork].key == key && choice == k {
            0
        } else {
            choice + 1
        }
    };
    let winner = t
        .branches
        .iter()
        .enumerate()
        .filter(|(_, b)| b.accepted)
        .min_by(|(_, a), (_, b)| {
            a.path
                .iter()
                .zip(&b.path)
                .find_map(|(x, y)| {
                    debug_assert_eq!(x.fork, y.fork);
                    (x.choice != y.choice)
                        .then(|| rank(x.fork, x.choice).cmp(&rank(y.fork, y.choice)))
                })
                .unwrap_or(std::cmp::Ordering::Equal)
        });
    let Some((id, branch)) = winner else {
        return (*prefix.last().unwrap(), None);
    };
    let mut work = prefix[branch.end];
    for choice in &branch.path {
        let f = &forks[&choice.fork];
        if f.key != key {
            continue;
        }
        // Only siblings along the winning path can change its prefix.
        // Every preceding failed subtree is exhausted exactly once.
        if choice.choice == k {
            work -= f.boundaries[k] - f.boundaries[0];
        } else if choice.choice < k {
            work += f.boundaries[k + 1] - f.boundaries[k];
        }
    }
    (work, Some(id + 1))
}

fn observe(
    project: &Project,
    sample: usize,
    data: &mut Sample,
    t: &Trace,
    sites: &mut BTreeMap<Key, Site>,
) -> Result<(), String> {
    let g = &project.grammar;
    let classes = classify(g, &data.input)?;
    let mut prefix = vec![0];
    let mut work = 0;
    let mut frontier = 0;
    let mut origin = None;
    let mut forks = BTreeMap::<usize, Fork>::new();
    for (i, step) in t.steps.iter().enumerate() {
        match &step.event {
            Event::Fork { actions, .. } => {
                let class = classes.get(step.pos).map(|c| c.0);
                let key = (step.state, class);
                sites.entry(key).or_insert_with(|| {
                    let single = actions.len() == 2
                        && actions.iter().any(|a| matches!(a, Action::Shift { .. }));
                    Site {
                        state: step.state,
                        lookahead: class.map_or_else(
                            || "EOF".into(),
                            |id| g.class_pretty_name_list(TerminalSymbol::Terminal(id), 4),
                        ),
                        actions: actions
                            .iter()
                            .map(|a| action_label(project, t, a))
                            .collect(),
                        priorities: actions
                            .iter()
                            .map(|a| match a {
                                Action::Shift { .. } => "Shift".into(),
                                Action::Reduce { .. } if single => "Reduce".into(),
                                Action::Reduce { id } => format!("Reduce #{id}"),
                            })
                            .collect(),
                        hint: decision_hint(actions).into(),
                        list: None,
                        owners: BTreeSet::new(),
                        visits: vec![],
                        examples: None,
                        restores: 0,
                        repeated_shifts: 0,
                        costs: vec![],
                        weighted_first: None,
                        weighted_all: None,
                    }
                });
                forks.insert(
                    i,
                    Fork {
                        key,
                        boundaries: vec![work],
                        branches: vec![vec![]; actions.len()],
                    },
                );
            }
            Event::Restore { fork, .. } => {
                let f = forks.get_mut(fork).unwrap();
                f.boundaries.push(work);
                sites.get_mut(&f.key).unwrap().restores += 1;
                origin = Some(f.key);
            }
            Event::Shift { .. } => {
                work += 1;
                // A shift records its post-consumption position. Charge each
                // repeated token to the most recent restore only.
                if step.pos <= frontier
                    && let Some(key) = origin
                {
                    sites.get_mut(&key).unwrap().repeated_shifts += 1;
                }
                frontier = frontier.max(step.pos);
            }
            Event::Reduce { .. } => work += 1,
            _ => {}
        }
        prefix.push(work);
    }
    data.all = work;
    data.first = t
        .branches
        .iter()
        .find(|b| b.accepted)
        .map_or(work, |b| prefix[b.end]);
    for (index, branch) in t.branches.iter().enumerate() {
        for p in &branch.path {
            forks.get_mut(&p.fork).unwrap().branches[p.choice].push(index);
        }
    }
    let view = Lists::new(project, t);
    for (&i, f) in &mut forks {
        let last = *f.branches.last().unwrap().last().unwrap();
        f.boundaries.push(prefix[t.branches[last].end]);
        let site = sites.get_mut(&f.key).unwrap();
        let reading = reading(t, i);
        if reading.is_some() && site.actions.len() == 2 {
            for &branch in f.branches.iter().flatten() {
                let path = &t.branches[branch];
                if path.accepted
                    && let Some(id) = view.at_fork(&t.steps[path.end].stack, i)
                {
                    site.owners.insert(t.nodes[id].label.clone());
                }
            }
        }
        site.visits.push(Visit {
            sample,
            position: t.steps[i].pos,
            fork: i,
            reading,
            outcomes: outcomes(&view, &f.branches, i),
        });
    }
    for site_key in forks.values().map(|f| f.key).collect::<BTreeSet<_>>() {
        let site = sites.get_mut(&site_key).unwrap();
        let (first, branches) = (0..site.actions.len())
            .map(|k| first(t, &forks, site_key, k, &prefix))
            .unzip();
        site.costs.push(Cost {
            sample,
            first,
            branches,
        });
    }
    Ok(())
}

#[cfg(test)]
fn analyze(
    source: &str,
    inputs: Vec<String>,
    start: Option<&str>,
    weights: Option<&[u32]>,
) -> Result<Report, String> {
    run(source, inputs, start, weights, None, None)
}

pub fn run(
    source: &str,
    inputs: Vec<String>,
    start: Option<&str>,
    weights: Option<&[u32]>,
    preview: Option<&str>,
    occurrence: Option<usize>,
) -> Result<Report, String> {
    if occurrence.is_some() && preview.is_none() {
        return Err("Choose a list hint before selecting an occurrence.".into());
    }
    if inputs.len() > 16 {
        return Err("Supply at most 16 profile inputs.".into());
    }
    if let Some(w) = weights
        && (w.len() != inputs.len()
            || w.iter().all(|&v| v == 0)
            || w.iter().any(|&v| v > 1_000_000))
    {
        return Err("Provide one integer weight from 0 to 1000000 per input, with at least one positive weight.".into());
    }
    let args = arguments(source)?;
    let project = Project::build_table(args.clone(), super::Optimization::None)?;
    let mut sites = BTreeMap::new();
    let mut samples = vec![];
    let (_, entry) = super::timeline::entry(&project.grammar, start)?;
    let (inputs, search) = if inputs.is_empty() {
        let (examples, summary) = search::find(&project, entry)?;
        (examples, Some(summary))
    } else {
        (inputs, None)
    };
    for (i, input) in inputs.into_iter().enumerate() {
        let trace = project
            .parse(&input, start)
            .map_err(|e| format!("Input {} · {e}", i + 1))?;
        let mut sample = Sample {
            input,
            weight: weights.map(|w| w[i]),
            accepted: trace.branches.iter().filter(|b| b.accepted).count(),
            first: 0,
            all: 0,
        };
        observe(&project, i, &mut sample, &trace, &mut sites)?;
        samples.push(sample);
    }
    let mut sites: Vec<_> = sites.into_values().collect();
    for site in &mut sites {
        if site.owners.len() > 1 {
            site.hint = "Multiple written lists share this conflict. Inspect each caller before changing a list preference.".into();
        } else if let Some(name) = site.owners.first()
            && let Some((hint, list)) = list_hint(source, &args, name)
        {
            site.hint = hint;
            site.list = Some(list);
        }
        if site.visits.iter().any(|v| v.reading.is_some()) {
            let example = |kind| {
                site.visits
                    .iter()
                    .enumerate()
                    .filter(|(_, v)| v.reading == Some(kind))
                    .min_by_key(|(_, v)| samples[v.sample].input.len())
                    .map(|(i, _)| i)
            };
            site.examples = Some(Examples {
                shift_only: example(Reading::ShiftOnly),
                reduce_only: example(Reading::ReduceOnly),
                both: example(Reading::Both),
            });
        }
    }
    if search.is_some() {
        sites.retain(|site| {
            site.examples.as_ref().is_some_and(|e| {
                e.shift_only.is_some() || e.reduce_only.is_some() || e.both.is_some()
            })
        });
    }
    sites.sort_by_key(|s| core::cmp::Reverse((s.repeated_shifts, s.restores)));
    if let Some(weights) = weights {
        for site in &mut sites {
            let mut first = vec![0u64; site.actions.len()];
            let mut all = 0;
            for (i, (&weight, sample)) in weights.iter().zip(&samples).enumerate() {
                let cost = site.costs.iter().find(|c| c.sample == i);
                for (k, total) in first.iter_mut().enumerate() {
                    *total += u64::from(weight) * cost.map_or(sample.first, |c| c.first[k]) as u64;
                }
                all += u64::from(weight) * sample.all as u64;
            }
            site.weighted_first = Some(first);
            site.weighted_all = Some(all);
        }
    }
    let preview = preview
        .map(|pattern| {
            preview::rebuild(
                source, entry, &sites, &samples, &project, pattern, occurrence,
            )
        })
        .transpose()?;
    Ok(Report {
        preview,
        start: entry.to_owned(),
        mode: project.mode(),
        search,
        samples,
        sites,
        caveat: "Syntax only · none table · no Rust actions, recovery, merges or batch pruning. Work counts shifts and reductions. A different order can change first results, errors and side effects.",
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    // Compare the prefix arithmetic against a fresh DFS with the real
    // competing actions reordered. This deliberately does not use first().
    fn compare(source: &str, input: &str) {
        let report = analyze(source, vec![input.into()], None, None).unwrap();
        assert!(!report.sites.is_empty());
        for site in report.sites {
            let cost = &site.costs[0];
            assert_eq!(cost.first[0], report.samples[0].first);
            for k in 1..site.actions.len() {
                let mut project = Project::build(source).unwrap();
                let classes = classify(&project.grammar, input).unwrap();
                let term = classes
                    .get(site.visits[0].position)
                    .map_or(TerminalSymbol::Eof, |p| TerminalSymbol::Terminal(p.0));
                let row = &mut project.grammar.states[site.state];
                let actions = &mut row
                    .reduce_map
                    .iter_mut()
                    .find(|(t, _)| *t == term)
                    .unwrap()
                    .1;
                if actions.len() == site.actions.len() {
                    actions[..=k].rotate_right(1);
                } else {
                    assert_eq!(site.actions.len(), 2);
                    match row.shift_first_terms.binary_search(&term) {
                        Ok(i) => {
                            row.shift_first_terms.remove(i);
                        }
                        Err(i) => row.shift_first_terms.insert(i, term),
                    }
                }
                let trace = project.parse(input, None).unwrap();
                let through = trace
                    .branches
                    .iter()
                    .find(|b| b.accepted)
                    .map_or(trace.steps.len(), |b| b.end);
                let work = |n| {
                    trace.steps[..n]
                        .iter()
                        .filter(|s| matches!(s.event, Event::Shift { .. } | Event::Reduce { .. }))
                        .count()
                };
                assert_eq!(cost.first[k], work(through), "{source} {input}");
                assert_eq!(report.samples[0].all, work(trace.steps.len()));
                assert_eq!(
                    report.samples[0].accepted,
                    trace.branches.iter().filter(|b| b.accepted).count()
                );
            }
        }
    }

    #[test]
    fn profile_matches_reordered_nested_walks() {
        compare("%start S; S: S S | 'x';", "xxxxx");
        compare("%start S; S: S S | 'x';", "xxxxx!");
        compare("%start S; S: A A A; A: 'x' | 'x' | 'x';", "xxx");
        compare(
            "%start S; S: A 'b' 'x' | B 'b' 'y' | C 'b' 'z'; A: 'a'; B: 'a'; C: 'a';",
            "abz",
        );
        compare("%start S; S: A | B | C; A: ; B: ; C: ;", "");
    }

    #[test]
    fn profile_localizes_the_contested_token_and_exact_list_occurrences() {
        let source = "%start S; S: '🦀' Spec+ End | '🦑' Spec+ End; Spec: 'i' | 'x'; End: 'x' | ;";
        let report = analyze(source, vec!["🦀ix".into()], None, None).unwrap();
        let site = &report.sites[0];
        let list = site.list.as_ref().unwrap();
        assert_eq!(list.occurrences.len(), 2);
        for (loc, (offset, _)) in list.occurrences.iter().zip(source.match_indices("Spec+")) {
            assert_eq!(loc.line, 1);
            assert_eq!(loc.column, source[..offset].encode_utf16().count());
        }
        let [shift, reduce] = site.visits[0].outcomes.as_slice() else {
            panic!("expected two actions")
        };
        assert_eq!(shift.lists[0].to_string(), r#"Spec+ ["i", "x"]"#);
        assert_eq!(shift.lists[0].spans, [[1, 2], [2, 3]]);
        assert_eq!(reduce.lists[0].to_string(), r#"Spec+ ["i"]"#);
        assert_eq!(reduce.lists[0].spans, [[1, 2]]);
        let shift = shift.group.as_ref().unwrap();
        let reduce = reduce.group.as_ref().unwrap();
        assert_eq!(
            (&*shift.label, &*shift.text, shift.from, shift.to),
            ("Spec+", "ix", 1, 3)
        );
        assert_eq!(
            (&*reduce.label, &*reduce.text, reduce.from, reduce.to),
            ("End", "x", 2, 3)
        );
        assert_eq!(shift.highlight, [1, 2]);
        assert_eq!(reduce.highlight, [0, 1]);
        assert_eq!(site.priorities, ["Shift", "Reduce"]);
        let rr = analyze(
            "%start S; S: P | Q; P: 'x'; Q: 'x';",
            vec!["x".into()],
            None,
            None,
        )
        .unwrap();
        let site = &rr.sites[0];
        assert!(site.list.is_none() && site.examples.is_none());
        assert!(site.priorities.iter().all(|a| a.starts_with("Reduce #")));
        assert!(
            site.visits[0]
                .outcomes
                .iter()
                .all(|o| o.group.is_none() && o.lists.is_empty())
        );
    }

    #[test]
    fn profile_resolves_list_hints_at_the_written_caller() {
        let source = "%start S; S: 'a' Spec* End | 'b' Spec+ End; Spec: 'i' | 'x'; End: 'x' | ;";
        // Both prefixes use an internal Spec+ reduction in the same state.
        // The successful trees identify different written list operands.
        for (input, name) in [("aix", "Spec*"), ("bix", "Spec+")] {
            let r = analyze(source, vec![input.into()], None, None).unwrap();
            let hint = r.sites[0].list.as_ref().unwrap();
            assert_eq!(hint.before, name);
            assert_eq!(hint.occurrences[0].byte, source.find(name).unwrap());
        }
        let r = analyze(source, vec!["aix".into(), "bix".into()], None, None).unwrap();
        assert_eq!(r.sites.len(), 1);
        assert!(r.sites[0].list.is_none());
        assert!(r.sites[0].hint.contains("Multiple written lists"));
    }

    #[test]
    fn profile_marks_the_exact_token_inside_a_clipped_group() {
        let grammar = "%start S; S: Spec+ End; Spec: '🦀' | 'x'; End: 'x' | ;";
        let input = "🦀🦀🦀🦀🦀🦀🦀🦀x";
        let report = analyze(grammar, vec![input.into()], None, None).unwrap();
        let group = report.sites[0].visits[0].outcomes[0]
            .group
            .as_ref()
            .unwrap();
        assert_eq!(group.text, "…🦀🦀🦀🦀🦀🦀x");
        assert_eq!(group.highlight, [13, 14]);
    }

    #[test]
    fn profile_preserves_list_items_through_epsilon_and_separators() {
        fn lists(src: &str, input: &str) -> Vec<MatchedList> {
            let project = Project::build(src).unwrap();
            let trace = project.parse(input, None).unwrap();
            let view = Lists::new(&project, &trace);
            trace
                .branches
                .iter()
                .filter(|b| b.accepted)
                .map(|b| {
                    let root = &trace.nodes[trace.steps[b.end].stack[0]];
                    view.matched(root.children.as_ref().unwrap()[0]).unwrap()
                })
                .collect()
        }

        let nested = lists(
            "%start S; S: $sep($sep(Word, ',', +), ';'); Word: ['a'-'z']+;",
            "a,bc;d,ef;g",
        );
        assert_eq!(nested.len(), 1);
        assert_eq!(
            serde_json::to_value(&nested[0].items).unwrap(),
            serde_json::json!([["a", "bc"], ["d", "ef"], ["g"]])
        );
        assert_eq!(nested[0].spans, [[0, 4], [5, 9], [10, 11]]);
        let quoted = lists(
            "%start S; S: $sep(A, ',', trailing); A: '[' ['a'-'z' ',']+ ']';",
            "[a,b],[a,b],",
        );
        assert_eq!(quoted[0].spans, [[0, 5], [6, 11]]);
        assert_eq!(
            serde_json::to_value(&quoted[0].items).unwrap(),
            serde_json::json!(["[a,b]", "[a,b]"])
        );
        let omitted = lists(
            "%start S; S: $sep(A?, ',') | E; E: 't' | A? E '&' E; A: '!';",
            "!,,!",
        );
        assert_eq!(
            serde_json::to_value(&omitted[0].items).unwrap(),
            serde_json::json!(["!", null, "!"])
        );
        assert_eq!(omitted[0].spans, [[0, 1], [2, 2], [3, 4]]);
        let empty = lists("%start S; S: $sep(A, ','); A: ;", "");
        let mut results: Vec<_> = empty
            .iter()
            .map(|row| serde_json::to_string(&row.items).unwrap())
            .collect();
        results.sort();
        assert_eq!(results, [r#"[""]"#, "[]"]);
    }

    #[test]
    fn profile_shows_the_whole_list_for_either_recursion_direction() {
        // Typed lists extend a prefix before the final wrapper reduction.
        // The shift-only case has no competing tree to reveal that prefix.
        for item in ["Spec", "Spec(_)"] {
            let grammar =
                format!("%start S; S: Spec+ End; {item}: 'i' | 'x'; End: 'p' | 'x' 'a' | 'x' | ;");
            let report = analyze(
                &grammar,
                ["ixp", "ixa", "ix", "ixxp"].map(String::from).to_vec(),
                None,
                None,
            )
            .unwrap();
            let site = &report.sites[0];
            assert_eq!(
                site.visits[0].outcomes[0].lists[0].to_string(),
                r#"Spec+ ["i", "x"]"#
            );
            assert_eq!(
                site.visits[1].outcomes[1].lists[0].to_string(),
                r#"Spec+ ["i"]"#
            );
            assert_eq!(site.visits[2].outcomes[0].lists[0].spans, [[0, 1], [1, 2]]);
            assert_eq!(
                site.visits[3].outcomes[0].lists[0].spans,
                [[0, 1], [1, 2], [2, 3]]
            );
        }
    }

    #[test]
    fn profile_uses_the_repetition_at_the_fork_even_with_the_same_pattern_next() {
        let report = analyze(
            "%start S; S: Spec+ Spec+; Spec: 'i' | 'x';",
            vec!["ixx".into()],
            None,
            None,
        )
        .unwrap();
        let outcomes = &report.sites[0].visits[0].outcomes;
        assert_eq!(outcomes[0].lists[0].spans, [[0, 1], [1, 2]]);
        assert_eq!(outcomes[1].lists[0].spans, [[0, 1]]);
        assert_eq!(outcomes[0].lists[1].spans, [[2, 3]]);
        assert_eq!(outcomes[1].lists[1].spans, [[1, 2], [2, 3]]);
        assert_eq!(outcomes[0].detail, r#"S(Spec+ ["i", "x"] Spec+ ["x"])"#);
        assert_eq!(outcomes[1].detail, r#"S(Spec+ ["i"] Spec+ ["x", "x"])"#);

        let empty = analyze(
            "%start S; S: Spec* End; Spec: 'x'; End: 'x' | ;",
            vec!["x".into()],
            None,
            None,
        )
        .unwrap();
        let outcomes = &empty.sites[0].visits[0].outcomes;
        assert_eq!(outcomes[0].lists[0].to_string(), r#"Spec* ["x"]"#);
        assert_eq!(outcomes[1].lists[0].to_string(), "Spec* []");
    }

    #[test]
    fn profile_uses_explicit_weights_and_includes_unaffected_inputs() {
        let source = "%start S; S: Spec+ End; Spec: 'i' | 'x'; End: 'p' | 'x' 'a' | 'x' | ;";
        let samples = ["ix", "ixp", "ixa", "i"].map(String::from).to_vec();
        let base = analyze(source, samples.clone(), None, None).unwrap();
        let site = &base.sites[0];
        assert_eq!(site.repeated_shifts, 3);
        assert!(site.weighted_first.is_none());
        assert_eq!(site.costs[0].branches, [Some(1), Some(2)]);
        assert!(site.hint.contains("Spec+ → Spec+?"));
        let lazy = analyze(
            &source.replace("Spec+", "Spec+?"),
            samples.clone(),
            None,
            None,
        )
        .unwrap();
        for cost in &site.costs {
            assert_eq!(cost.first[1], lazy.samples[cost.sample].first);
        }
        let fixed = base.samples[3].first as u64;
        for (a, b, expected) in [(40, 60, [840, 860]), (20, 80, [820, 780])] {
            let weighted = analyze(source, samples.clone(), None, Some(&[0, a, b, 1])).unwrap();
            assert_eq!(
                weighted.sites[0].weighted_first.as_ref().unwrap(),
                &expected.map(|v| v + fixed)
            );
        }
        assert!(analyze(source, samples.clone(), None, Some(&[1])).is_err());
        assert!(analyze(source, samples, None, Some(&[0; 4])).is_err());
        assert!(analyze(source, vec!["i".into(); 17], None, None).is_err());
    }
}
