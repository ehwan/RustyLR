//! Merge resolved rows without resolving any conflict a second time.
//!
//! Missing reductions may only be filled if the entire added path fails
//! *before* it can shift this lookahead and the existing driver already
//! plans the token before executing actions. Never introduce planning
//! into an eager driver. Check the whole quotient, including reductions
//! added by other classes in the same trial.

use std::collections::{BTreeMap, BTreeSet};

use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::{state::IntermediateState, table::IntermediateShift};

use super::{Grammar, TerminalClass, state_minimize};

type Term = TerminalSymbol<TerminalClass>;
type Row = IntermediateState<Term, usize>;
type Rules = [(usize, usize)]; // (lhs, arity), in dispatcher order

pub(super) struct Proposal {
    pub rows: Vec<Row>,
    // Only ordinary terminal classes can enter the eager batch driver.
    added: BTreeSet<(usize, usize)>,
}

impl Proposal {
    pub fn guarded_cells(&self, compressed: &[Row]) -> Option<BTreeSet<(usize, usize)>> {
        // Chain compression only drops pure shift rows and keeps the
        // order of the others. Map reduction rows to their final indices.
        let before = self
            .rows
            .iter()
            .enumerate()
            .filter(|(_, r)| !r.reduce_map.is_empty());
        let mut after = compressed
            .iter()
            .enumerate()
            .filter(|(_, r)| !r.reduce_map.is_empty());
        let mut image = vec![None; self.rows.len()];
        for (i, a) in before {
            let (j, b) = after.next()?;
            if a.reduce_map != b.reduce_map {
                return None;
            }
            image[i] = Some(j);
        }
        if after.next().is_some() {
            return None;
        }
        self.added
            .iter()
            .map(|&(i, k)| Some((image.get(i).copied().flatten()?, k)))
            .collect()
    }
}

fn shift(row: &Row, term: Term) -> bool {
    row.shift_goto_map_term
        .binary_search_by_key(&term, |e| e.0)
        .is_ok()
}

fn reductions(row: &Row, term: Term) -> Option<&[usize]> {
    let i = row.reduce_map.binary_search_by_key(&term, |e| e.0).ok()?;
    Some(&row.reduce_map[i].1)
}

// A batch preview can use a missing action to skip a doomed branch before
// its next shift. Preserve those misses too. The first previewed state is
// reached by shifting a conflict token (possibly after reductions). A
// preview without merge actions only follows shifts from there.
fn previewed(rows: &[Row]) -> Vec<bool> {
    let mut conflicts = BTreeSet::new();
    for row in rows {
        for (t, ids) in &row.reduce_map {
            if ids.len() > 1 || shift(row, *t) {
                conflicts.insert(*t);
            }
        }
    }
    let mut protected = vec![false; rows.len()];
    if conflicts.is_empty() {
        return protected;
    }
    let mut pending = Vec::new();
    for row in rows {
        for (t, target) in &row.shift_goto_map_term {
            if conflicts.contains(t) {
                pending.push(target.state);
            }
        }
    }
    while let Some(q) = pending.pop() {
        if !std::mem::replace(&mut protected[q], true) {
            pending.extend(rows[q].shift_goto_map_term.iter().map(|e| e.1.state));
        }
    }
    protected
}

// Only forget the lookahead mask of a single production. Leave
// recovery cells, shift/reduce preferences and alternative lists intact.
fn uniform(row: &Row) -> Option<usize> {
    let [r] = row.reduce_map.first()?.1.as_slice() else {
        return None;
    };
    row.reduce_map
        .iter()
        .all(|(t, ids)| {
            ids.as_slice() == [*r] && matches!(t, Term::Terminal(_) | Term::Eof) && !shift(row, *t)
        })
        .then_some(*r)
}

fn edges_match<K: Eq>(
    a: &[(K, IntermediateShift)],
    b: &[(K, IntermediateShift)],
    image: &[usize],
) -> bool {
    a.len() == b.len()
        && a.iter().zip(b).all(|((k, e), (l, f))| {
            k == l && e.push == f.push && e.fold == f.fold && image.get(e.state) == Some(&f.state)
        })
}

struct Guard<'a> {
    input: &'a [Row],
    output: &'a [Row],
    image: &'a [usize],
    rules: &'a Rules,
    incoming: Vec<Vec<usize>>,
    goto_target: Vec<bool>,
    // A visited node records the exposed base, the goto destination and
    // the fixed token. The top alone loses the caller of a recursive rule.
    proven: BTreeSet<(usize, usize, Term, Option<Term>)>,
    budget: &'a mut usize,
}

impl Guard<'_> {
    // A stack is a path in the original graph. Pop every possible suffix,
    // ignoring symbol restrictions, before following the production's goto.
    fn advance(
        &mut self,
        from: usize,
        pop: usize,
        lhs: usize,
        witness: Option<Term>,
        todo: &mut Vec<(usize, usize, Option<Term>)>,
    ) -> Option<()> {
        let mut bases = vec![from];
        let mut prev = Vec::new();
        for _ in 0..pop {
            for &q in &bases {
                let incoming = &self.incoming[q];
                if incoming.is_empty() {
                    return None;
                }
                if incoming.len() > *self.budget {
                    *self.budget = 0;
                    return None;
                }
                *self.budget -= incoming.len();
                prev.extend_from_slice(incoming);
            }
            prev.sort_unstable();
            prev.dedup();
            std::mem::swap(&mut bases, &mut prev);
            prev.clear();
        }
        for b in bases {
            todo.push((b, self.goto(b, lhs)?, witness));
        }
        Some(())
    }

    fn goto(&self, base: usize, lhs: usize) -> Option<usize> {
        let edges = &self.input[base].shift_goto_map_nonterm;
        let i = edges.binary_search_by_key(&lhs, |e| e.0).ok()?;
        Some(edges[i].1.state)
    }

    fn blocked(&mut self, from: usize, term: Term, rule: usize) -> Option<()> {
        let (lhs, n) = self.rules[rule];
        let mut todo = Vec::new();
        // The first reduction may push an empty production. After it,
        // require nonempty reductions so only unary cycles need checking.
        // An intermediate goto can be reached only after a prefix of
        // reductions on this token. A different token need not reach it.
        // Only use a local witness when this is the query's initial row.
        let witness = (!self.goto_target[from]).then(|| self.input[from].reduce_map[0].0);
        self.advance(from, n, lhs, witness, &mut todo)?;
        let mut seen = BTreeSet::new();
        while let Some((b, mut q, mut witness)) = todo.pop() {
            let key = (b, q, term, witness);
            if self.proven.contains(&key) || !seen.insert(key) {
                continue;
            }
            // Unit reductions keep this base. A repeated top before a
            // strictly shrinking step would loop on the same token.
            let mut units = 0;
            loop {
                *self.budget = self.budget.checked_sub(1)?;
                let row = &self.output[self.image[q]];
                // Queries collect gotos even along failed reductions. A
                // witness follows the same reductions on one original
                // lookahead from the same stack, exposing the same gotos.
                if shift(row, term) || (witness.is_none() && !row.shift_goto_map_nonterm.is_empty())
                {
                    return None;
                }
                let Some(ids) = reductions(row, term) else {
                    break;
                };
                let [r] = ids else { return None };
                witness = witness
                    .filter(|&t| reductions(&self.input[q], t).is_some_and(|rs| rs.contains(r)));
                let (lhs, width) = self.rules[*r];
                match width {
                    0 => return None,
                    1 => {
                        units += 1;
                        if units >= self.input.len() {
                            return None;
                        }
                        q = self.goto(b, lhs)?;
                    }
                    _ => {
                        // The first popped frame is q. Its predecessor b
                        // is known even when q has several other callers.
                        self.advance(b, width - 1, lhs, witness, &mut todo)?;
                        break;
                    }
                }
            }
        }
        self.proven.extend(seen);
        Some(())
    }
}

// Check the actual output, independently of the partition heuristic.
// A failing token forces a split in the corresponding class. An invalid
// map or exhausted work budget discards the entire proposal.
fn check(
    input: &[Row],
    output: &[Row],
    image: &[usize],
    rules: &Rules,
    protected: &[bool],
    budget: &mut usize,
) -> Option<BTreeMap<usize, Term>> {
    if image.len() != input.len()
        || image.first() != Some(&0)
        || output
            .iter()
            .any(|r| !r.reduce_map.windows(2).all(|p| p[0].0 < p[1].0))
    {
        return None;
    }
    let mut incoming = vec![Vec::new(); input.len()];
    let mut goto_target = vec![false; input.len()];
    let mut covered = vec![false; output.len()];
    for (i, (a, &j)) in input.iter().zip(image).enumerate() {
        let b = output.get(j)?;
        if (i != 0 && j == 0)
            || a.chain.is_some()
            || b.chain.is_some()
            || a.shift_first_terms != b.shift_first_terms
            || !edges_match(&a.shift_goto_map_term, &b.shift_goto_map_term, image)
            || !edges_match(&a.shift_goto_map_nonterm, &b.shift_goto_map_nonterm, image)
            || !a
                .reduce_map
                .iter()
                .all(|(t, ids)| reductions(b, *t) == Some(ids.as_slice()))
        {
            return None;
        }
        covered[j] = true;
        for (_, e) in &a.shift_goto_map_nonterm {
            goto_target[e.state] = true;
        }
        for e in a
            .shift_goto_map_term
            .iter()
            .map(|e| e.1)
            .chain(a.shift_goto_map_nonterm.iter().map(|e| e.1))
        {
            incoming[e.state].push(i);
        }
    }
    if covered.contains(&false) {
        return None;
    }
    let mut guard = Guard {
        input,
        output,
        image,
        rules,
        incoming,
        goto_target,
        proven: BTreeSet::new(),
        budget,
    };
    let mut split = BTreeMap::new();
    for (i, (a, &j)) in input.iter().zip(image).enumerate() {
        let b = &output[j];
        if a.reduce_map == b.reduce_map || split.contains_key(&j) {
            continue;
        }
        let r = uniform(a)?;
        if protected[i] || uniform(b) != Some(r) {
            return None;
        }
        for (t, _) in &b.reduce_map {
            if reductions(a, *t).is_none() && guard.blocked(i, *t, r).is_none() {
                if *guard.budget == 0 {
                    return None;
                }
                split.insert(j, *t);
                break;
            }
        }
    }
    Some(split)
}

impl Grammar {
    /// Conflict search always plans. Recovery can also use a compiled
    /// prefix, except with locations that exclude that driver. Keep this
    /// condition independent of state counts and layout choices that a
    /// merge could change. EOF is always planned separately.
    fn plans_terminals(&self, rows: &[Row]) -> bool {
        rows.iter().any(|row| {
            row.reduce_map
                .iter()
                .any(|(t, rules)| rules.len() > 1 || shift(row, *t))
        }) || (self.error_used
            && rows.iter().any(|row| shift(row, Term::Error))
            && (self.custom_location
                || crate::grammar::input::is_integer_range(&self.location_typename)))
    }

    pub(super) fn lookahead_candidates(&self, rows: &[Row]) -> Vec<Proposal> {
        // Merge actions can compare whole stack identities. A quotient
        // can change their participants even with identical shift paths.
        if !self.merges.is_empty() || rows.len() < 3 {
            return Vec::new();
        }
        let rules: Vec<_> = self
            .builder
            .rules
            .iter()
            .map(|p| (p.rule.lhs, p.rule.rhs.len()))
            .collect();
        let protected = previewed(rows);
        // Partition before refinement. Rejecting a whole quotient after
        // widening would lose independent EOF-only merges in the same SCC.
        // Uniform rows contain only real keys followed by an optional EOF.
        let planned = self.plans_terminals(rows);
        let mut masks = [false; 2];
        let mut ids = BTreeMap::new();
        let classes: Vec<_> = rows
            .iter()
            .zip(&protected)
            .map(|(row, &skip)| {
                if skip {
                    return None;
                }
                let rule = uniform(row)?;
                let real = if planned {
                    0
                } else {
                    row.reduce_map
                        .partition_point(|(t, _)| matches!(t, Term::Terminal(_)))
                };
                let next = ids.len();
                let (class, first) = *ids
                    .entry((rule, &row.reduce_map[..real]))
                    .or_insert((next, &row.reduce_map));
                let family = usize::from(rules[rule].1 == 0);
                masks[family] |= first != &row.reduce_map;
                Some((class, family))
            })
            .collect();
        if masks == [false, false] {
            return Vec::new();
        }
        // An added empty reduction can block a different class's proof.
        // Try the two families separately as well as together, even when
        // the combined proposal passed: refinement need not be monotone.
        let mut candidates = Vec::new();
        for allowed in [[true, true], [true, false], [false, true]] {
            if allowed != [true, true] && masks != [true, true] {
                break;
            }
            let image = state_minimize::partition(rows, |i| {
                let (class, family) = classes[i]?;
                allowed[family].then_some(class)
            });
            if let Some(rows) = trial(rows, &rules, &protected, image) {
                if rows.added.is_empty() || (planned && self.plans_terminals(&rows.rows)) {
                    candidates.push(rows);
                }
            }
        }
        candidates
    }
}

fn trial(
    rows: &[Row],
    rules: &Rules,
    protected: &[bool],
    mut image: Vec<usize>,
) -> Option<Proposal> {
    // Limits bound generator work only. Never accept on a cutoff.
    let mut budget = 1_000_000usize;
    for _ in 0..32 {
        if image.iter().copied().max()? + 1 == rows.len() {
            return None;
        }
        let mut candidate = state_minimize::compact(rows.to_vec(), &image);
        for (row, &j) in rows.iter().zip(&image) {
            let reductions = &mut candidate[j].reduce_map;
            if *reductions != row.reduce_map {
                reductions.extend_from_slice(&row.reduce_map);
            }
        }
        for row in &mut candidate {
            row.reduce_map.sort_unstable();
            row.reduce_map.dedup();
        }
        let split = check(rows, &candidate, &image, rules, protected, &mut budget)?;
        if split.is_empty() {
            let mut added = BTreeSet::new();
            for (a, &j) in rows.iter().zip(&image) {
                for (t, _) in &candidate[j].reduce_map {
                    if let Term::Terminal(k) = *t {
                        if reductions(a, *t).is_none() {
                            added.insert((j, k));
                        }
                    }
                }
            }
            return Some(Proposal {
                rows: candidate,
                added,
            });
        }

        // Separate only the states that disagree on the failed cell.
        // Retain independent groups and propagate splits through cycles.
        let mut classes = BTreeMap::new();
        for (i, j) in image.iter_mut().enumerate() {
            let present = split
                .get(j)
                .is_some_and(|&t| reductions(&rows[i], t).is_some());
            let next = classes.len();
            *j = *classes.entry((*j, present)).or_insert(next);
        }
        state_minimize::refine(rows, &mut image);
    }
    None
}

#[cfg(test)]
mod tests {
    use super::*;
    use rusty_lr_core::TerminalSymbol::Terminal as T;

    fn edge(dst: usize) -> IntermediateShift {
        IntermediateShift::new(dst, false)
    }

    // The same production is complete in three contexts. The third
    // caller can shift terminal 1, but that reduction was discarded.
    fn three_callers() -> Vec<Row> {
        let mut rows = vec![
            Row {
                shift_goto_map_term: vec![],
                shift_goto_map_nonterm: vec![],
                reduce_map: vec![],
                shift_first_terms: vec![],
                chain: None,
                ruleset: vec![],
            };
            12
        ];
        rows[0]
            .shift_goto_map_term
            .push((Term::VirtualStart(0), edge(1)));
        for i in 0..3 {
            rows[1].shift_goto_map_term.push((T(i), edge(2 + i)));
            rows[2 + i].shift_goto_map_term.push((T(3), edge(5 + i)));
            rows[2 + i].shift_goto_map_nonterm.push((0, edge(8 + i)));
            rows[5 + i].reduce_map.push((T(i), vec![0]));
            rows[8 + i].shift_goto_map_term.push((T(i), edge(11)));
        }
        rows[10].shift_goto_map_term.insert(0, (T(1), edge(11)));
        rows
    }

    #[test]
    fn split_only_the_incompatible_part_of_one_class() {
        let rows = three_callers();
        let image = state_minimize::partition(&rows, |i| uniform(&rows[i]));
        assert_eq!(image[5], image[6]);
        assert_eq!(image[6], image[7]);
        let proposal = trial(&rows, &[(0, 1)], &previewed(&rows), image).unwrap();
        assert_eq!(
            proposal.guarded_cells(&proposal.rows),
            Some(proposal.added.clone())
        );
        let mut missing = proposal.rows.clone();
        missing[5].reduce_map.clear();
        assert_eq!(proposal.guarded_cells(&missing), None);
        let mut extra = proposal.rows.clone();
        extra[0].reduce_map.push((T(0), vec![0]));
        assert_eq!(proposal.guarded_cells(&extra), None);
        let merged = proposal.rows;
        assert_eq!(merged.len(), 11);
        let dest = |base: usize| merged[base].shift_goto_map_term[0].1.state;
        assert_eq!(dest(2), dest(4));
        assert_eq!(proposal.added, BTreeSet::from([(dest(2), 0), (dest(2), 2)]));
        assert_ne!(dest(2), dest(3));
        assert_eq!(
            merged[dest(2)].reduce_map,
            [(T(0), vec![0]), (T(2), vec![0])]
        );
    }

    #[cfg(feature = "verification-tests")]
    #[test]
    fn replay_accepts_the_split_and_rejects_the_whole_union() {
        use crate::grammar::verification::check_merge;
        let rows = three_callers();
        let image = state_minimize::partition(&rows, |i| uniform(&rows[i]));
        let mut full = state_minimize::compact(rows.clone(), &image);
        full[image[5]].reduce_map = (0..3).map(|i| (T(i), vec![0])).collect();
        let reason = check_merge(&rows, &full, &[(0, 1)]).unwrap_err();
        assert!(reason.contains("unproven lookahead merge"), "{reason}");
        let mut merged = trial(&rows, &[(0, 1)], &previewed(&rows), image)
            .unwrap()
            .rows;
        check_merge(&rows, &merged, &[(0, 1)]).unwrap();
        check_merge(&rows, &merged, &[(0, 4)]).unwrap_err();
        let target = merged[2].shift_goto_map_term[0].1.state;
        merged[target].reduce_map.pop();
        let reason = check_merge(&rows, &merged, &[(0, 1)]).unwrap_err();
        assert!(reason.contains("changed an existing action"), "{reason}");
    }

    fn extension(rows: &[Row], rules: &Rules, budget: usize) -> Option<BTreeMap<usize, Term>> {
        let mut extended = rows.to_vec();
        extended[5].reduce_map.push((T(1), vec![0]));
        extended[5].reduce_map.sort_unstable();
        let image: Vec<_> = (0..rows.len()).collect();
        let mut fuel = budget;
        check(rows, &extended, &image, rules, &previewed(rows), &mut fuel)
    }

    #[test]
    fn a_query_can_reach_the_same_goto_on_eof() {
        let mut rows = three_callers();
        rows[5].reduce_map[0].0 = Term::Eof;
        rows[8].shift_goto_map_term[0].0 = Term::Eof;
        rows[8].shift_goto_map_nonterm.push((1, edge(11)));
        assert!(extension(&rows, &[(0, 1)], 100).unwrap().is_empty());
        // A real shift on the extra lookahead still invalidates the merge.
        rows[8].shift_goto_map_term[0].0 = T(1);
        assert_eq!(
            extension(&rows, &[(0, 1)], 100).unwrap().get(&5),
            Some(&T(1))
        );
    }

    #[test]
    fn reject_a_new_shift_through_a_chain_and_a_zero_input_cycle() {
        let mut rows = three_callers();
        let rules = [(0, 1), (1, 1)];
        assert!(extension(&rows, &rules, 100).unwrap().is_empty());
        assert!(extension(&rows, &rules, 0).is_none());
        rows[8].reduce_map.push((T(1), vec![1]));
        let bad = BTreeMap::from([(5, T(1))]);
        // Missing goto, a successful continuation and a unit cycle.
        assert_eq!(extension(&rows, &rules, 100).unwrap(), bad);
        rows[2].shift_goto_map_nonterm.push((1, edge(9)));
        assert_eq!(extension(&rows, &rules, 100).unwrap(), bad);
        rows[2].shift_goto_map_nonterm[1].1 = edge(8);
        assert_eq!(extension(&rows, &rules, 100).unwrap(), bad);
        rows[2].shift_goto_map_nonterm[1].1 = edge(11);
        assert!(extension(&rows, &rules, 100).unwrap().is_empty());
        assert_eq!(extension(&rows, &[(0, 1), (1, 0)], 100).unwrap(), bad);
        assert_eq!(extension(&rows, &[(0, 4), (1, 1)], 100).unwrap(), bad);
    }

    #[test]
    fn a_local_witness_cannot_restart_after_a_goto() {
        let mut rows = three_callers();
        let rules = [(0, 1), (1, 1)];
        rows[8].shift_goto_map_nonterm.push((2, edge(11)));
        // Starting at 5, the original token 0 already exposes symbol 2.
        assert!(extension(&rows, &rules, 100).unwrap().is_empty());
        // Now row 5 can also follow a reduction on 1 from row 12.
        // A query from 12 cannot follow 0, so adding 1 at 5 would
        // newly expose symbol 2 even though no shift is reachable.
        let mut prefix = rows[11].clone();
        prefix.reduce_map.push((T(1), vec![1]));
        rows.push(prefix);
        rows[2].shift_goto_map_term.push((T(4), edge(12)));
        rows[2].shift_goto_map_nonterm.push((1, edge(5)));
        assert_eq!(extension(&rows, &rules, 100).unwrap().get(&5), Some(&T(1)));
    }

    #[test]
    fn preview_preserves_the_first_miss_after_a_conflict() {
        let mut rows = three_callers();
        rows[1].reduce_map.push((T(0), vec![1]));
        let guarded = previewed(&rows);
        assert!(guarded[2] && guarded[5]);
        assert!(!guarded[6]);
        assert!(extension(&rows, &[(0, 1), (1, 1)], 100).is_none());
    }

    #[test]
    fn reject_duplicate_cells_and_uncovered_rows() {
        let rows = three_callers();
        let image: Vec<_> = (0..rows.len()).collect();
        let check_rows = |candidate: &[Row]| {
            check(
                &rows,
                candidate,
                &image,
                &[(0, 1)],
                &previewed(&rows),
                &mut 100,
            )
        };
        let mut duplicate = rows.clone();
        duplicate[5].reduce_map.push((T(0), vec![0]));
        assert!(check_rows(&duplicate).is_none());
        let mut extra = rows.clone();
        extra.push(rows[1].clone());
        assert!(check_rows(&extra).is_none());
    }
}
