//! Keep original states distinct. A partition is only a proposal for sharing
//! storage. A varying transition must preserve the caller on every path,
//! including paths around a cycle and paths arriving from another block.

use super::encode::Row;
use std::collections::{BTreeMap, btree_map::Entry};

impl Row {
    fn targets(&self) -> impl Iterator<Item = u16> + '_ {
        self.shifts
            .iter()
            .map(|e| e.dst)
            .chain(self.gotos.iter().map(|e| e.dst))
    }

    // Only a pure, single production may vary in lookahead membership.
    fn uniform(&self) -> Option<u16> {
        let [rule] = self.reductions.first()?.rules[..] else {
            return None;
        };
        (self.preferences.is_empty()
            && self.reductions.iter().all(|r| {
                r.rules == [rule]
                    && matches!(r.term.0, 0 | 2)
                    && !self.shifts.iter().any(|s| s.term == r.term)
            }))
        .then_some(rule)
    }
}

fn classify<K: Ord>(keys: impl Iterator<Item = K>) -> Vec<usize> {
    let mut ids = BTreeMap::new();
    keys.map(|key| {
        let next = ids.len();
        *ids.entry(key).or_insert(next)
    })
    .collect()
}

fn partition(rows: &[Row]) -> Vec<usize> {
    // Like state_minimize::partition, but after final numbering and chain
    // compression. Pin every chain, which otherwise looks like an empty row.
    let mut ids = classify(rows.iter().enumerate().map(|(i, r)| {
        let rule = r.uniform();
        (
            (i == 0 || r.chain.is_some()).then_some(i),
            rule,
            rule.is_none().then_some(&r.reductions),
            &r.preferences,
            r.shifts
                .iter()
                .map(|e| (e.term, e.push, e.fold))
                .collect::<Vec<_>>(),
            r.gotos
                .iter()
                .map(|e| (e.nt, e.push, e.fold))
                .collect::<Vec<_>>(),
        )
    }));
    loop {
        let next = classify(rows.iter().enumerate().map(|(i, r)| {
            (
                ids[i],
                r.targets().map(|q| ids[q as usize]).collect::<Vec<_>>(),
            )
        }));
        if ids == next {
            return ids;
        }
        ids = next;
    }
}

pub(super) fn blocks(rows: &[Row]) -> Vec<Vec<u16>> {
    let ids = partition(rows);
    let n = ids.iter().max().unwrap() + 1;
    let mut groups = vec![Vec::new(); n];
    for (i, &b) in ids.iter().enumerate() {
        groups[b].push(i as u16);
    }

    // A bijection gives constraints in both directions. Keep the reverse
    // links even for blocks reached only through a goto.
    let mut links = vec![Vec::new(); n];
    let mut valid = vec![true; n];
    for (b, group) in groups.iter().enumerate() {
        if !(2..=32).contains(&group.len()) {
            valid[b] = false;
            continue;
        }
        let mut targets: Vec<_> = group.iter().map(|&q| rows[q as usize].targets()).collect();
        while let Some(dst) = targets[0].next() {
            let mut dests = vec![dst];
            dests.extend(targets[1..].iter_mut().map(|it| it.next().unwrap()));
            if dests.iter().all(|&q| q == dst) {
                continue;
            }
            let t = ids[dst as usize];
            let inverse: BTreeMap<_, _> =
                dests.iter().copied().zip(group.iter().copied()).collect();
            if group.len() != groups[t].len() || inverse.len() != group.len() {
                valid[b] = false;
                continue;
            }
            let forward: BTreeMap<_, _> = group.iter().copied().zip(dests).collect();
            links[b].push((t, forward));
            links[t].push((b, inverse));
        }
    }

    // A failed component falls back together. Otherwise a predecessor may
    // carry its caller into a block that has already been split.
    let mut order = BTreeMap::<usize, Vec<u16>>::new();
    for (root, group) in groups.iter().enumerate() {
        if order.contains_key(&root) {
            continue;
        }
        order.insert(root, group.clone());
        let mut todo = vec![root];
        let mut component = Vec::new();
        let mut ok = true;
        while let Some(b) = todo.pop() {
            component.push(b);
            ok &= valid[b];
            for (t, perm) in &links[b] {
                let proposed = order[&b].iter().map(|q| perm[q]).collect::<Vec<_>>();
                match order.entry(*t) {
                    Entry::Vacant(entry) => {
                        entry.insert(proposed);
                        todo.push(*t);
                    }
                    Entry::Occupied(entry) => ok &= *entry.get() == proposed,
                }
            }
        }
        for b in component {
            valid[b] = ok;
        }
    }
    let mut blocks = Vec::new();
    for (i, &b) in ids.iter().enumerate() {
        if !valid[b] {
            blocks.push(vec![i as u16]);
        } else if groups[b][0] as usize == i {
            blocks.push(order.remove(&b).unwrap());
        }
    }
    blocks
}
