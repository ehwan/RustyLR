//! Convert the final symbolic rows of an already verified certificate. Neither
//! the direct interpreter (zero can mean conflict) nor a widened lookahead
//! predicts which alternatives belong to an original cell.
use super::*;
use serde::Deserialize;
use std::collections::BTreeMap;

type Symbol = (u16, u16);

#[derive(Deserialize)]
pub struct Source {
    pub terminals: usize,
    pub starts: usize,
    pub nonterms: usize,
    pub(super) states: Vec<Row>,
}

#[derive(Deserialize)]
pub(super) struct Row {
    pub shifts: Vec<Shift>,
    pub gotos: Vec<Goto>,
    pub reductions: Vec<Reduction>,
    pub preferences: Vec<Symbol>,
    pub chain: Option<Chain>,
}

#[derive(Deserialize)]
pub(super) struct Shift {
    pub term: Symbol,
    pub dst: u16,
    pub push: bool,
    pub fold: [u16; 3],
}

#[derive(Deserialize)]
pub(super) struct Goto {
    pub nt: u16,
    pub dst: u16,
    pub push: bool,
    pub fold: [u16; 3],
}

#[derive(Deserialize, PartialEq, Eq, PartialOrd, Ord)]
pub(super) struct Reduction {
    pub term: Symbol,
    pub rules: Vec<u16>,
    pub first: bool,
}

#[derive(Deserialize)]
pub(super) struct Chain {
    dst: u16,
    steps: Vec<(Symbol, bool)>,
}

/// The control indexes the same words directly by physical state. It uses
/// the same rule, fold and chain dictionaries as the candidate.
pub struct Control {
    width: usize,
    nonterms: usize,
    terms: Vec<u32>,
    gotos: Vec<u16>,
    common: usize,
}

impl Control {
    pub fn sparse(&self) -> Sparse {
        Sparse::pack(
            &self.terms,
            &self.gotos,
            self.width,
            self.nonterms,
            self.bytes(),
        )
    }

    #[inline]
    pub fn action_word(&self, state: u16, key: usize) -> u32 {
        self.terms[state as usize * self.width + key]
    }

    #[inline]
    pub fn goto_word(&self, state: u16, key: usize) -> u16 {
        self.gotos
            .get(state as usize * self.nonterms + key)
            .copied()
            .unwrap_or(0)
    }

    pub fn bytes(&self) -> usize {
        self.common + size_of_val(&self.terms[..]) + size_of_val(&self.gotos[..])
    }
}

fn edge(dst: u16, push: bool) -> u16 {
    (dst + 1) | if push { PUSH } else { 0 }
}

fn trim(rows: &mut Vec<u16>, width: usize) {
    let used = rows
        .iter()
        .rposition(|&e| e != 0)
        .map_or(0, |i| i / width + 1);
    rows.truncate(used * width);
}

impl Source {
    /// Read the final symbolic table of an already validated certificate.
    /// Run the original verifier first. The encoder relies on its bounds.
    pub fn from_certificate(bytes: &[u8]) -> Result<Self, String> {
        let mut records: Vec<(String, serde_json::Value)> =
            serde_json::from_slice(bytes).map_err(|e| e.to_string())?;
        if !records
            .first()
            .is_some_and(|(k, v)| k == "version" && v == 4)
        {
            return Err("expected a version 4 generator certificate".into());
        }
        let Some((name, mut payload)) = records.pop() else {
            return Err("empty certificate".into());
        };
        if name != "encoding" {
            return Err("expected a final encoding record".into());
        }
        serde_json::from_value(payload["source"].take()).map_err(|e| e.to_string())
    }

    pub fn width(&self) -> usize {
        self.terminals + 2 + self.starts
    }

    pub fn states(&self) -> usize {
        self.states.len()
    }

    pub fn positions(&self) -> usize {
        self.states
            .iter()
            .map(|r| r.chain.as_ref().map_or(1, |c| c.steps.len()))
            .sum()
    }

    /// Exhaustive round trip, including empty cells and non-head positions.
    /// Run outside the measured region on the same image used for timing.
    /// Return the checked sparse projections for size and timing comparisons.
    pub fn check(&self, control: &Control, image: &Image) -> (Sparse, Sparse) {
        let plain = control.sparse();
        let shared = image.sparse();
        assert_eq!(self.states(), image.members.len());
        for (i, row) in self.states.iter().enumerate() {
            let q = i as u16;
            let a = image.address(q).unwrap();
            assert_eq!(image.state(a), Some(q));
            let (b, c) = image.parts(a);
            assert_eq!(image.at(b, c), Some(a));
            for key in 0..self.width() {
                let native = image.action_word(a, key);
                assert_eq!(image.physical_word(native), control.action_word(q, key));
                assert_eq!(
                    plain.word::<false>(q, key as u16),
                    control.action_word(q, key)
                );
                assert_eq!(shared.resolved::<false>(image, a, key as u16), native);
            }
            for key in 0..self.nonterms {
                let native = u32::from(image.goto_word(a, key));
                assert_eq!(
                    image.physical_word(native),
                    u32::from(control.goto_word(q, key))
                );
                assert_eq!(
                    plain.word::<true>(q, key as u16),
                    u32::from(control.goto_word(q, key))
                );
                assert_eq!(shared.resolved::<true>(image, a, key as u16), native);
            }
            let len = row.chain.as_ref().map_or(1, |c| c.steps.len());
            for offset in 0..len {
                let pos = (q, offset as u16);
                let cursor = image.cursor(pos).unwrap();
                assert_eq!(image.position(cursor), Some(pos));
                for key in 0..self.width() {
                    let sh = row.shifts.iter().find(|s| self.key(s.term) == key);
                    let red = row.reductions.iter().find(|r| self.key(r.term) == key);
                    let shift = if let Some(c) = &row.chain {
                        let (term, push) = c.steps[offset];
                        let dst = if offset + 1 == len {
                            (c.dst, 0)
                        } else {
                            (q, pos.1 + 1)
                        };
                        (self.key(term) == key).then_some((dst, push))
                    } else {
                        sh.map(|s| ((s.dst, 0), s.push))
                    };
                    let expected = (shift.is_some() || red.is_some()).then(|| Action {
                        shift,
                        fold: sh.map_or([0; 3], |s| s.fold),
                        rules: red.map_or(&[][..], |r| &r.rules),
                        shift_first: red.is_some_and(|r| r.first),
                    });
                    assert_eq!(image.action(pos, key), expected, "action {pos:?} on {key}");
                }
                for key in 0..self.nonterms {
                    let expected = row
                        .gotos
                        .iter()
                        .find(|g| g.nt as usize == key)
                        .map(|g| ((g.dst, 0), g.push));
                    assert_eq!(image.goto(pos, key), expected, "goto {pos:?} on {key}");
                }
            }
        }
        (plain, shared)
    }

    fn key(&self, (kind, index): Symbol) -> usize {
        match kind {
            0 => index as usize,
            1 => self.terminals,
            2 => self.terminals + 1,
            3 => self.terminals + 2 + index as usize,
            _ => unreachable!("unverified terminal"),
        }
    }

    pub fn encode(&self) -> Result<(Control, Image), &'static str> {
        let width = self.width();
        let nonterms = self.nonterms;
        let n = self.states();
        if n == 0
            || n > INDEX as usize
            || width > u16::MAX as usize
            || !(1..=65535).contains(&nonterms)
        {
            return Err("unsupported dimensions");
        }
        let mut image = Image {
            width,
            nonterms,
            block_bits: 0,
            addresses: vec![Address::default(); n],
            bases: vec![0],
            members: Vec::with_capacity(n),
            masks: Vec::new(),
            terms: Vec::new(),
            gotos: Vec::new(),
            details: vec![Detail::default()],
            spans: vec![0],
            steps: Vec::new(),
        };
        let mut control = Control {
            width,
            nonterms,
            terms: vec![0; n * width],
            gotos: vec![0; n * nonterms],
            common: 0,
        };
        let mut ids = BTreeMap::from([(Detail::default(), 0)]);
        for (q, row) in self.states.iter().enumerate() {
            let mut cells = BTreeMap::<usize, (u16, Detail)>::new();
            for sh in &row.shifts {
                let detail = Detail {
                    fold: sh.fold,
                    ..Detail::default()
                };
                cells.insert(self.key(sh.term), (edge(sh.dst, sh.push), detail));
            }
            for r in &row.reductions {
                let detail = &mut cells.entry(self.key(r.term)).or_default().1;
                detail.rules = r.rules.as_slice().into();
                detail.first = r.first;
            }
            // An independent preference with no reduction cannot be encoded.
            if !row.preferences.iter().copied().eq(row
                .reductions
                .iter()
                .filter(|r| r.first)
                .map(|r| r.term))
            {
                return Err("unpaired shift preference");
            }
            for (key, (dst, detail)) in cells {
                let id = *ids.entry(detail.clone()).or_insert_with(|| {
                    image.details.push(detail);
                    image.details.len() - 1
                });
                if id >= 1 << 15 {
                    return Err("too many distinct action payloads");
                }
                control.terms[q * width + key] = (id as u32) << 16 | u32::from(dst);
            }
            for g in &row.gotos {
                if g.fold != [0; 3] {
                    return Err("unsupported goto fold");
                }
                control.gotos[q * nonterms + g.nt as usize] = edge(g.dst, g.push);
            }
        }
        trim(&mut control.gotos, nonterms);
        image.pack(self, &control, partition::blocks(&self.states))?;
        control.common = image.payload_bytes(n);
        Ok((control, image))
    }
}

impl Image {
    fn pack(
        &mut self,
        source: &Source,
        control: &Control,
        groups: Vec<Vec<u16>>,
    ) -> Result<(), &'static str> {
        self.block_bits = (groups.len() + 1).next_power_of_two().trailing_zeros() as u16;
        for (b, group) in groups.iter().enumerate() {
            for (c, &q) in group.iter().enumerate() {
                let code = (c << self.block_bits) | (b + 1);
                if code > INDEX as usize {
                    return Err("caller address exceeds 14 bits");
                }
                self.addresses[q as usize] = Address(code as u16);
            }
            self.members.extend(group);
            self.bases.push(self.members.len() as u16);
        }
        let mut masks = BTreeMap::new();
        for group in groups {
            if let Some(chain) = &source.states[group[0] as usize].chain {
                assert_eq!(group.len(), 1);
                for (i, &(symbol, push)) in chain.steps.iter().enumerate() {
                    let mut dst = if push { PUSH } else { 0 };
                    if i + 1 == chain.steps.len() {
                        dst |= self.addresses[chain.dst as usize].0;
                    }
                    self.steps.push((source.key(symbol) as u16, dst));
                }
            }
            self.spans.push(
                self.steps
                    .len()
                    .try_into()
                    .map_err(|_| "too many chain steps")?,
            );
            for k in 0..self.width {
                let word = self.factor(&group, |q| control.action_word(q, k), &mut masks)?;
                self.terms.push(word);
            }
            for k in 0..self.nonterms {
                let word =
                    self.factor(&group, |q| u32::from(control.goto_word(q, k)), &mut masks)?;
                self.gotos
                    .push(word.try_into().map_err(|_| "conditional goto")?);
            }
        }
        trim(&mut self.gotos, self.nonterms);
        Ok(())
    }

    fn factor(
        &mut self,
        group: &[u16],
        cell: impl Fn(u16) -> u32,
        masks: &mut BTreeMap<u32, u16>,
    ) -> Result<u32, &'static str> {
        let first = cell(group[0]);
        let low = first as u16;
        if group[1..].iter().all(|&q| cell(q) == first) {
            if low == 0 {
                return Ok(first);
            }
            let target = self.addresses[((low & INDEX) - 1) as usize];
            return Ok((first & 0xffff_8000) | u32::from(target.0));
        }
        if low != 0 {
            // Alignment is a proposal. Recheck every target, push and action.
            let (block, _) = self.parts(self.addresses[((low & INDEX) - 1) as usize]);
            let carried = (first & 0xffff_8000) | u32::from(CARRY | (block + 1));
            if self.members(block as usize).len() != group.len()
                || !group.iter().enumerate().all(|(c, &q)| {
                    cell(q)
                        == (first & 0xffff_8000) | u32::from(self.members(block as usize)[c] + 1)
                })
            {
                return Err("unaligned edge");
            }
            return Ok(carried);
        }
        let mut mask = 0;
        let mut reduction = 0;
        for (c, &q) in group.iter().enumerate() {
            let word = cell(q);
            if word == 0 {
                continue;
            }
            if word as u16 != 0
                || (reduction != 0 && word != reduction)
                || self.details[(word >> 16) as usize].rules.len() != 1
            {
                return Err("nonuniform reduction");
            }
            reduction = word;
            mask |= 1 << c;
        }
        let id = if let Some(&id) = masks.get(&mask) {
            id
        } else {
            let id = self.masks.len().try_into().map_err(|_| "too many masks")?;
            self.masks.push(mask);
            masks.insert(mask, id);
            id
        };
        Ok(MASK | reduction | u32::from(id))
    }
}
