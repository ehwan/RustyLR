//! A table experiment, independent of the RustyLR execution engine.
//! Only the encoder constructs images. The Lean reader checks serialized images
//! against the original certificate without trusting the partition or encoder.

mod encode;
mod partition;
mod sparse;
#[cfg(test)]
mod tests;

use serde::Serialize;
use std::mem::size_of_val;

pub use encode::{Control, Source};
pub use sparse::Sparse;

/// Physical LR state and position in its shift chain. Ordinary offsets are zero.
pub type Position = (u16, u16);

/// A block and its local caller number. The chain offset travels separately.
pub type Address = (u16, u16);

#[derive(Clone, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Serialize)]
struct Detail {
    fold: [u16; 3],
    rules: Box<[u16]>,
    first: bool,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Action<'a> {
    pub shift: Option<(Position, bool)>,
    pub fold: [u16; 3],
    pub rules: &'a [u16],
    pub shift_first: bool,
}

// An edge stores (index + 1), so even a non-pushing edge to state zero
// differs from a miss. CARRY stores a block's base in the inverse map.
// MASK replaces the entire low half of a pure reduction by a mask index.
const PUSH: u16 = 1 << 15;
const CARRY: u16 = 1 << 14;
const INDEX: u16 = CARRY - 1;
const MASK: u32 = 1 << 31;

#[derive(Default, Serialize)]
pub struct Image {
    width: usize,
    nonterms: usize,
    addresses: Vec<Address>,
    bases: Vec<u16>,
    members: Vec<u16>,
    masks: Vec<u32>,
    terms: Vec<u32>,
    gotos: Vec<u16>,
    details: Vec<Detail>,
    // A span per original state. Internal steps have no explicit destination.
    spans: Vec<u16>,
    steps: Vec<(u16, u16)>,
}

impl Image {
    pub fn blocks(&self) -> usize {
        self.bases.len() - 1
    }

    pub fn members(&self, block: usize) -> &[u16] {
        &self.members[self.bases[block] as usize..self.bases[block + 1] as usize]
    }

    pub fn address(&self, state: u16) -> Option<Address> {
        self.addresses.get(state as usize).copied()
    }

    pub fn state(&self, (block, caller): Address) -> Option<u16> {
        let b = block as usize;
        (b < self.blocks()).then(|| self.members(b).get(caller as usize).copied())?
    }

    #[inline]
    fn resolve(&self, edge: u16, caller: u16) -> u16 {
        if edge & CARRY == 0 {
            return edge;
        }
        let base = (edge & INDEX) - 1;
        (edge & PUSH) | (self.members[(base + caller) as usize] + 1)
    }

    /// Resolve one ordinary action. The input address and key must come from
    /// this image. The resulting word uses the same detail IDs as the control.
    #[inline]
    pub fn action_word(&self, (block, caller): Address, key: usize) -> u32 {
        let word = self.terms[block as usize * self.width + key];
        self.resolve_action(word, caller)
    }

    #[inline]
    fn resolve_action(&self, word: u32, caller: u16) -> u32 {
        if word & (MASK | u32::from(CARRY)) == 0 {
            return word;
        }
        if word & MASK != 0 {
            let present = self.masks[word as u16 as usize] & (1 << caller) != 0;
            return if present { word & 0x7fff_0000 } else { 0 };
        }
        (word & 0xffff_0000) | u32::from(self.resolve(word as u16, caller))
    }

    /// Resolve one goto. A suffix of entirely empty goto rows is implicit.
    #[inline]
    pub fn goto_word(&self, (block, caller): Address, key: usize) -> u16 {
        let index = block as usize * self.nonterms + key;
        self.resolve(self.gotos.get(index).copied().unwrap_or(0), caller)
    }

    fn span(&self, q: u16) -> &[(u16, u16)] {
        let i = q as usize;
        &self.steps[self.spans[i] as usize..self.spans[i + 1] as usize]
    }

    /// The expanded action at a physical position. A missing key is a miss,
    /// including a wrong terminal in the middle of a compressed chain.
    pub fn action(&self, (q, offset): Position, key: usize) -> Option<Action<'_>> {
        let address = self.address(q)?;
        if key >= self.width {
            return None;
        }
        let chain = self.span(q);
        let (word, next) = if chain.is_empty() {
            if offset != 0 {
                return None;
            }
            let word = self.action_word(address, key);
            if word == 0 {
                return None;
            }
            (word, destination(word as u16))
        } else {
            let &(term, edge) = chain.get(offset as usize)?;
            if term as usize != key {
                return None;
            }
            let next = destination(edge).unwrap_or(((q, offset + 1), edge & PUSH != 0));
            (0, Some(next))
        };
        let detail = &self.details[(word >> 16) as usize];
        Some(Action {
            shift: next,
            fold: detail.fold,
            rules: &detail.rules,
            shift_first: detail.first,
        })
    }

    pub fn goto(&self, (q, offset): Position, key: usize) -> Option<(Position, bool)> {
        if offset != 0 || key >= self.nonterms {
            return None;
        }
        destination(self.goto_word(self.address(q)?, key))
    }

    /// Resident element bytes, including padding and the borrowed rule lists.
    /// Excludes Vec headers and spare capacity. The control indexes by state
    /// directly and has no need for either map.
    pub fn bytes(&self) -> usize {
        let bytes = size_of_val(&self.terms[..])
            + size_of_val(&self.gotos[..])
            + size_of_val(&self.details[..])
            + self
                .details
                .iter()
                .map(|d| size_of_val(&d.rules[..]))
                .sum::<usize>()
            + size_of_val(&self.spans[..])
            + size_of_val(&self.steps[..]);
        bytes + self.directory_bytes()
    }

    pub fn directory_bytes(&self) -> usize {
        size_of_val(&self.addresses[..])
            + size_of_val(&self.bases[..])
            + size_of_val(&self.members[..])
            + size_of_val(&self.masks[..])
    }

    pub fn sparse(&self) -> Sparse {
        Sparse::pack(
            &self.terms,
            &self.gotos,
            self.width,
            self.nonterms,
            self.bytes(),
        )
    }
}

fn destination(edge: u16) -> Option<(Position, bool)> {
    (edge & INDEX)
        .checked_sub(1)
        .map(|q| ((q, 0), edge & PUSH != 0))
}
