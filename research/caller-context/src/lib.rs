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
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Serialize)]
pub struct Address(pub u16);

/// Address of a shared row and the original offset within its shift chain.
pub type Cursor = (Address, u16);

#[derive(Clone, Debug, Default, PartialEq, Eq, PartialOrd, Ord, Serialize)]
struct Detail {
    fold: [u16; 3],
    rules: Box<[u16]>,
    first: bool,
}

#[derive(Clone, Debug, Eq, PartialEq)]
pub struct Action<'a, Q = u16> {
    pub shift: Option<((Q, u16), bool)>,
    pub fold: [u16; 3],
    pub rules: &'a [u16],
    pub shift_first: bool,
}

// In the control a destination is q + 1. In the candidate it is a nonzero
// Address. CARRY supplies the caller bits of the source address.
// MASK replaces the entire low half of a pure reduction by a mask index.
const PUSH: u16 = 1 << 15;
const CARRY: u16 = 1 << 14;
const INDEX: u16 = CARRY - 1;
const MASK: u32 = 1 << 31;

#[derive(Serialize)]
pub struct Image {
    width: usize,
    nonterms: usize,
    block_bits: u16,
    addresses: Vec<Address>,
    bases: Vec<u16>,
    members: Vec<u16>,
    masks: Vec<u32>,
    terms: Vec<u32>,
    gotos: Vec<u16>,
    details: Vec<Detail>,
    // A span per block. Internal steps have no explicit destination.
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

    #[inline]
    pub fn address(&self, state: u16) -> Option<Address> {
        self.addresses.get(state as usize).copied()
    }

    /// Construct a valid address from a zero-based block and its local caller.
    pub fn at(&self, block: u16, caller: u16) -> Option<Address> {
        let b = block as usize;
        if b >= self.blocks() || caller as usize >= self.members(b).len() {
            return None;
        }
        Some(Address((caller << self.block_bits) | (block + 1)))
    }

    #[inline]
    fn block_mask(&self) -> u16 {
        (1 << self.block_bits) - 1
    }

    /// Split a valid address supplied by this image.
    #[inline]
    pub fn parts(&self, address: Address) -> (u16, u16) {
        (
            (address.0 & self.block_mask()) - 1,
            address.0 >> self.block_bits,
        )
    }

    pub fn state(&self, address: Address) -> Option<u16> {
        let b = (address.0 & self.block_mask()).checked_sub(1)? as usize;
        let caller = address.0 >> self.block_bits;
        (b < self.blocks()).then(|| self.members(b).get(caller as usize).copied())?
    }

    #[inline]
    fn resolve(&self, edge: u16, address: Address) -> u16 {
        if edge & CARRY == 0 {
            return edge;
        }
        (edge & !CARRY) | (address.0 & !self.block_mask())
    }

    /// Convert the target in a resolved action or goto back to the control's
    /// state numbering. This extra inverse lookup is optional on the hot path.
    #[inline]
    pub fn physical_word(&self, word: u32) -> u32 {
        let index = word as u16 & INDEX;
        if index == 0 {
            return word;
        }
        let (block, caller) = self.parts(Address(index));
        let q = self.members[(self.bases[block as usize] + caller) as usize];
        (word & 0xffff_8000) | u32::from(q + 1)
    }

    /// Resolve one ordinary action. The address and key must come from this
    /// image. A shift returns the address for the next lookup in its low bits.
    #[inline]
    pub fn action_word(&self, address: Address, key: usize) -> u32 {
        let (block, _) = self.parts(address);
        let word = self.terms[block as usize * self.width + key];
        self.resolve_action(word, address)
    }

    #[inline]
    fn resolve_action(&self, word: u32, address: Address) -> u32 {
        if word & (MASK | u32::from(CARRY)) == 0 {
            return word;
        }
        if word & MASK != 0 {
            let caller = address.0 >> self.block_bits;
            let present = self.masks[word as u16 as usize] & (1 << caller) != 0;
            return if present { word & 0x7fff_0000 } else { 0 };
        }
        (word & 0xffff_0000) | u32::from(self.resolve(word as u16, address))
    }

    /// Resolve one goto. A suffix of entirely empty goto rows is implicit.
    #[inline]
    pub fn goto_word(&self, address: Address, key: usize) -> u16 {
        let (block, _) = self.parts(address);
        let index = block as usize * self.nonterms + key;
        self.resolve(self.gotos.get(index).copied().unwrap_or(0), address)
    }

    fn span(&self, address: Address) -> &[(u16, u16)] {
        let i = self.parts(address).0 as usize;
        &self.steps[self.spans[i] as usize..self.spans[i + 1] as usize]
    }

    pub fn is_chain(&self, address: Address) -> bool {
        !self.span(address).is_empty()
    }

    pub fn cursor(&self, (q, offset): Position) -> Option<Cursor> {
        let address = self.address(q)?;
        ((offset as usize) < self.span(address).len().max(1)).then_some((address, offset))
    }

    pub fn position(&self, (address, offset): Cursor) -> Option<Position> {
        let q = self.state(address)?;
        ((offset as usize) < self.span(address).len().max(1)).then_some((q, offset))
    }

    /// Expanded action at a valid address. Wrong keys or offsets miss, including
    /// a different terminal in the middle of a chain. A chain never carries.
    pub fn action_at(&self, (address, offset): Cursor, key: usize) -> Option<Action<'_, Address>> {
        if key >= self.width {
            return None;
        }
        let chain = self.span(address);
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
            let next = destination(edge).unwrap_or(((address, offset + 1), edge & PUSH != 0));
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

    pub fn goto_at(&self, (address, offset): Cursor, key: usize) -> Option<(Cursor, bool)> {
        if offset != 0 || key >= self.nonterms {
            return None;
        }
        destination(self.goto_word(address, key))
    }

    /// Reference-facing views, including conversion of destinations.
    pub fn action(&self, pos: Position, key: usize) -> Option<Action<'_>> {
        let a = self.action_at(self.cursor(pos)?, key)?;
        Some(Action {
            shift: a
                .shift
                .map(|(dst, push)| (self.position(dst).unwrap(), push)),
            fold: a.fold,
            rules: a.rules,
            shift_first: a.shift_first,
        })
    }

    pub fn goto(&self, pos: Position, key: usize) -> Option<(Position, bool)> {
        let (dst, push) = self.goto_at(self.cursor(pos)?, key)?;
        Some((self.position(dst)?, push))
    }

    // The dictionaries and chain steps cost the same on both sides. The
    // number of boundaries in the span index depends on the row count.
    fn payload_bytes(&self, rows: usize) -> usize {
        size_of_val(&self.details[..])
            + self
                .details
                .iter()
                .map(|d| size_of_val(&d.rules[..]))
                .sum::<usize>()
            + (rows + 1) * size_of::<u16>()
            + size_of_val(&self.steps[..])
    }

    /// Standalone element bytes, including padding and rule lists.
    /// Excludes Vec headers and spare capacity.
    pub fn bytes(&self) -> usize {
        self.payload_bytes(self.blocks())
            + size_of_val(&self.terms[..])
            + size_of_val(&self.gotos[..])
            + self.directory_bytes()
    }

    pub fn directory_bytes(&self) -> usize {
        size_of_val(&self.block_bits)
            + size_of_val(&self.addresses[..])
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

fn destination(edge: u16) -> Option<(Cursor, bool)> {
    let target = edge & INDEX;
    (target != 0).then_some(((Address(target), 0), edge & PUSH != 0))
}
