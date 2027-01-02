//! A second storage control. Use the same sorted-key representation on
//! both sides so that only the effect of factoring changes.
use super::{Address, Image};
use serde::Serialize;
use std::mem::size_of_val;

#[derive(Serialize)]
struct Rows<T> {
    offsets: Vec<u32>,
    keys: Vec<u16>,
    values: Vec<T>,
}

impl<T: Copy + Default + Eq> Rows<T> {
    fn pack(words: &[T], width: usize, count: usize) -> Self {
        let mut offsets = vec![0];
        let mut keys = Vec::new();
        let mut values = Vec::new();
        for row in words.chunks_exact(width) {
            for (key, &word) in row.iter().enumerate() {
                if word != T::default() {
                    keys.push(key.try_into().unwrap());
                    values.push(word);
                }
            }
            offsets.push(values.len().try_into().unwrap());
        }
        offsets.resize(count + 1, *offsets.last().unwrap());
        Self {
            offsets,
            keys,
            values,
        }
    }

    #[inline]
    fn get(&self, row: u16, key: u16) -> T {
        let start = self.offsets[row as usize] as usize;
        let stop = self.offsets[row as usize + 1] as usize;
        self.keys[start..stop]
            .binary_search(&key)
            .map(|i| self.values[start + i])
            .unwrap_or_default()
    }

    fn bytes(&self) -> usize {
        size_of_val(&self.offsets[..]) + size_of_val(&self.keys[..]) + size_of_val(&self.values[..])
    }
}

#[derive(Serialize)]
pub struct Sparse {
    terms: Rows<u32>,
    gotos: Rows<u16>,
    #[serde(skip)]
    other: usize,
}

impl Sparse {
    pub(crate) fn pack(
        terms: &[u32],
        gotos: &[u16],
        width: usize,
        nonterms: usize,
        total: usize,
    ) -> Self {
        let n = terms.len() / width;
        Self {
            terms: Rows::pack(terms, width, n),
            gotos: Rows::pack(gotos, nonterms, n),
            other: total - size_of_val(terms) - size_of_val(gotos),
        }
    }

    pub fn bytes(&self) -> usize {
        self.other + self.terms.bytes() + self.gotos.bytes()
    }

    #[inline]
    pub fn word<const GOTO: bool>(&self, row: u16, key: u16) -> u32 {
        if GOTO {
            u32::from(self.gotos.get(row, key))
        } else {
            self.terms.get(row, key)
        }
    }

    #[inline]
    pub fn resolved<const GOTO: bool>(&self, image: &Image, address: Address, key: u16) -> u32 {
        let (block, _) = image.parts(address);
        if GOTO {
            u32::from(image.resolve(self.gotos.get(block, key), address))
        } else {
            image.resolve_action(self.terms.get(block, key), address)
        }
    }
}
