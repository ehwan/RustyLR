//! Read-only tables emitted by the parser generator. Both representations
//! share rule, chain and acceptance metadata.

use alloc::vec::Vec;

use super::{
    ChainStep, DirectTables, FoldAction, Index, NonTerminal, ParserTables, ReduceRules, RuleInfo,
    ShiftTarget, TermAction, TermActionRef, TerminalClass,
};

#[derive(Debug, Clone, Copy)]
pub enum StaticState {
    Ordinary,
    Accept,
    Chain(u32),
}

#[derive(Debug, Clone)]
pub struct StaticTables<T: 'static, N: 'static, S: 'static, A> {
    pub actions: A,
    pub states: &'static [StaticState],
    pub steps: &'static [ChainStep<T, S>],
    pub rules: &'static [RuleInfo<N>],
    pub terminal: fn(usize) -> T,
    pub nonterminal: fn(usize) -> N,
}

pub trait StaticActions<S: Index> {
    type Rules: ReduceRules;

    fn action(&self, state: usize, key: usize) -> Option<TermActionRef<'_, Self::Rules, S>>;
    fn goto(&self, state: usize, key: usize) -> Option<ShiftTarget<S>>;
    fn keys(&self, state: usize) -> impl Iterator<Item = usize> + '_;
    fn shifts(&self, state: usize) -> impl Iterator<Item = usize> + '_;
    fn gotos(&self, state: usize) -> impl Iterator<Item = usize> + '_;
    fn reductions(&self, state: usize) -> impl Iterator<Item = impl Index> + '_;

    #[inline]
    fn shift(&self, state: usize, key: usize) -> Option<ShiftTarget<S>> {
        self.action(state, key).and_then(TermActionRef::shift)
    }
}

impl<T: TerminalClass, N: NonTerminal, S: Index, A: StaticActions<S>> ParserTables
    for StaticTables<T, N, S, A>
{
    type TermClass = T;
    type NonTerm = N;
    type ReduceRules = A::Rules;
    type StateIndex = S;

    #[inline]
    fn term_action(&self, state: usize, class: T) -> Option<TermActionRef<'_, A::Rules, S>> {
        self.actions.action(state, class.to_usize())
    }

    #[inline]
    fn shift_goto_class(&self, state: usize, class: T) -> Option<ShiftTarget<S>> {
        self.actions.shift(state, class.to_usize())
    }

    #[inline]
    fn shift_goto_nonterm(&self, state: usize, nonterm: N) -> Option<ShiftTarget<S>> {
        self.actions.goto(state, nonterm.to_usize())
    }

    #[inline]
    fn is_accept(&self, state: usize) -> bool {
        matches!(self.states[state], StaticState::Accept)
    }

    #[inline]
    fn chain_step(&self, state: usize, offset: usize) -> Option<ChainStep<T, S>> {
        let StaticState::Chain(first) = self.states[state] else {
            return None;
        };
        Some(self.steps[first as usize + offset])
    }

    #[inline]
    fn is_chain_state(&self, state: usize) -> bool {
        matches!(self.states[state], StaticState::Chain(_))
    }

    fn action_terminals(&self, state: usize) -> impl Iterator<Item = T> + '_ {
        self.actions.keys(state).map(self.terminal)
    }

    fn expected_shift_term(&self, state: usize) -> impl Iterator<Item = T> + '_ {
        self.actions.shifts(state).map(self.terminal)
    }

    fn expected_shift_nonterm(&self, state: usize) -> impl Iterator<Item = N> + '_ {
        self.actions.gotos(state).map(self.nonterminal)
    }

    fn expected_reduce_rule(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        self.actions.reductions(state)
    }

    #[inline]
    fn rule(&self, rule: usize) -> &RuleInfo<N> {
        &self.rules[rule]
    }

    fn state_count(&self) -> usize {
        self.states.len()
    }

    fn rule_count(&self) -> usize {
        self.rules.len()
    }
}

/// Reuse the deterministic interpreter's cells when they encode every action.
#[derive(Debug, Clone)]
pub struct PackedActions<R: 'static, const WIDTH: usize, const NT_WIDTH: usize> {
    pub direct: DirectTables,
    // All reductions by the same production can borrow one rule index.
    pub rule_ids: &'static [R],
}

#[inline]
fn unpack_target<S: Index>(word: u32) -> ShiftTarget<S> {
    ShiftTarget::new(
        S::from_usize_unchecked((word & 0x7fff) as usize),
        word & 0x8000 != 0,
    )
}

impl<R: Index, S: Index, const W: usize, const N: usize> StaticActions<S>
    for PackedActions<R, W, N>
{
    type Rules = R;

    #[inline]
    fn action(&self, state: usize, key: usize) -> Option<TermActionRef<'_, R, S>> {
        let word = *self.direct.actions.get(state * W + key)?;
        if word == 0 {
            return None;
        }
        if word >> 31 != 0 {
            return Some(TermActionRef::Reduce(
                &self.rule_ids[(word & 0xfff) as usize],
            ));
        }
        let target = unpack_target(word);
        let tag = (word >> 16) as usize;
        Some(if tag == 1 {
            TermActionRef::Shift(target)
        } else {
            TermActionRef::ShiftFold(target, FoldAction::from_packed(self.direct.folds[tag - 1]))
        })
    }

    #[inline]
    fn shift(&self, state: usize, key: usize) -> Option<ShiftTarget<S>> {
        let word = *self.direct.actions.get(state * W + key)?;
        (word != 0 && word >> 31 == 0).then(|| unpack_target(word))
    }

    #[inline]
    fn goto(&self, state: usize, key: usize) -> Option<ShiftTarget<S>> {
        let word = *self.direct.gotos.get(state * N + key)?;
        (word != 0).then(|| unpack_target(word as u32))
    }

    fn keys(&self, state: usize) -> impl Iterator<Item = usize> + '_ {
        self.direct.actions[state * W..(state + 1) * W]
            .iter()
            .enumerate()
            .filter_map(|(i, &word)| (word != 0).then_some(i))
    }

    fn shifts(&self, state: usize) -> impl Iterator<Item = usize> + '_ {
        self.direct.actions[state * W..(state + 1) * W]
            .iter()
            .enumerate()
            .filter_map(|(i, &word)| (word != 0 && word >> 31 == 0).then_some(i))
    }

    fn gotos(&self, state: usize) -> impl Iterator<Item = usize> + '_ {
        // Packed tables can omit a suffix consisting only of empty rows.
        self.direct
            .gotos
            .get(state * N..(state + 1) * N)
            .unwrap_or_default()
            .iter()
            .enumerate()
            .filter_map(|(i, &word)| (word != 0).then_some(i))
    }

    fn reductions(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        self.direct.actions[state * W..(state + 1) * W]
            .iter()
            .filter_map(|&word| (word >> 31 != 0).then(|| self.rule_ids[(word & 0xfff) as usize]))
    }
}

/// Ordered reductions for cells with multiple alternatives. Fixed storage
/// permits const initialization without relying on ArrayVec's private layout.
#[derive(Clone, Copy)]
pub struct StaticRules<I, const CAP: usize>(pub [I; CAP], pub u32);

impl<I, const CAP: usize> core::ops::Deref for StaticRules<I, CAP> {
    type Target = [I];

    fn deref(&self) -> &[I] {
        &self.0[..self.1 as usize]
    }
}

impl<I: core::fmt::Debug, const CAP: usize> core::fmt::Debug for StaticRules<I, CAP> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        self[..].fmt(f)
    }
}

impl<I: Index + Default, const CAP: usize> ReduceRules for StaticRules<I, CAP> {
    const CAP: usize = CAP;
    type RuleIndex = I;

    #[inline]
    fn to_iter(&self) -> impl ExactSizeIterator<Item = I> + Clone {
        self.iter().copied()
    }

    fn from_set<J: TryInto<I>>(set: Vec<J>) -> Self {
        let mut rules = [I::default(); CAP];
        let len = set.len();
        for (slot, value) in rules[..len].iter_mut().zip(set) {
            *slot = value.try_into().ok().unwrap();
        }
        Self(rules, len.try_into().unwrap())
    }
}

/// A fixed stride needs no row metadata. Otherwise each row stores its
/// offset, minimum key and length. Only sparse rows need explicit keys.
#[derive(Debug, Clone)]
pub struct StaticRows<V: 'static, const STRIDE: usize, const SPARSE: bool> {
    pub values: &'static [Option<V>],
    pub spans: &'static [(u32, u16, u16)],
    pub keys: &'static [u16],
    pub ranks: Option<(&'static [u16], &'static [u8])>,
}

impl<V, const W: usize, const SPARSE: bool> StaticRows<V, W, SPARSE> {
    #[inline]
    fn bounds(&self, state: usize) -> (usize, usize, usize) {
        if W != 0 {
            return (state * W, 0, W);
        }
        let (start, first, len) = self.spans[state];
        (start as usize, first as usize, len as usize)
    }

    #[inline]
    fn get(&self, state: usize, key: usize) -> Option<&V> {
        let (start, first, len) = self.bounds(state);
        let offset = if SPARSE {
            if let Some((offsets, ranks)) = self.ranks {
                let rank = ranks[offsets[state] as usize + key];
                if rank == u8::MAX {
                    return None;
                }
                rank as usize
            } else {
                let keys = &self.keys[start..start + len];
                if len <= 8 {
                    keys.iter().position(|&k| k as usize == key)?
                } else {
                    keys.binary_search(&(key as u16)).ok()?
                }
            }
        } else {
            let offset = key.wrapping_sub(first);
            if W == 0 && offset >= len {
                return None;
            }
            offset
        };
        self.values.get(start + offset)?.as_ref()
    }

    fn entries(&self, state: usize) -> impl Iterator<Item = (usize, &V)> {
        let (start, first, len) = self.bounds(state);
        self.values[start..start + len]
            .iter()
            .enumerate()
            .filter_map(move |(i, cell)| {
                let value = cell.as_ref()?;
                let key = if SPARSE {
                    self.keys[start + i] as usize
                } else {
                    first + i
                };
                Some((key, value))
            })
    }
}

#[derive(Debug, Clone)]
pub struct FlatActions<R: 'static, S: 'static, const W: usize, const N: usize, const SPARSE: bool> {
    pub terms: StaticRows<TermAction<R, S>, W, SPARSE>,
    pub gotos: StaticRows<ShiftTarget<S>, N, SPARSE>,
    pub folds: &'static [(ShiftTarget<S>, FoldAction)],
}

impl<R: ReduceRules, S: Index, const W: usize, const N: usize, const SPARSE: bool> StaticActions<S>
    for FlatActions<R, S, W, N, SPARSE>
{
    type Rules = R;

    #[inline]
    fn action(&self, state: usize, key: usize) -> Option<TermActionRef<'_, R, S>> {
        Some(self.terms.get(state, key)?.as_ref(self.folds))
    }

    #[inline]
    fn goto(&self, state: usize, key: usize) -> Option<ShiftTarget<S>> {
        self.gotos.get(state, key).copied()
    }

    fn keys(&self, state: usize) -> impl Iterator<Item = usize> + '_ {
        self.terms.entries(state).map(|(key, _)| key)
    }

    fn shifts(&self, state: usize) -> impl Iterator<Item = usize> + '_ {
        self.terms
            .entries(state)
            .filter_map(|(key, action)| (!matches!(action, TermAction::Reduce(_))).then_some(key))
    }

    fn gotos(&self, state: usize) -> impl Iterator<Item = usize> + '_ {
        self.gotos.entries(state).map(|(key, _)| key)
    }

    fn reductions(&self, state: usize) -> impl Iterator<Item = impl Index> + '_ {
        self.terms
            .entries(state)
            .filter_map(|(_, action)| action.as_ref(self.folds).reduce())
            .flat_map(ReduceRules::to_iter)
    }
}
