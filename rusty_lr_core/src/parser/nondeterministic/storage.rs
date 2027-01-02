//! Allocation primitives used by the parser's stack and input replay.
use crate::parser::allocation::{AllocResult, CheckedVec};
use alloc::alloc::Allocator;
use alloc::vec::Vec;
use core::ops::Index;

pub(super) fn oversized<T, A: Allocator>(v: &Vec<T, A>) -> bool {
    v.capacity().saturating_mul(core::mem::size_of::<T>()) >= 1024 * 1024
}

pub(super) fn release_oversized<T, A: Allocator + Copy>(v: &mut Vec<T, A>) -> bool {
    if oversized(v) {
        *v = Vec::new_in(*v.allocator());
        true
    } else {
        false
    }
}

/// Storage for the live interval of input between the oldest checkpoint
/// and the current lookahead. Popping the front must drop the token at once.
/// Compact only when at least half the buffer has become unused, keeping
/// the total work linear even for long input with a sliding checkpoint.
#[derive(Clone)]
pub(super) struct ReplayBuffer<T, A: Allocator> {
    slots: Vec<Option<T>, A>,
    head: usize,
}

impl<T, A: Allocator> ReplayBuffer<T, A> {
    pub(super) fn new_in(alloc: A) -> Self {
        Self {
            slots: Vec::new_in(alloc),
            head: 0,
        }
    }

    pub(super) fn clear(&mut self) {
        self.slots.clear();
        self.head = 0;
    }

    pub(super) fn release_oversized(&mut self) -> bool
    where
        A: Copy,
    {
        debug_assert!(self.is_empty());
        release_oversized(&mut self.slots)
    }

    pub(super) fn is_empty(&self) -> bool {
        self.head == self.slots.len()
    }

    pub(super) fn len(&self) -> usize {
        self.slots.len() - self.head
    }

    #[inline]
    pub(super) fn push_back(&mut self, token: T) -> AllocResult<()> {
        if self.slots.len() == self.slots.capacity() && self.head != 0 && self.head >= self.len() {
            let live = self.len();
            self.slots.rotate_left(self.head);
            self.slots.truncate(live);
            self.head = 0;
        }
        self.slots.push_checked(Some(token))?;
        Ok(())
    }

    #[inline]
    pub(super) fn pop_front(&mut self) -> Option<T> {
        let item = self.slots.get_mut(self.head)?.take();
        self.head += 1;
        if self.is_empty() {
            self.clear();
        }
        item
    }
}

impl<T, A: Allocator> Index<usize> for ReplayBuffer<T, A> {
    type Output = T;
    #[inline]
    fn index(&self, i: usize) -> &T {
        self.slots[self.head..][i].as_ref().unwrap()
    }
}

pub(super) fn singleton<T, A: Allocator>(x: T, alloc: A) -> AllocResult<Vec<T, A>> {
    let mut v = Vec::new_in(alloc);
    v.push_checked(x)?;
    Ok(v)
}

// Move the suffix between already distinct stack columns. No allocator
// or user code may run while ownership of the suffix is being transferred.
pub(super) fn move_suffix<T, A: Allocator>(
    src: &mut Vec<T, A>,
    dst: &mut Vec<T, A>,
    at: usize,
) -> AllocResult<()> {
    assert!(at <= src.len() && dst.is_empty());
    let n = src.len() - at;
    dst.try_reserve(n)?;
    // SAFETY: reserve ensures room for all n elements. Both vectors
    // are exclusively borrowed, and src[at..] is initialized. No call
    // between the copy and the length updates can unwind.
    unsafe {
        core::ptr::copy_nonoverlapping(src.as_ptr().add(at), dst.as_mut_ptr(), n);
        src.set_len(at);
        dst.set_len(n);
    }
    Ok(())
}

// hashbrown uses allocator-api2 for its stable allocator interface.
// Keep the adapter private so callers need implement only alloc::Allocator.
#[derive(Clone, Copy)]
pub(super) struct HashAlloc<A>(pub(super) A);

// SAFETY: allocation and deallocation use the same underlying allocator and
// the same layouts. All copies of the handle name the same allocation domain.
unsafe impl<A: Allocator> allocator_api2::alloc::Allocator for HashAlloc<A> {
    fn allocate(
        &self,
        layout: core::alloc::Layout,
    ) -> Result<core::ptr::NonNull<[u8]>, allocator_api2::alloc::AllocError> {
        self.0
            .allocate(layout)
            .map_err(|_| allocator_api2::alloc::AllocError)
    }
    unsafe fn deallocate(&self, p: core::ptr::NonNull<u8>, layout: core::alloc::Layout) {
        // SAFETY: the caller supplies an allocation from this handle and a fitting layout.
        unsafe { self.0.deallocate(p, layout) }
    }
}

pub(super) type Frontier<T, A> =
    hashbrown::HashSet<T, core::hash::BuildHasherDefault<rustc_hash::FxHasher>, HashAlloc<A>>;

pub(super) fn frontier<T, A: Allocator + Copy>(alloc: A) -> Frontier<T, A> {
    Frontier::with_hasher_in(Default::default(), HashAlloc(alloc))
}

impl<T, A: Allocator> ReplayBuffer<T, A> {
    pub(super) fn truncate(&mut self, n: usize) {
        if n < self.len() {
            self.slots.truncate(self.head + n);
        }
    }
    pub(super) fn one(item: T, alloc: A) -> AllocResult<Self> {
        let mut q = Self::new_in(alloc);
        q.push_back(item)?;
        Ok(q)
    }
}

pub(super) fn copy_vec<T: Copy, A: Allocator + Copy>(v: &Vec<T, A>) -> AllocResult<Vec<T, A>> {
    let mut dst = Vec::new_in(*v.allocator());
    dst.try_reserve_exact(v.len())?;
    dst.extend_from_slice(v);
    Ok(dst)
}

impl<T: Clone, A: Allocator + Copy> ReplayBuffer<T, A> {
    pub(super) fn try_copy(&self) -> AllocResult<Self> {
        let mut other = Self::new_in(*self.slots.allocator());
        other.slots.try_reserve_exact(self.len())?;
        other.slots.extend_from_slice(&self.slots[self.head..]);
        Ok(other)
    }
}
