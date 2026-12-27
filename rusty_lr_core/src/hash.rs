#[cfg(feature = "std")]
pub use rustc_hash::{FxHashMap as HashMap, FxHashSet as HashSet};

// rustc-hash only supplies the hasher when std is unavailable.
#[cfg(not(feature = "std"))]
type BuildHasher = core::hash::BuildHasherDefault<rustc_hash::FxHasher>;
#[cfg(not(feature = "std"))]
pub type HashMap<K, V> = hashbrown::HashMap<K, V, BuildHasher>;
#[cfg(not(feature = "std"))]
pub type HashSet<T> = hashbrown::HashSet<T, BuildHasher>;
