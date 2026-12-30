pub mod dfs;
mod error;
mod node;
mod plan;
pub(crate) mod storage;

/// Alias of [`DfsContext`].
pub use dfs::Context;
pub use dfs::Context as DfsContext;
pub use error::ParseError;
pub use error::ParseErrorBranch;
pub use node::Node;
pub(crate) use node::NodeId;
#[doc(hidden)]
pub use node::SpareStack;

/// A one-token edit at the current input position, suggested by
/// [`Context::cfg_repairs`] with the `repair` feature.
#[cfg(feature = "repair")]
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TokenEdit<T> {
    /// Skip the first remaining token.
    Delete,
    /// Place this token before the remaining input, possibly at EOF.
    Insert(T),
}
