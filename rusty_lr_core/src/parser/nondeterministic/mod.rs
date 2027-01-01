pub mod dfs;
mod error;
mod node;
mod plan;
pub(crate) mod storage;

/// Alias of [`DfsContext`].
pub use dfs::Context;
pub use dfs::Context as DfsContext;
#[cfg(feature = "witness")]
pub use dfs::witness::{ParseWitness, WitnessError, Witnessed};
pub use error::ParseError;
pub use error::ParseErrorBranch;
pub use node::Node;
pub(crate) use node::NodeId;
#[doc(hidden)]
pub use node::SpareStack;
