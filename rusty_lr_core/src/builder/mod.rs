mod counterexample;
mod diags;
mod error;
mod grammar;
mod lookahead;
mod state;

pub use counterexample::{
    ConflictAction, ConflictCounterexample, DerivationTree, LookaheadBound, ReplayCandidate,
    format_derivation_pair,
};
pub use diags::{
    ConfirmedAmbiguity, ConflictCoverage, ConflictEvidence, DiagnosticCollector, ReduceAmbiguities,
};
pub use error::BuildError;
pub use grammar::{DiagnosticUsage, Grammar};
pub use lookahead::{LookaheadReason, LookaheadWitness};
pub use state::State;

#[cfg(feature = "verification-tests")]
type Runs<T> = (Vec<T>, [Vec<Option<usize>>; 2]);

/// The test checker compares reported sites with independently completed runs.
/// A missing completion must remain visible even before display sampling.
#[cfg(feature = "verification-tests")]
#[doc(hidden)]
#[derive(Debug, Clone)]
pub struct AmbiguityEvidence<T> {
    pub sites: Vec<(usize, T, [Option<usize>; 2])>,
    pub runs: Vec<Runs<T>>,
}

#[cfg(feature = "verification-tests")]
impl<T> Default for AmbiguityEvidence<T> {
    fn default() -> Self {
        Self {
            sites: Vec::new(),
            runs: Vec::new(),
        }
    }
}

/// struct for output of parser building.
pub struct States<Term, NonTerm> {
    pub states: Vec<State<Term, NonTerm>>,
}
