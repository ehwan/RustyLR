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

/// struct for output of parser building.
pub struct States<Term, NonTerm> {
    pub states: Vec<State<Term, NonTerm>>,
}
