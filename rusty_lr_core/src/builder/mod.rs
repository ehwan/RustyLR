mod counterexample;
mod diags;
mod error;
mod grammar;
mod state;

pub use counterexample::{
    ConflictAction, ConflictCounterexample, DerivationTree, format_derivation_pair,
};
pub use diags::DiagnosticCollector;
pub use error::BuildError;
pub use grammar::Grammar;
pub use state::State;

/// struct for output of parser building.
pub struct States<Term, NonTerm> {
    pub states: Vec<State<Term, NonTerm>>,
}
