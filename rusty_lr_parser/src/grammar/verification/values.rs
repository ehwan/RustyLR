//! Backward demand for the two unused-data passes. Lean checks value slots
//! against bindings and can recover reads for a subset of the action tokens.
//! Richer expressions and helper signatures still rely on the Rust visitor.

use super::Grammar;
use serde_json::Value;
#[cfg(all(test, feature = "verification-tests"))]
use serde_json::json;

pub(in crate::grammar) struct Requirements(pub(super) Value);

impl Requirements {
    pub(in crate::grammar) fn capture(g: &Grammar) -> Self {
        Self(crate::grammar::certificate::requirements(g))
    }

    pub(in crate::grammar) fn payload(self, g: &Grammar) -> Value {
        Value::Array(vec![self.0, Self::capture(g).0])
    }

    #[cfg(all(test, feature = "verification-tests"))]
    pub(super) fn check(&self, g: &Grammar) -> Result<(), String> {
        super::check_fragments(&[json!(["values", [self.0, Self::capture(g).0]])])
    }
}
