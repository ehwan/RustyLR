//! Backward demand for the two unused-data passes. Treat free-name and
//! skippability summaries, symbol bindings and inlined helper signatures as
//! inputs. No inference about arbitrary Rust code takes place here.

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
