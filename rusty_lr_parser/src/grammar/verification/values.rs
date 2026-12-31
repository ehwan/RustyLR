//! Backward demand for the two unused-data passes. Treat free-name and
//! skippability summaries, symbol bindings and inlined helper signatures as
//! inputs. No inference about arbitrary Rust code takes place here.

use super::Grammar;
use crate::grammar::optimize::evidence::snapshot;
use serde_json::{Value, json};

pub(in crate::grammar) struct Requirements(pub(super) Value);

impl Requirements {
    pub(in crate::grammar) fn capture(g: &Grammar) -> Self {
        let starts = g
            .start_rule_names
            .iter()
            .map(|name| g.nonterminals_index[name.value()])
            .collect::<Vec<_>>();
        let local = g
            .nonterminals
            .iter()
            .map(|nt| g.merges.get(nt.name.value()).is_some_and(|m| m.local_only))
            .collect::<Vec<_>>();
        let terminals = g
            .terminal_classes
            .iter()
            .map(|t| t.data_used)
            .collect::<Vec<_>>();
        Self(json!({
            "tokenType": g.token_typename.to_string(),
            "tokenBoxed": g.is_tokentype_boxed,
            "starts": starts,
            "ir": snapshot(g),
            "localMerge": local,
            "terminals": terminals,
        }))
    }

    pub(in crate::grammar) fn payload(self, g: &Grammar) -> Value {
        Value::Array(vec![self.0, Self::capture(g).0])
    }

    #[cfg(all(test, feature = "verification-tests"))]
    pub(super) fn check(&self, g: &Grammar) -> Result<(), String> {
        super::check_fragments(&[json!(["values", [self.0, Self::capture(g).0]])])
    }
}
