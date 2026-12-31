//! Snapshot just the grammar facts used by Lean. There is no Rust-side
//! validity flag. Even a pass reporting "unchanged" is observed.
use rusty_lr_core::{Symbol, TerminalSymbol};
use serde_json::{Value, json};

use super::Grammar;
use crate::nonterminal_info::{CustomReduceAction, ReduceAction, Rule};
use crate::utils;

// Use the same origin and spelling for a source action and any copy
// promoted to a helper. The Rust type checker remains authoritative for
// type aliases and macros.
fn body(a: &CustomReduceAction) -> String {
    format!(
        "custom:{:?}",
        (a.check_id, a.body.to_string(), a.can_skip_if_unused())
    )
}

// Match generated action inputs by position, without translating indices to
// bindings as the optimizer does. Only user Rust needs the free-name summary.
fn inputs(rule: &Rule) -> Vec<usize> {
    use ReduceAction::*;
    match &rule.reduce_action {
        Some(Custom(action)) => (0..rule.tokens.len())
            .filter(|&i| {
                action.contains_ident(&format!("__rustylr_data_{i}"))
                    || rule.tokens[i]
                        .mapto
                        .as_ref()
                        .is_some_and(|n| action.contains_ident(n.value()))
            })
            .collect(),
        Some(Identity(j) | VecInit(j) | OptionSome(j)) => vec![*j],
        Some(VecPush { vec_idx, elem_idx }) => vec![*vec_idx, *elem_idx],
        Some(VecCollect | VecConcat) => (0..rule.tokens.len()).collect(),
        Some(Tuple(indices)) => indices.clone(),
        Some(VecEmpty | OptionNone) | None => vec![],
    }
}

fn production(rule: &Rule) -> Value {
    let rhs: Vec<_> = rule
        .tokens
        .iter()
        .map(|t| {
            // Low two bits distinguish nonterminals, classes and special symbols.
            let sym = match t.symbol {
                Symbol::NonTerminal(i) => 4 * i as u64,
                Symbol::Terminal(TerminalSymbol::Terminal(i)) => 4 * i as u64 + 1,
                Symbol::Terminal(TerminalSymbol::Error) => 2,
                Symbol::Terminal(TerminalSymbol::Eof) => 3,
                Symbol::Terminal(TerminalSymbol::VirtualStart(i)) => 4 * u64::from(i) + 6,
            };
            json!({
                "sym": sym,
                "binding": t.mapto.as_ref().map(|m| m.value()),
                "steps": t.reduce_action_chains
            })
        })
        .collect();
    let mut reads = Vec::new();
    let mut discarded = None;
    let action = match &rule.reduce_action {
        None => "None".to_owned(),
        Some(ReduceAction::Custom(a)) => {
            discarded = a.discarded_type.as_ref().map(ToString::to_string);
            // Include both value and location names. Positional reads
            // prevent structural expansion even outside the optional itself.
            reads.push("__rustylr_location0".to_owned());
            for (i, t) in rule.tokens.iter().enumerate() {
                reads.extend([
                    format!("__rustylr_data_{i}"),
                    format!("__rustylr_location_{i}"),
                ]);
                if let Some(m) = &t.mapto {
                    reads.push(m.value().clone());
                    reads.push(utils::location_variable_name(m.value()));
                }
            }
            reads.retain(|n| a.contains_ident(n));
            reads.sort_unstable();
            reads.dedup();
            body(a)
        }
        Some(a) => format!("{a:?}"),
    };
    json!({
        "rhs": rhs,
        "action": action,
        "reads": reads,
        "inputs": inputs(rule),
        "required": matches!(&rule.reduce_action, Some(ReduceAction::Custom(a)) if !a.can_skip_if_unused()),
        "discarded": discarded,
        "prec": rule.prec.as_ref().map(|p| format!("{:?}", p.value())),
        "dprec": rule.dprec.as_ref().map(|p| p.value()),
        "order": rule.shift_reduce_order.map(|o| format!("{o:?}"))
    })
}

pub(in crate::grammar) fn snapshot(g: &Grammar) -> Value {
    let nts: Vec<_> = g
        .nonterminals
        .iter()
        .map(|nt| {
            json!({
                "name": nt.name.value(),
                "root": nt.is_protected(),
                "pattern": nt.nonterm_type.filter(|_| nt.is_auto_generated()).map(|t| format!("{t:?}")),
                "merge": g.merges.get(nt.name.value()).map(|m|m.action.to_string()),
                "ty": nt.ruletype.as_ref().map(ToString::to_string),
                "boxed": nt.ruletype_boxed,
                "rules": nt.rules.iter().map(production).collect::<Vec<_>>()
            })
        })
        .collect();
    let helpers: Vec<_> = g
        .custom_reduce_actions
        .iter()
        .map(|h| {
            json!({
                "action": body(&h.body),
                "required": !h.body.can_skip_if_unused(),
                "input": h.input_type.as_ref().map(|(n,t)| (n,t.to_string())),
                "loc": h.input_location,
                "output": h.output_type.as_ref().map(ToString::to_string)
            })
        })
        .collect();
    json!({
        "nts": nts,
        "helpers": helpers,
        "classes": g.terminal_classes.iter().map(|c| &c.terminals).collect::<Vec<_>>(),
        "owners": g.terminal_class_id,
        "other": g.other_terminal_class_id
    })
}

#[cfg(feature = "verification")]
pub(super) struct Trace {
    source: Value,
    changes: Vec<Value>,
}

#[cfg(feature = "verification")]
impl Trace {
    pub(super) fn new(g: &Grammar) -> Self {
        Self {
            source: snapshot(g),
            changes: Vec::new(),
        }
    }

    pub(super) fn after(&mut self, g: &Grammar, kind: &str) {
        let current = snapshot(g);
        if self.changes.last().map_or(&self.source, |s| &s["output"]) != &current {
            self.changes.push(json!({"kind": kind, "output": current}));
        }
    }

    pub(super) fn finish(self, g: &Grammar) {
        // Always commit the actual output. Dropping the last changed
        // snapshot must not silently shorten the claim being checked.
        let mut roots = g
            .start_rule_names
            .iter()
            .map(|n| n.value())
            .collect::<Vec<_>>();
        roots.extend(g.merges.keys());
        roots.sort_unstable();
        g.record_certificate(
            "grammar",
            json!({
                "source": self.source,
                "changes": self.changes,
                "output": snapshot(g),
                "roots": roots,
                "tokenType": g.token_typename.to_string(),
                "otherToken": g.other_terminal_index,
                "levels": g.terminals.iter().map(|t| t.precedence.as_ref().map(|p| *p.value())).collect::<Vec<_>>()
            }),
        );
    }
}
