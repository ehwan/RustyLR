//! Observe actual LR inputs and item sets. Lean infers which transitions
//! changed and which repetitions are safe; no eligibility flags are exported.
use super::{Grammar, Row, Term, row, term, values::Requirements};
use rusty_lr_core::Symbol;
use rusty_lr_core::builder::{DiagnosticCollector, State};
use rusty_lr_core::parser::nonterminal::NonTerminalType;
use serde_json::{Value, json};

type Builder = rusty_lr_core::builder::Grammar<Term, usize>;
type Diagnostics = DiagnosticCollector<Term>;

fn resolved(d: &Diagnostics) -> Value {
    let mut groups = Vec::new();
    for ((_, shifts), (_, reduces)) in d
        .shift_reduce_resolved_shift
        .iter()
        .chain(&d.shift_reduce_resolved_reduce)
    {
        groups.push(json!([
            shifts.iter().map(|i| i.production_idx).collect::<Vec<_>>(),
            reduces.keys().collect::<Vec<_>>()
        ]));
    }
    for (_, kept, removed) in &d.reduce_reduce_resolved {
        groups.push(json!([kept, removed]));
    }
    Value::Array(groups)
}

pub(in crate::grammar) struct Trace {
    source: Value,
    lr: Value,
    expanded: Vec<Value>,
    plain: Option<Value>,
    trials: Vec<Value>,
    prior: Option<Value>,
    right: Vec<usize>,
}

impl Trace {
    pub fn new(g: &Grammar) -> Self {
        Self {
            source: Requirements::capture(g).0,
            lr: g.certificate_policy(),
            expanded: vec![],
            plain: None,
            trials: vec![],
            prior: None,
            right: g
                .nonterminals
                .iter()
                .enumerate()
                .filter_map(|(i, n)| {
                    (n.nonterm_type == Some(NonTerminalType::PlusRight)).then_some(i)
                })
                .collect(),
        }
    }

    pub fn expansion(&mut self, builder: &Builder, states: &[State<Term, usize>], d: &Diagnostics) {
        self.expanded.push(trial(builder, states, d));
    }

    pub fn plain(&mut self, builder: &Builder, states: &[State<Term, usize>], d: &Diagnostics) {
        self.plain = Some(trial(builder, states, d));
    }

    pub fn attempt(&mut self, builder: &Builder, states: &[State<Term, usize>], d: &Diagnostics) {
        self.trials.push(trial(builder, states, d));
    }

    pub fn before_rotation(
        &mut self,
        g: &Grammar,
        builder: &Builder,
        states: &[State<Term, usize>],
        d: &Diagnostics,
    ) {
        if !self
            .right
            .iter()
            .any(|&i| g.nonterminals[i].nonterm_type == Some(NonTerminalType::PlusLeft))
        {
            return;
        }
        // Only a committed rotation needs both sets of conflict contexts.
        self.prior = Some(trial(builder, states, d));
    }

    pub fn finish(self, g: &Grammar) {
        g.evidence.borrow_mut().retain(|r| r[0] != "normalization");
        g.record_certificate(
            "normalization",
            json!({
                "source": self.source,
                "lr": self.lr,
                "expanded": self.expanded,
                "choices": self.plain.map(|plain| json!({"plain": plain, "trials": self.trials})),
                "prior": self.prior,
                "target": Requirements::capture(g).0,
            }),
        );
    }
}

// Keep the original traversal order. The first empty self-goto in
// reduce_map order determines which optional is expanded next.
fn trial(builder: &Builder, states: &[State<Term, usize>], d: &Diagnostics) -> Value {
    let cells = states
        .iter()
        .map(|s| {
            let items = s
                .ruleset
                .iter()
                .map(|i| (i.production_idx, i.dot))
                .collect::<Vec<_>>();
            let shifts = s
                .shift_goto_map_term
                .iter()
                .map(|(&t, &j)| (term(t), j))
                .collect::<Vec<_>>();
            let gotos = s.shift_goto_map_nonterm.iter().collect::<Vec<_>>();
            let reductions = s
                .reduce_map
                .iter()
                .map(|(&t, ids)| (term(t), ids))
                .collect::<Vec<_>>();
            json!({ "items": items, "shifts": shifts, "gotos": gotos, "reductions": reductions })
        })
        .collect::<Vec<_>>();
    json!({ "rules": productions(builder), "rows": { "cells": cells, "resolved": resolved(d) } })
}

fn productions(builder: &Builder) -> Vec<Value> {
    builder
        .rules
        .iter()
        .map(|r| {
            let rhs = r
                .rule
                .rhs
                .iter()
                .map(|s| match s {
                    Symbol::NonTerminal(n) => [4, *n],
                    Symbol::Terminal(t) => term(*t),
                })
                .collect::<Vec<_>>();
            json!({
                "lhs": r.rule.lhs,
                "rhs": rhs,
                "prec": format!("{:?}", r.rule.precedence),
                "priority": r.priority,
                "order": r.shift_reduce_order.map(|o| format!("{o:?}")),
            })
        })
        .collect()
}

pub(in crate::grammar) fn raw(g: &Grammar, states: &[Row], d: &Diagnostics) -> Value {
    let productions = productions(&g.builder);
    let items = states
        .iter()
        .map(|s| {
            s.ruleset
                .iter()
                .map(|i| (i.production_idx, i.dot))
                .collect::<Vec<_>>()
        })
        .collect::<Vec<_>>();
    json!({
        "rules": productions,
        "states": states.iter().map(row).collect::<Vec<_>>(),
        "items": items,
        "resolved": resolved(d),
    })
}
