//! Serialization shared by the generator and the source-only inspector.
//! This module can also run without the native verifier or generation hooks.

use super::{Grammar, TerminalClass, TerminalName, optimize::evidence::snapshot};
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::{state::IntermediateState, table::FoldAction};
use serde_json::{Value, json};

type Row = IntermediateState<TerminalSymbol<TerminalClass>, usize>;

pub(super) fn requirements(g: &Grammar) -> Value {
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
    json!({
        "tokenType": g.token_typename.to_string(),
        "tokenBoxed": g.is_tokentype_boxed,
        "starts": starts,
        "ir": snapshot(g),
        "localMerge": local,
        "terminals": terminals,
    })
}

// Preserve symbolic terminals until the verifier assigns discriminants.
pub(super) fn term(t: TerminalSymbol<usize>) -> [usize; 2] {
    match t {
        TerminalSymbol::Terminal(i) => [0, i],
        TerminalSymbol::Error => [1, 0],
        TerminalSymbol::Eof => [2, 0],
        TerminalSymbol::VirtualStart(i) => [3, i as usize],
    }
}

fn fold(f: FoldAction) -> [u16; 3] {
    match f {
        FoldAction::None => [0, 0, 0],
        FoldAction::Init { rule } => [1, rule, 0],
        FoldAction::AppendLoop { rule, pop_extra } => [2, rule, pop_extra.into()],
        FoldAction::AppendEmptyLoop { rule, pop_extra } => [3, rule, pop_extra.into()],
        FoldAction::InitEmpty { rule } => [4, rule, 0],
    }
}

pub(super) fn row(state: &Row) -> Value {
    let mut shifts = Vec::new();
    for &(t, d) in &state.shift_goto_map_term {
        shifts.push(json!({
            "term": term(t), "dst": d.state, "push": d.push, "fold": fold(d.fold)
        }));
    }
    let mut gotos = Vec::new();
    for &(nt, d) in &state.shift_goto_map_nonterm {
        gotos.push(json!({
            "nt": nt, "dst": d.state, "push": d.push, "fold": fold(d.fold)
        }));
    }
    let mut reductions = Vec::new();
    for (t, rules) in &state.reduce_map {
        reductions.push(json!({
            "term": term(*t), "rules": rules, "first": state.shift_first_terms.contains(t)
        }));
    }
    let chain = state.chain.as_ref().map(|c| {
        let steps: Vec<_> = c.steps.iter().map(|&(t, push)| (term(t), push)).collect();
        json!({"dst": c.target, "steps": steps})
    });
    json!({
        "preferences": state.shift_first_terms.iter().copied().map(term).collect::<Vec<_>>(),
        "shifts": shifts, "gotos": gotos, "reductions": reductions, "chain": chain
    })
}

impl Grammar {
    /// Format shared by generation, the native verifier and the source inspector.
    pub const CERTIFICATE_VERSION: u64 = 4;

    // Source identities precede class merging. The LUT and match arms use
    // final classes. A custom pattern is identified by its declaration index.
    fn certificate_classifier(&self) -> Value {
        let mut ranges = Vec::new();
        let mut lut = Vec::new();
        let mut arms = Vec::new();
        let mut patterns = Vec::new();
        if self.is_u8 || self.is_char {
            for terminal in &self.terminals {
                if let TerminalName::CharRange(lo, hi) = &terminal.name {
                    ranges.push((*lo as u32, *hi as u32));
                }
            }
            lut = self.terminal_lut();
            if self.is_char {
                for class in 0..self.terminal_classes.len() {
                    arms.extend(self.non_ascii_ranges(class).map(|range| (range, class)));
                }
            }
        } else {
            patterns.extend(self.pattern_classes());
        }
        json!({
            "ranges": ranges, "lut": lut, "arms": arms, "patterns": patterns,
            "fallback": self.other_terminal_class_id, "empty": self.empty_fallback(),
        })
    }

    // Capture the same declarations at the input and at emission. The
    // verifier can then distinguish a change to policy from a valid veto.
    pub(super) fn certificate_policy(&self) -> Value {
        let levels: Vec<_> = self
            .terminals
            .iter()
            .map(|t| t.precedence.as_ref().map(|level| *level.value()))
            .collect();
        let associativity: Vec<_> = self
            .precedence_types
            .iter()
            .map(|level| level.value().map(|a| a.to_string()))
            .collect();
        json!({
            "levels": levels, "otherToken": self.other_terminal_index,
            "errorLevel": self.error_precedence, "associativity": associativity,
        })
    }

    /// The final grammar snapshot and LR policy in a generator certificate.
    /// Call after [building the grammar](Self::build_grammar). Includes action
    /// text, types and production usage. Does not run or replace Lean checks.
    pub fn certificate_header(&self) -> Value {
        let used: Vec<_> = self
            .nonterminals
            .iter()
            .flat_map(|n| n.rules.iter().map(|p| p.is_used))
            .collect();
        json!({
            "optimized": self.optimize, "final": requirements(self), "used": used,
            "lr": self.certificate_policy(), "classifier": self.certificate_classifier(),
        })
    }

    /// Input to table encoding in a generator certificate.
    /// Includes the final symbolic rows and rule arities. This is a snapshot
    /// before encoding, with no claims about packed bytes or parser execution.
    pub fn certificate_table_source(&self) -> Value {
        let states: Vec<_> = self.states.iter().map(row).collect();
        let rules: Vec<_> = self
            .builder
            .rules
            .iter()
            .map(|r| (r.rule.lhs, r.rule.rhs.len()))
            .collect();
        json!({
            "states": states, "rules": rules, "terminals": self.terminal_classes.len(),
            "starts": self.start_rule_names.len(), "nonterms": self.nonterminals.len()
        })
    }
}
