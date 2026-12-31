//! Export the inputs and outputs of table packing. All validation lives in Lean.
use super::{Cell, Grammar, Rows};
use rusty_lr_core::parser::table::BorrowedRows;
use serde_json::{Value, json};

impl Grammar {
    pub(in crate::grammar::emit) fn table_source(&self) -> Value {
        let states: Vec<_> = self
            .states
            .iter()
            .map(crate::grammar::verification::row)
            .collect();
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

impl Rows<'_> {
    pub(super) fn snapshot(&self) -> Value {
        // Physical slot followed by the action tag and its arguments. Empty
        // slots are implicit, including gaps in forced dense layouts.
        let cells = self
            .cells
            .iter()
            .map(|(slot, cell)| match cell {
                Cell::Goto(d) => vec![*slot, 0, d.state, d.push as usize],
                Cell::Shift(d) => vec![*slot, 1, d.state, d.push as usize],
                Cell::ShiftFold(id) => vec![*slot, 2, *id as usize],
                Cell::Reduce(rs) => [*slot, 3].into_iter().chain(rs.iter().copied()).collect(),
                Cell::Conflict(d, rs, first) => {
                    [*slot, if *first { 4 } else { 5 }, d.state, d.push as usize]
                        .into_iter()
                        .chain(rs.iter().copied())
                        .collect()
                }
            })
            .collect::<Vec<_>>();
        json!({"spans":self.spans,"keys":self.keys,"cells":cells,"len":self.len})
    }
}

pub(in crate::grammar::emit) fn direct(
    rows: &BorrowedRows<'_>,
    states: usize,
    width: usize,
    nt_width: usize,
) -> Value {
    // Run the const packer itself. Recording only nonzero words keeps
    // certificates small even for wide, nearly empty tables.
    let mut actions = vec![0; states * width];
    let mut gotos = vec![0; states * nt_width];
    rows.write_actions(width, &mut actions);
    rows.write_gotos(nt_width, &mut gotos);
    let actions: Vec<_> = actions
        .into_iter()
        .enumerate()
        .filter(|&(_, v)| v != 0)
        .collect();
    let gotos: Vec<_> = gotos
        .into_iter()
        .enumerate()
        .filter(|&(_, v)| v != 0)
        .collect();
    json!({"actions":actions,"gotos":gotos,"folds":rows.shift_term_folds})
}
