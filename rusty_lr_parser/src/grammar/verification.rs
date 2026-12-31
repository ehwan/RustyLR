//! Untrusted witness construction. All validation runs in the Lean checker.
pub(super) mod normalization;
pub(super) mod values;

use super::{Grammar, TerminalClass};
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;
use rusty_lr_core::parser::table::FoldAction;
#[cfg(test)]
use rusty_lr_core::parser::table::IntermediateShift;
use serde_json::{Value, json};
use std::process::{Command, Stdio};

type Term = TerminalSymbol<TerminalClass>;
type Row = IntermediateState<Term, usize>;

/// Which identifications and deletions a translation may make.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StatePass {
    /// Bijection on the rows reachable from the root.
    Prune,
    /// Surjection with a singleton root class.
    Minimize,
    /// Bijection after expanding chain states into logical rows.
    Compress,
}

/// An ordinary row or one step of a compressed shift chain.
#[derive(Clone, Copy, Debug, PartialEq, Eq, PartialOrd, Ord)]
struct Position {
    state: usize,
    /// Zero for ordinary rows and chain heads.
    offset: usize,
}

fn head(state: usize) -> Position {
    Position { state, offset: 0 }
}

/// Evidence for a single pass, retained only when verification is enabled.
pub(super) struct StateCertificate {
    pass: StatePass,
    /// Decoded rows immediately before this pass.
    input: Vec<Row>,
    /// Indexed by input row. Only pruning can leave a row unmapped.
    image: Vec<Option<Position>>,
}

impl Grammar {
    pub(super) fn certify(&mut self, pass: StatePass, input: Vec<Row>, output: &[Row]) {
        let certificate = StateCertificate {
            pass,
            image: propose_image(&input, output),
            input,
        };
        self.state_certificates.push(certificate);
    }
}

// Untrusted witness construction. Pair outgoing edges by ordinal, ignoring
// labels and actions. Keep the first guess even at joins and through cycles.
// The checker below must reject any inconsistency, including truncated zips.
fn propose_image(input: &[Row], output: &[Row]) -> Vec<Option<Position>> {
    let mut image = vec![None; input.len()];
    let mut pending = vec![(0, head(0))];
    while let Some((i, pos)) = pending.pop() {
        let (Some(slot @ None), Some(row)) = (image.get_mut(i), output.get(pos.state)) else {
            continue;
        };
        *slot = Some(pos);
        let old = &input[i];
        if let Some(chain) = &row.chain {
            if let Some((_, edge)) = old.shift_goto_map_term.first() {
                let next = if pos.offset + 1 < chain.steps.len() {
                    Position {
                        offset: pos.offset + 1,
                        ..pos
                    }
                } else {
                    head(chain.target)
                };
                pending.push((edge.state, next));
            }
        } else {
            pending.extend(targets(old).zip(targets(row).map(head)));
        }
    }
    image
}

fn targets(row: &Row) -> impl Iterator<Item = usize> + '_ {
    row.shift_goto_map_term
        .iter()
        .map(|(_, edge)| edge.state)
        .chain(
            row.shift_goto_map_nonterm
                .iter()
                .map(|(_, edge)| edge.state),
        )
}

// Preserve symbolic terminals until the checker assigns discriminants.
fn term(t: TerminalSymbol<usize>) -> [usize; 2] {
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

pub(in crate::grammar) fn row(state: &Row) -> Value {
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

impl StateCertificate {
    fn record(&self, output: &[Row]) -> Value {
        let image = self
            .image
            .iter()
            .map(|p| p.map(|p| (p.state, p.offset)))
            .collect::<Vec<_>>();
        json!(["table", {
            "pass": format!("{:?}", self.pass),
            "input": self.input.iter().map(row).collect::<Vec<_>>(),
            "output": output.iter().map(row).collect::<Vec<_>>(),
            "image": image
        }])
    }

    /// Replay an individual witness using the same checker as full builds.
    #[cfg(test)]
    fn check(&self, output: &[Row]) -> Result<(), String> {
        check_fragments(&[self.record(output)])
    }
}

impl Grammar {
    fn tables(&self) -> Vec<Value> {
        let certs = &self.state_certificates;
        certs
            .iter()
            .enumerate()
            .map(|(i, c)| c.record(certs.get(i + 1).map_or(&self.states, |next| &next.input)))
            .collect()
    }

    pub(super) fn clear_encoding(&self) {
        self.evidence.borrow_mut().retain(|r| r[0] != "encoding");
    }

    pub(super) fn verify_grammar(&self, start: usize) {
        check_fragments(&[json!(["rewrite", &self.evidence.borrow()[start..]])])
            .unwrap_or_else(|e| panic!("grammar validation failed: {e}"));
    }

    pub(super) fn verify_translation(&self) {
        self.clear_encoding();
        // Analysis can stop here, before code generation. Replay the same
        // state and normalization evidence that accompanies a complete file.
        let evidence = self.evidence.borrow();
        let stages = evidence
            .iter()
            .filter(|r| r[0] == "normalization" || r[0] == "early")
            .collect::<Vec<_>>();
        check_fragments(&[json!(["tables", [self.header(), [stages, self.tables()]]])])
            .unwrap_or_else(|e| panic!("table validation failed: {e}"));
    }

    #[cfg(test)]
    pub(super) fn verify_fixture(&self) {
        let evidence = self.evidence.borrow();
        let encoding = evidence.last().expect("missing encoding");
        check_fragments(std::slice::from_ref(encoding)).unwrap();
    }

    fn header(&self) -> Value {
        let used: Vec<_> = self
            .nonterminals
            .iter()
            .flat_map(|n| n.rules.iter().map(|p| p.is_used))
            .collect();
        json!({"optimized": self.optimize, "final": values::Requirements::capture(self).0, "used": used})
    }

    /// Versioned certificate for the most recent parser emission.
    pub fn certificate_json(&self) -> Result<String, String> {
        let mut records = vec![json!(["version", 2]), json!(["generator", self.header()])];
        let evidence = self.evidence.borrow();
        records.extend(evidence.iter().filter(|r| r[0] != "encoding").cloned());
        records.extend(self.tables());
        records.extend(evidence.iter().filter(|r| r[0] == "encoding").cloned());
        let text = serde_json::to_string(&records).map_err(|e| e.to_string())?;
        run_checker(false, &text)?;
        Ok(text)
    }
}

fn check_fragments(records: &[Value]) -> Result<(), String> {
    run_checker(
        true,
        &serde_json::to_string(records).map_err(|e| e.to_string())?,
    )
}

fn run_checker(fragment: bool, text: &str) -> Result<(), String> {
    use std::io::Write;
    let path = std::env::var_os("RUSTYLR_CHECKER")
        .map(std::path::PathBuf::from)
        .unwrap_or_else(|| {
            std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../verification/.lake/build/bin/rustylr-check")
                .with_extension(std::env::consts::EXE_EXTENSION)
        });
    let mut cmd = Command::new(&path);
    if fragment {
        cmd.arg("--fragment");
    }
    let mut child = cmd
        .stdin(Stdio::piped())
        .stdout(Stdio::null())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|e| format!(
            "could not start {} ({e}). Run 'cd verification && lake build' or set RUSTYLR_CHECKER",
            path.display()
        ))?;
    let sent = child.stdin.take().unwrap().write_all(text.as_bytes());
    let out = child.wait_with_output().map_err(|e| e.to_string())?;
    if !out.status.success() {
        return Err(format!(
            "{}: {}",
            out.status,
            String::from_utf8_lossy(&out.stderr)
        ));
    }
    sent.map_err(|e| e.to_string())
}

#[cfg(test)]
mod tests;
