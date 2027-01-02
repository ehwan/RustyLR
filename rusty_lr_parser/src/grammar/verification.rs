//! Untrusted witness construction. All validation runs in the Lean verifier.
pub(super) mod normalization;
pub(super) mod values;

use super::certificate::{row, term};
use super::{Grammar, TerminalClass};
use crate::verify::locate_verifier;
use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::parser::state::IntermediateState;
#[cfg(all(test, feature = "verification-tests"))]
use rusty_lr_core::parser::table::FoldAction;
#[cfg(all(test, feature = "verification-tests"))]
use rusty_lr_core::parser::table::IntermediateShift;
use serde_json::{Value, json};
use std::path::{Path, PathBuf};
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
    /// A quotient after adding only unshiftable reductions.
    Merge,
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
// The verifier below must reject any inconsistency, including truncated zips.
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

    /// Replay an individual witness using the same verifier as full builds.
    #[cfg(all(test, feature = "verification-tests"))]
    fn check(&self, output: &[Row]) -> Result<(), String> {
        check_fragments(&[self.record(output)])
    }
}

impl Grammar {
    fn tables(&self) -> Vec<Value> {
        let certs = &self.state_certificates;
        let mut records: Vec<_> = certs
            .iter()
            .enumerate()
            .map(|(i, c)| c.record(certs.get(i + 1).map_or(&self.states, |next| &next.input)))
            .collect();
        if let Some(pair) = certs
            .windows(2)
            .find(|pair| pair[0].pass == StatePass::Merge)
        {
            // Keep both ends of the final renaming independently visible.
            // A seed names an original LR row, a guard a physical row.
            let merge = &pair[0];
            let mut seeds = Vec::new();
            for (i, (input, pos)) in merge.input.iter().zip(&merge.image).enumerate() {
                let Some(pos) = pos else { continue };
                for (t, _) in &pair[1].input[pos.state].reduce_map {
                    if let Term::Terminal(k) = *t {
                        if !input.reduce_map.iter().any(|e| e.0 == *t) {
                            seeds.push((i, k));
                        }
                    }
                }
            }
            records.push(json!(["guards", {
                "planned": !self.lookahead_guards.is_empty(),
                "seeds": seeds,
                "cells": self.lookahead_guards,
            }]));
        }
        records
    }

    pub(super) fn clear_encoding(&self) {
        self.evidence
            .borrow_mut()
            .retain(|r| r[0] != "encoding" && r[0] != "counted");
    }

    #[cfg(all(test, feature = "verification-tests"))]
    pub(super) fn verify_grammar(&self, start: usize) {
        check_fragments(&[json!(["rewrite", &self.evidence.borrow()[start..]])])
            .unwrap_or_else(|e| panic!("grammar validation failed: {e}"));
    }

    #[cfg(all(test, feature = "verification-tests"))]
    fn table_fragment(&self) -> Value {
        // Analysis can stop here, before code generation. Replay the same
        // state and normalization evidence that accompanies a complete file.
        let evidence = self.evidence.borrow();
        let stages = evidence
            .iter()
            .filter(|r| r[0] == "normalization" || r[0] == "early")
            .collect::<Vec<_>>();
        json!([
            "tables",
            [self.certificate_header(), [stages, self.tables()]]
        ])
    }

    // Collect the reports separately from the accepting runs. Exhausting
    // the completion budget must not silently remove a reported pair.
    fn ambiguities(&self) -> Result<(Vec<Value>, Vec<Value>), String> {
        let evidence = self
            .builder
            .ambiguity_evidence
            .as_ref()
            .ok_or("missing ambiguity evidence from the builder")?;
        let sites = evidence
            .sites
            .iter()
            .map(|&(state, t, [a, b])| json!({"state": state, "term": term(t), "a": a, "b": b}))
            .collect();
        let runs = evidence
            .runs
            .iter()
            .map(|(input, [left, right])| {
                let [Term::VirtualStart(start), tokens @ .., Term::Eof] = input.as_slice() else {
                    return Err("ambiguity evidence lacks the virtual start or EOF");
                };
                let tokens = tokens
                    .iter()
                    .map(|t| t.to_term().ok_or("invalid ambiguity input token"))
                    .collect::<Result<Vec<_>, _>>()?;
                // Include reductions on the held token in the shared history.
                let n = left.iter().zip(right).take_while(|(x, y)| x == y).count();
                Ok(json!({
                    "start": start, "tokens": tokens, "history": &left[..n],
                    "left": &left[n..], "right": &right[n..]
                }))
            })
            .collect::<Result<Vec<_>, _>>()?;
        Ok((sites, runs))
    }

    fn append_ambiguities(&self, records: &mut Vec<Value>) -> Result<(), String> {
        let (sites, runs) = self.ambiguities()?;
        if !sites.is_empty() || !runs.is_empty() {
            records.push(json!(["ambiguities", [sites, runs]]));
        }
        Ok(())
    }

    #[cfg(all(test, feature = "verification-tests"))]
    pub(super) fn verify_translation(&self) {
        self.clear_encoding();
        let mut records = vec![self.table_fragment()];
        self.append_ambiguities(&mut records).unwrap();
        check_fragments(&records).unwrap_or_else(|e| panic!("table validation failed: {e}"));
    }

    #[cfg(all(test, feature = "verification-tests"))]
    pub(super) fn verify_stack_plans(&self, plans: &Value) -> Result<(), String> {
        // The same final header and encoder input are checked in the
        // complete certificate. Stack evidence stays a separate fragment.
        check_fragments(&[json!([
            "stack",
            [
                self.certificate_header(),
                [self.certificate_table_source()["states"], plans]
            ]
        ])])
    }

    #[cfg(all(test, feature = "verification-tests"))]
    pub(super) fn verify_fixture(&self) {
        let evidence = self.evidence.borrow();
        let encoding = evidence.last().expect("missing encoding");
        check_fragments(std::slice::from_ref(encoding)).unwrap();
    }

    /// Select the verifier for this grammar before any transformations run.
    /// Returns a warning if the verifier is absent and optional. Once found,
    /// failure to execute it or a rejected certificate is always an error.
    pub fn prepare_verification(&mut self, required: bool) -> Result<Option<String>, String> {
        self.select_verifier(required, find_verifier())
    }

    /// Only the standalone CLI can trust a companion in its installation
    /// directory. A macro or build script runs in a different host process.
    #[doc(hidden)]
    pub fn prepare_cli_verification(&mut self, required: bool) -> Result<Option<String>, String> {
        self.select_verifier(required, locate_verifier(true))
    }

    fn select_verifier(
        &mut self,
        required: bool,
        verifier: std::io::Result<PathBuf>,
    ) -> Result<Option<String>, String> {
        match verifier {
            Ok(path) => {
                self.verifier = Some(path);
                Ok(None)
            }
            Err(err) if !required && err.kind() == std::io::ErrorKind::NotFound => {
                self.verifier = None;
                Ok(Some(format!("RustyLR skipped verification. {err}")))
            }
            Err(err) => Err(format!("RustyLR verification failed. {err}")),
        }
    }

    /// Verify the complete translation and return the exact checked bytes.
    /// Returns `None` if verification was skipped before code generation.
    pub fn verify_emission(&self) -> Result<Option<String>, String> {
        self.verifier
            .as_ref()
            .map(|_| self.verify_required(None, VerificationRequirements::default()))
            .transpose()
    }

    /// Source-based entry points must never fall back to verifying only
    /// the translation if the parser observation is lost during lowering.
    #[doc(hidden)]
    pub fn verify_parsed_emission(
        &self,
        reference: Option<crate::GrammarArgs>,
        requirements: VerificationRequirements<'_>,
    ) -> Result<Option<String>, String> {
        if self.grammar_input.is_none() {
            return Err("Missing grammar input for verified generation".into());
        }
        if requirements.unique
            || requirements.path_equivalence
            || requirements.action_contract.is_some()
        {
            self.verify_required(reference, requirements).map(Some)
        } else {
            self.verify_emission()
        }
    }

    /// Check the complete emission and require a static proof of uniqueness
    /// of resolved LR paths. Pass the original parsed arguments for an
    /// optimized grammar and `None` for an unoptimized grammar. An optimized
    /// success must have a corresponding success before optimization, with
    /// distinct paths kept distinct. Returns the checked generator bytes.
    pub fn verify_unique_emission(
        &self,
        reference: Option<crate::GrammarArgs>,
    ) -> Result<String, String> {
        self.verify_required(
            reference,
            VerificationRequirements {
                unique: true,
                ..Default::default()
            },
        )
    }

    /// Check one generation and every requested property before returning
    /// certificate bytes. For either path property, pass the same original
    /// arguments as [Self::verify_unique_emission]. Otherwise pass `None`.
    pub fn verify_required(
        &self,
        reference: Option<crate::GrammarArgs>,
        requirements: VerificationRequirements<'_>,
    ) -> Result<String, String> {
        let path = self.verifier.as_deref().ok_or("Missing Lean verifier")?;
        let compare = requirements.unique || requirements.path_equivalence;
        if (self.optimize && compare) != reference.is_some() {
            return Err("Only optimized path checks need an unoptimized reference".into());
        }
        let text = self.certificate_json()?;
        let report = self
            .grammar_input
            .as_ref()
            .map(|input| input.report().to_string());
        let check = |parts: &[&str]| {
            invoke(
                path,
                Check::Generation(requirements),
                report.as_deref(),
                parts,
            )
        };
        // Check both emissions in one invocation. No intermediate files or
        // Rust action execution are needed to construct the reference.
        if let Some(mut args) = reference {
            args.optimization = crate::Optimization::None;
            let mut baseline = Grammar::from_grammar_args(args).map_err(|e| e.short_message())?;
            baseline.verifier.clone_from(&self.verifier);
            baseline.builder = baseline.create_builder().map_err(|e| e.short_message())?;
            baseline.build_grammar();
            drop(baseline.emit_compiletime());
            let before = baseline.certificate_json()?;
            drop(baseline);
            check(&["[", &before, ",", &text, "]"])?;
        } else if compare {
            check(&["[", &text, ",null]"])?;
        } else {
            check(&[&text])?;
        }
        Ok(text)
    }

    fn certificate_json(&self) -> Result<String, String> {
        let mut records = vec![
            json!(["version", Self::CERTIFICATE_VERSION]),
            json!(["generator", self.certificate_header()]),
        ];
        let evidence = self.evidence.borrow();
        let emitted = |r: &&serde_json::Value| r[0] == "encoding" || r[0] == "counted";
        records.extend(evidence.iter().filter(|r| !emitted(r)).cloned());
        self.append_ambiguities(&mut records)?;
        records.extend(self.tables());
        records.extend(evidence.iter().filter(emitted).cloned());
        serde_json::to_string(&records).map_err(|e| e.to_string())
    }
}

#[cfg(all(test, feature = "verification-tests"))]
pub(super) fn check_merge(
    input: &[Row],
    output: &[Row],
    rules: &[(usize, usize)],
) -> Result<(), String> {
    let certificate = StateCertificate {
        pass: StatePass::Merge,
        image: propose_image(input, output),
        input: input.to_vec(),
    };
    check_fragments(&[json!(["merge", [rules, certificate.record(output)[1]]])])
}

#[cfg(all(test, feature = "verification-tests"))]
fn check_fragments(records: &[Value]) -> Result<(), String> {
    run_verifier(
        &find_verifier().map_err(|err| err.to_string())?,
        true,
        &serde_json::to_string(records).map_err(|e| e.to_string())?,
    )
}

pub(super) fn find_verifier() -> std::io::Result<PathBuf> {
    locate_verifier(false)
}

#[cfg(all(test, feature = "verification-tests"))]
fn run_verifier(path: &Path, fragment: bool, text: &str) -> Result<(), String> {
    let check = if fragment {
        Check::Fragment
    } else {
        Check::Generation(VerificationRequirements::default())
    };
    invoke(path, check, None, &[text])
}

/// Extra checks for a verified translation. All requested properties
/// must be confirmed by the same verifier process.
#[derive(Clone, Copy, Default)]
pub struct VerificationRequirements<'a> {
    /// At most one successful syntax path for each input and start.
    pub unique: bool,
    /// Equal syntax counts and ordered builder choices before and after optimization.
    pub path_equivalence: bool,
    /// A complete JSON specification of pure actions and optional merge operators.
    /// This does not constrain arbitrary Rust code.
    pub action_contract: Option<&'a str>,
}

enum Check<'a> {
    Generation(VerificationRequirements<'a>),
    #[cfg(all(test, feature = "verification-tests"))]
    Fragment,
}

fn invoke(
    path: &Path,
    check: Check<'_>,
    report: Option<&str>,
    parts: &[&str],
) -> Result<(), String> {
    use std::io::Write;
    let mut cmd = Command::new(path);
    let (requirements, fragment) = match check {
        Check::Generation(req) => (req, false),
        #[cfg(all(test, feature = "verification-tests"))]
        Check::Fragment => (VerificationRequirements::default(), true),
    };
    let VerificationRequirements {
        unique,
        path_equivalence,
        action_contract,
    } = requirements;
    let bare = report.is_none() && !unique && !path_equivalence && action_contract.is_none();
    if fragment {
        cmd.arg("--fragment");
    } else if bare {
        // Standalone file replay is silent. Even a programmatic grammar
        // needs a positive acknowledgement from the generation verifier.
        cmd.arg("--verify-generation");
    }
    if action_contract.is_some() {
        cmd.arg("--with-action-contract");
    }
    if report.is_some() {
        cmd.arg("--with-grammar-input");
    }
    if unique {
        cmd.arg("--require-unique");
    }
    if path_equivalence {
        cmd.arg("--require-path-equivalence");
    }
    cmd.stdout(if fragment {
        Stdio::null()
    } else {
        Stdio::piped()
    });
    let mut child = cmd
        .stdin(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()
        .map_err(|e| format!("could not start {} ({e})", path.display()))?;
    let sent = {
        let mut input = child.stdin.take().unwrap();
        (|| -> std::io::Result<()> {
            if let Some(contract) = action_contract {
                // Quote the entire file. Even malformed JSON cannot alter
                // the grammar report or either translation in this request.
                input.write_all(b"[")?;
                serde_json::to_writer(&mut input, contract)?;
                input.write_all(b",")?;
            }
            if let Some(report) = report {
                input.write_all(b"[")?;
                input.write_all(report.as_bytes())?;
                input.write_all(b",")?;
            }
            for part in parts {
                input.write_all(part.as_bytes())?;
            }
            if report.is_some() {
                input.write_all(b"]")?;
            }
            if action_contract.is_some() {
                input.write_all(b"]")?;
            }
            Ok(())
        })()
    };
    let out = child.wait_with_output().map_err(|e| e.to_string())?;
    if !out.status.success() {
        let reason = String::from_utf8_lossy(&out.stderr);
        if ((unique || path_equivalence) && reason.starts_with("Unknown"))
            || (action_contract.is_some() && reason.starts_with("action contract rejected:"))
        {
            return Err(reason.trim_end().into());
        }
        return Err(format!(
            "{} failed ({}). Check that rustylr-verify matches the generator revision.\n{reason}",
            path.display(),
            out.status,
        ));
    }
    sent.map_err(|e| e.to_string())?;
    if fragment {
        return Ok(());
    }
    let mut expected = if bare {
        "Certified generation".to_owned()
    } else if report.is_some() {
        "Certified grammar input and generation".to_owned()
    } else {
        "Certified".to_owned()
    };
    if path_equivalence {
        expected.push_str(" with path equivalence");
        if unique {
            expected.push_str(" and uniqueness");
        }
    } else if unique && (report.is_some() || action_contract.is_some()) {
        expected.push_str(" with path uniqueness");
    }
    let claim = if action_contract.is_some() {
        expected.push_str(if unique || path_equivalence {
            " and action contract"
        } else {
            " with action contract"
        });
        "the action contract and generation"
    } else if path_equivalence {
        "all requested path properties"
    } else if unique {
        "path uniqueness"
    } else if report.is_some() {
        "the grammar input and generation"
    } else {
        "generation"
    };
    if out.stdout.trim_ascii() != expected.as_bytes() {
        return Err(format!("Unknown — the verifier did not confirm {claim}"));
    }
    Ok(())
}

#[cfg(all(test, feature = "verification-tests"))]
mod tests;
