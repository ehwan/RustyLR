use rusty_lr_core::TerminalSymbol;
use rusty_lr_parser::error::Info;
use rusty_lr_parser::grammar::{Grammar, TerminalClass};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;
use std::fs;
use std::io;
use std::path::Path;

const VERSION: u32 = 1;

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Baseline {
    version: u32,
    conflicts: BTreeSet<Conflict>,
}

#[derive(Serialize, Deserialize, PartialEq, Eq, PartialOrd, Ord)]
#[serde(tag = "kind", rename_all = "snake_case", deny_unknown_fields)]
enum Conflict {
    ShiftReduce {
        lookahead: String,
        shift: String,
        reduce: String,
    },
    ReduceReduce {
        lookahead: String,
        #[serde(deserialize_with = "read_pair")]
        reductions: [String; 2],
    },
}

// The two reductions are interchangeable, including in a reordered JSON file.
fn read_pair<'de, D: serde::Deserializer<'de>>(de: D) -> Result<[String; 2], D::Error> {
    let mut pair = <[String; 2]>::deserialize(de)?;
    pair.sort_unstable();
    Ok(pair)
}

impl std::fmt::Display for Conflict {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::ShiftReduce {
                lookahead,
                shift,
                reduce,
            } => write!(
                f,
                "shift/reduce on {lookahead}: shift in {shift}, reduce {reduce}"
            ),
            Self::ReduceReduce {
                lookahead,
                reductions: [a, b],
            } => write!(f, "reduce/reduce on {lookahead}: {a} and {b}"),
        }
    }
}

fn terminal(grammar: &Grammar, term: TerminalSymbol<TerminalClass>) -> String {
    match term {
        TerminalSymbol::Terminal(index) => {
            // Diagnostic abbreviations can truncate a class or give it a numbered alias.
            let mut names = grammar.terminal_classes[index]
                .terminals
                .iter()
                .map(|&id| grammar.term_pretty_name(id))
                .collect::<Vec<_>>();
            names.sort_unstable();
            if names.len() == 1 {
                names.pop().unwrap()
            } else {
                format!("[{}]", names.join(", "))
            }
        }
        TerminalSymbol::Error => "error".into(),
        TerminalSymbol::Eof => "$".into(),
        TerminalSymbol::VirtualStart(_) => {
            unreachable!("start markers never compete with reductions")
        }
    }
}

fn collect(grammar: &Grammar) -> BTreeSet<Conflict> {
    let production = |index: usize| {
        grammar.builder.rules[index]
            .rule
            .clone()
            .map(
                |term| terminal(grammar, term),
                |nt| grammar.nonterm_pretty_name(nt),
            )
            .to_string()
    };
    let mut conflicts = BTreeSet::new();
    // The collector already filtered allowed cells. Expand complete groups, not
    // the limited sample of counterexamples or their state-dependent backtraces.
    for info in &grammar.infos {
        match info {
            Info::ShiftReduceConflictGLR {
                term,
                shift_rules,
                reduce_rules,
                ..
            } => {
                let lookahead = terminal(grammar, *term);
                for &index in shift_rules {
                    let shift = production(index);
                    for (rule, _) in reduce_rules {
                        conflicts.insert(Conflict::ShiftReduce {
                            lookahead: lookahead.clone(),
                            shift: shift.clone(),
                            reduce: production(*rule),
                        });
                    }
                }
            }
            Info::ReduceReduceConflictGLR {
                terms,
                reduce_rules,
                ..
            } => {
                let mut rules: Vec<_> =
                    reduce_rules.iter().map(|(id, _)| production(*id)).collect();
                rules.sort_unstable();
                for &term in terms {
                    let lookahead = terminal(grammar, term);
                    for (i, a) in rules.iter().enumerate() {
                        for b in &rules[i + 1..] {
                            conflicts.insert(Conflict::ReduceReduce {
                                lookahead: lookahead.clone(),
                                reductions: [a.clone(), b.clone()],
                            });
                        }
                    }
                }
            }
            _ => {}
        }
    }
    conflicts
}

pub(super) fn save(grammar: &Grammar, input: &Path, path: &Path) -> io::Result<()> {
    if path.try_exists()? {
        if !path.metadata()?.is_file() {
            return Err(io::Error::other("expected a regular file"));
        }
        if path.canonicalize()? == input.canonicalize()? {
            return Err(io::Error::other("the baseline would overwrite the grammar"));
        }
    }
    let baseline = Baseline {
        version: VERSION,
        conflicts: collect(grammar),
    };
    let mut bytes = serde_json::to_vec_pretty(&baseline)?;
    bytes.push(b'\n');
    super::output::write(path, &bytes)?;
    println!(
        "Saved conflict baseline to {} ({} total)",
        path.display(),
        baseline.conflicts.len()
    );
    Ok(())
}

pub(super) fn check(grammar: &Grammar, path: &Path) -> io::Result<bool> {
    if !path.metadata()?.is_file() {
        return Err(io::Error::other("expected a regular file"));
    }
    let baseline: Baseline = serde_json::from_slice(&fs::read(path)?)?;
    if baseline.version != VERSION {
        return Err(io::Error::other(format!(
            "unsupported conflict baseline version {}",
            baseline.version
        )));
    }
    let previous = baseline.conflicts;
    let current = collect(grammar);
    for conflict in current.difference(&previous) {
        println!("New {conflict}");
    }
    for conflict in previous.difference(&current) {
        println!("Resolved {conflict}");
    }
    let existing = current.intersection(&previous).count();
    let new = current.len() - existing;
    println!(
        "Conflicts: {new} new, {} resolved, {existing} existing",
        previous.len() - existing
    );
    Ok(new == 0)
}
