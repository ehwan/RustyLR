use rusty_lr_core::TerminalSymbol;
use rusty_lr_core::builder::ConfirmedAmbiguity;
use rusty_lr_parser::error::Info;
use rusty_lr_parser::grammar::{Grammar, TerminalClass};
use serde::{Deserialize, Serialize};
use std::collections::BTreeSet;
use std::fs;
use std::io;
use std::path::Path;

const VERSION: u32 = 1;
const VERSION_WITH_AMBIGUITIES: u32 = 2;

#[derive(Serialize, Deserialize)]
#[serde(deny_unknown_fields)]
struct Baseline {
    version: u32,
    conflicts: BTreeSet<Conflict>,
    #[serde(
        default,
        skip_serializing_if = "Option::is_none",
        deserialize_with = "read_confirmed"
    )]
    confirmed_ambiguities: Option<BTreeSet<Conflict>>,
}

impl Baseline {
    fn validate(&self) -> io::Result<()> {
        match (self.version, &self.confirmed_ambiguities) {
            (VERSION, None) => Ok(()),
            (VERSION_WITH_AMBIGUITIES, Some(pairs))
                if pairs.iter().all(|p| p.represented_in(&self.conflicts)) =>
            {
                Ok(())
            }
            (VERSION | VERSION_WITH_AMBIGUITIES, _) => Err(io::Error::other(
                "invalid ambiguity evidence in conflict baseline",
            )),
            _ => Err(io::Error::other(format!(
                "unsupported conflict baseline version {}",
                self.version
            ))),
        }
    }
}

// A missing field identifies the original format. An explicit null is invalid.
fn read_confirmed<'de, D: serde::Deserializer<'de>>(
    de: D,
) -> Result<Option<BTreeSet<Conflict>>, D::Error> {
    BTreeSet::deserialize(de).map(Some)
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

impl Conflict {
    fn represented_in(&self, conflicts: &BTreeSet<Self>) -> bool {
        if conflicts.contains(self) {
            return true;
        }
        // A cell with a shift and two reductions has two shift/reduce
        // entries in v1. Replay can also confirm the two reductions against
        // each other. Keep that evidence without changing conflict counts.
        let Self::ReduceReduce {
            lookahead,
            reductions: [a, b],
        } = self
        else {
            return false;
        };
        conflicts.iter().any(|item| {
            let Self::ShiftReduce {
                lookahead: term,
                shift,
                reduce,
            } = item
            else {
                return false;
            };
            term == lookahead
                && reduce == a
                && conflicts.contains(&Self::ShiftReduce {
                    lookahead: term.clone(),
                    shift: shift.clone(),
                    reduce: b.clone(),
                })
        })
    }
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

fn collect(grammar: &Grammar) -> Baseline {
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
    let confirmed_ambiguities = grammar.builder.confirmed_ambiguities.as_ref().map(|pairs| {
        pairs
            .iter()
            .map(|&pair| match pair {
                ConfirmedAmbiguity::ShiftReduce {
                    lookahead,
                    shift,
                    reduce,
                } => Conflict::ShiftReduce {
                    lookahead: terminal(grammar, lookahead),
                    shift: production(shift),
                    reduce: production(reduce),
                },
                ConfirmedAmbiguity::ReduceReduce {
                    lookahead,
                    reductions,
                } => {
                    let mut reductions = reductions.map(production);
                    reductions.sort_unstable();
                    Conflict::ReduceReduce {
                        lookahead: terminal(grammar, lookahead),
                        reductions,
                    }
                }
            })
            .collect()
    });
    Baseline {
        version: if confirmed_ambiguities.is_some() {
            VERSION_WITH_AMBIGUITIES
        } else {
            VERSION
        },
        conflicts,
        confirmed_ambiguities,
    }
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
    let baseline = collect(grammar);
    baseline.validate()?;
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
    baseline.validate()?;
    let previous = baseline.conflicts;
    let Baseline {
        conflicts: current,
        confirmed_ambiguities,
        ..
    } = collect(grammar);
    let mut newly_confirmed = 0;
    if let Some(confirmed) = confirmed_ambiguities {
        let known = baseline.confirmed_ambiguities.ok_or_else(|| io::Error::other(
            "baseline has no ambiguity evidence. Save the original grammar with --save-conflicts and --track-ambiguity first"
        ))?;
        // A new conflict already fails the ordinary check. Report a change
        // in evidence only for production pairs that existed in both grammars.
        for pair in confirmed.difference(&known).filter(|pair| {
            previous.contains(*pair) || (!current.contains(*pair) && pair.represented_in(&previous))
        }) {
            println!("Newly confirmed ambiguity: {pair}");
            newly_confirmed += 1;
        }
        println!("Newly confirmed ambiguities in existing conflicts: {newly_confirmed}");
    }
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
    Ok(new == 0 && newly_confirmed == 0)
}
