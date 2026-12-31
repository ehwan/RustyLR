//! A link selects one typed operation in a snapshot of a grammar. CLI
//! presenters do not need to know where the viewer lives or how it loads.
mod cache;
mod cases;

use crate::arg::GenerateArgs;
use crate::playground::{MAX_SOURCE, replay::Mode};
use rusty_lr_parser::{Optimization, grammar::Grammar};
use serde::Serialize;
use std::{cell::OnceCell, collections::BTreeMap, io::IsTerminal};

#[derive(clap::ValueEnum, Clone, Copy, Debug)]
pub enum LinkMode {
    Auto,
    Always,
    Never,
}

impl LinkMode {
    pub fn enabled(self) -> bool {
        match self {
            Self::Always => true,
            Self::Never => false,
            Self::Auto => std::io::stdout().is_terminal(),
        }
    }
}

/// State numbers refer to a specific final table. Analysis states precede
/// compression and cannot be looked up by number in this inspector.
#[derive(Serialize)]
#[serde(tag = "op", rename_all = "lowercase")]
pub(crate) enum PlaygroundTarget {
    Analyze {
        level: String,
    },
    Diagram {
        rule: Option<String>,
    },
    State {
        analysis: bool,
        level: String,
        index: usize,
    },
    Optimization {
        level: String,
    },
    Parse {
        start: String,
        input: String,
        conflict: Option<Conflict>,
    },
    Replay {
        start: String,
        input: String,
        level: String,
        mode: Mode,
    },
}

#[derive(Serialize)]
pub(crate) struct Conflict {
    analysis: usize,
    mode: &'static str,
    fork: usize,
    pos: usize,
    choices: [usize; 2],
    branches: [usize; 2],
    actions: [Option<usize>; 2],
}

impl PlaygroundTarget {
    fn label(&self) -> &'static str {
        match self {
            Self::Analyze { .. } => "Review diagnostics",
            Self::Diagram { .. } => "View diagram",
            Self::State { .. } => "Inspect state",
            Self::Optimization { .. } => "Compare tables",
            Self::Parse { .. } => "View parse",
            Self::Replay { .. } => "Compare input replay",
        }
    }
}

pub(crate) enum Source<'a> {
    Path(&'a str),
    Sample(&'a str),
}

fn publish(file: Source<'_>, source: &str, targets: &[PlaygroundTarget]) -> Option<String> {
    if source.len() > MAX_SOURCE {
        return None;
    }
    match cache::publish(file, source, targets) {
        Ok(url) => url,
        Err(e) => {
            eprintln!("note: Could not save the local Playground link ({e}).");
            None
        }
    }
}

pub(crate) fn show(file: Source<'_>, source: &str, target: PlaygroundTarget) {
    let label = target.label();
    if let Some(base) = publish(file, source, &[target]) {
        println!("{label} in Playground: {base}/1");
    }
}

// All links emitted during one invocation have to address the same
// document. Finish publishing it before the first warning is printed.
pub(crate) fn generation(
    args: &GenerateArgs,
    file: &str,
    grammar: &Grammar,
    source: &str,
    summaries: &mut Vec<String>,
) -> BTreeMap<usize, Vec<String>> {
    let mut targets = Vec::new();
    let mut sites = Vec::new();
    let project = OnceCell::new();
    let source = source.strip_prefix('\u{feff}').unwrap_or(source);
    if !args.no_conflict && source.len() <= MAX_SOURCE {
        for (index, info) in grammar.infos.iter().enumerate() {
            if !info.is_glr_conflict()
                || grammar.is_info_allowed(info)
                || grammar.denies_conflict(info)
            {
                continue;
            }
            for (number, target) in cases::collect(grammar, info, source, &project) {
                targets.push(target);
                sites.push((index, number));
            }
        }
    }
    let level = match grammar.optimization {
        Optimization::None => "none",
        Optimization::Balanced => "balanced",
        Optimization::Speed => "speed",
        Optimization::Size => "size",
    };
    if let Some(index) = args.state
        && index < grammar.states.len()
    {
        targets.push(PlaygroundTarget::State {
            analysis: false,
            level: level.into(),
            index,
        });
    }
    if let Some(index) = args.analysis_state
        && grammar.analysis_state.is_some()
    {
        targets.push(PlaygroundTarget::State {
            analysis: true,
            level: level.into(),
            index,
        });
    }
    if args.explain_optimization && level != "none" {
        targets.push(PlaygroundTarget::Optimization {
            level: level.into(),
        });
    }
    if args.analyze
        && !args.no_conflict
        && args.analysis_state.is_none()
        && args.state.is_none()
        && (!args.explain_optimization || level == "none")
    {
        targets.push(PlaygroundTarget::Analyze {
            level: level.into(),
        });
    }
    let mut notes = BTreeMap::<usize, Vec<String>>::new();
    let Some(base) = publish(Source::Path(file), source, &targets) else {
        return notes;
    };
    for (i, target) in targets.iter().enumerate().skip(sites.len()) {
        summaries.push(format!(
            "{} in Playground: {base}/{}",
            target.label(),
            i + 1
        ));
    }
    for (i, (index, number)) in sites.into_iter().enumerate() {
        let lines = notes.entry(index).or_default();
        if lines.is_empty() {
            lines.push("Open in Playground (local copy includes the grammar)".into());
        }
        lines.push(format!("  Case {number}  {base}/{}", i + 1));
    }
    notes
}
