//! Native presentation of the same immutable steps used for browser playback.

mod profile;

use std::collections::BTreeSet;
use std::io::{self, BufRead, Read, Write};

use crate::arg::PlaygroundArgs;
use crate::browser::{self, PlaygroundTarget, Source};
use crate::playground::replay::Mode;
use crate::playground::{self, Action, Comparison, Event, Project, Trace};
use clap::ValueEnum;

const HELP: &str =
    "Enter/step | feed | back | goto STEP | run | end | branches | branch N | choose N
tree [raw] | context | link [context] | events | state [N [LEVEL]] | next STATE | break STATE (toggle)
optimization [balanced|speed|size] | replay [LEVEL] [paths|incremental|batch|first] | diagram [RULE] | help | quit";

#[derive(serde::Deserialize)]
struct Sample {
    id: String,
    grammar: String,
    input: String,
    start: Option<String>,
}

pub fn run(mut args: PlaygroundArgs, links: bool) -> Result<(), String> {
    let source = if args.samples || args.sample {
        let samples: Vec<Sample> =
            serde_json::from_str(playground::SAMPLES).map_err(|e| e.to_string())?;
        if args.samples {
            let mut out = io::stdout().lock();
            let result = if args.json {
                out.write_all(playground::SAMPLES.as_bytes())
            } else {
                samples
                    .iter()
                    .try_for_each(|s| writeln!(out, "{}  {:?}", s.id, s.input))
            };
            return match result {
                Err(e) if e.kind() != io::ErrorKind::BrokenPipe => Err(e.to_string()),
                _ => Ok(()),
            };
        }
        let sample = samples
            .into_iter()
            .find(|s| Some(&s.id) == args.grammar.as_ref())
            .ok_or("Unknown sample. Run rustylr playground --samples to list the IDs.")?;
        // A sample with no requested cases follows the same grammar-only
        // workflow as a file. With --case the bundled input is case 1.
        if !args.profile
            || (!args.find_examples && (!args.cases.is_empty() || args.weights.is_some()))
        {
            args.input = args.input.or(Some(sample.input));
        }
        args.start = args.start.or(sample.start);
        sample.grammar
    } else if let Some(grammar) = &args.grammar {
        let mut source = String::new();
        std::fs::File::open(grammar)
            .and_then(|file| {
                file.take(playground::MAX_SOURCE as u64 + 1)
                    .read_to_string(&mut source)
            })
            .map_err(|e| format!("{grammar}: {e}"))?;
        source
    } else {
        return Err("Specify a grammar or use --samples.".into());
    };
    if source.len() > playground::MAX_SOURCE {
        return Err("Keep the grammar within 1 MiB.".into());
    }
    let had_bom = source.starts_with('\u{feff}');
    let source = source.strip_prefix('\u{feff}').unwrap_or(&source);
    let origin = || {
        let name = args.grammar.as_deref()?;
        (links && !args.json).then_some(if args.sample {
            Source::Sample(name)
        } else {
            Source::Path(name)
        })
    };
    let link = |target| browser::show(origin()?, source, target);
    if args.profile {
        let inputs: Vec<_> = args.input.into_iter().chain(args.cases).collect();
        if inputs.is_empty() && args.weights.is_some() {
            return Err(
                "Weights require explicit inputs. Generated examples carry no weight.".into(),
            );
        }
        let mut report = playground::profile::run(
            source,
            inputs,
            args.start.as_deref(),
            args.weights.as_deref(),
            args.preview.as_deref(),
            args.occurrence,
        )?;
        return if args.json {
            // The grammar reader ignores the BOM. Byte offsets exported
            // for tools that edit the original file must still include it.
            if had_bom {
                let hints = report
                    .sites
                    .iter_mut()
                    .filter_map(|site| site.list.as_mut())
                    .flat_map(|hint| &mut hint.occurrences);
                let edits = report
                    .preview
                    .iter_mut()
                    .flat_map(|preview| &mut preview.edits);
                for loc in hints.chain(edits) {
                    loc.byte += '\u{feff}'.len_utf8();
                }
            }
            print_json(&report)
        } else {
            profile::show(&report, args.ask, args.details)?;
            if links {
                link(PlaygroundTarget::Profile {
                    start: report.start,
                    inputs: if report.search.is_some() {
                        vec![]
                    } else {
                        report.samples.into_iter().map(|s| s.input).collect()
                    },
                    weights: args.weights,
                    preview: report.preview.map(|change| change.before),
                    occurrence: args.occurrence,
                });
            }
            Ok(())
        };
    }
    if let Some(path) = &args.inspect_certificate {
        use playground::certificate;
        // Like --verify-certificate, reject pipes before a read can block.
        if !path
            .metadata()
            .map_err(|e| format!("{}: {e}", path.display()))?
            .is_file()
        {
            return Err(format!(
                "{}: expected a regular certificate file",
                path.display()
            ));
        }
        let mut document = String::new();
        std::fs::File::open(path)
            .and_then(|file| {
                file.take(certificate::MAX_BYTES as u64 + 1)
                    .read_to_string(&mut document)
            })
            .map_err(|e| format!("{}: {e}", path.display()))?;
        let report = certificate::inspect(source, args.optimization.as_deref(), &document)?;
        if args.json {
            return print_json(&report);
        }
        println!("{}\n{}", report.title, report.summary);
        for (label, detail) in report.details {
            println!("{label} · {detail}");
        }
        println!("{}", report.scope);
        return Ok(());
    }
    if args.diagram {
        let model = playground::diagram(source)?;
        return if args.json {
            print_json(&model)
        } else {
            alternatives(&model, args.rule.as_deref())?;
            link(PlaygroundTarget::Diagram {
                rule: args.rule,
                graph: None,
                start: None,
            });
            Ok(())
        };
    }
    if let Some(level) = args.replay {
        let data = Project::replay(
            source,
            args.input.as_deref().unwrap_or(""),
            args.start.as_deref(),
            &level,
            args.mode.unwrap_or_default(),
        )?;
        if args.json {
            return print_json(&data);
        }
        let url = link(PlaygroundTarget::Replay {
            start: data.start.clone(),
            input: args.input.unwrap_or_default(),
            level,
            mode: args.mode.unwrap_or_default(),
        });
        return replay(&data, &mut io::stdin().lock().lines(), url.as_deref());
    }
    if let Some(index) = args.state {
        let state = Project::inspect(
            source,
            index,
            args.optimization.as_deref().unwrap_or("none"),
        )?;
        if args.json {
            return print_json(&state);
        }
        print!("{state}");
        link(PlaygroundTarget::State {
            analysis: false,
            level: args.optimization.unwrap_or_else(|| "none".into()),
            index,
        });
        return Ok(());
    }
    if let Some(level) = args.optimization {
        let report = Project::compare(source, &level)?;
        if args.json {
            return print_json(&report);
        }
        optimization(&report);
        link(PlaygroundTarget::Optimization { level });
        return Ok(());
    }
    let project = Project::build(source)?;
    if args.analyze {
        let analysis = project.analysis();
        if args.json {
            return print_json(&analysis);
        }
        let base = origin().and_then(|file| {
            let mut targets = vec![PlaygroundTarget::Analyze {
                level: "none".into(),
            }];
            for pair in analysis.diagnostics.iter().flat_map(|r| &r.lookahead) {
                targets.push(PlaygroundTarget::Lookahead {
                    level: "none".into(),
                    selection: pair.selection.clone(),
                });
            }
            browser::publish(file, source, &targets)
        });
        let mut slot = 1;
        println!(
            "{} | {} states | --optimize none",
            analysis.algorithm, analysis.states
        );
        for report in analysis.diagnostics {
            let at = report
                .line
                .map(|n| format!(" at line {n}"))
                .unwrap_or_default();
            println!("{}{}: {}", report.level, at, report.message);
            if let Some(base) = &base {
                for pair in report.lookahead {
                    slot += 1;
                    println!("  Lookahead {}  {base}/{slot}", pair.number);
                }
            }
        }
        if let Some(base) = base {
            println!("Review diagnostics in Playground: {base}/1");
        }
        return Ok(());
    }
    let trace = project.parse(args.input.as_deref().unwrap_or(""), args.start.as_deref())?;
    if args.json {
        return print_json(&trace);
    }
    let url = link(PlaygroundTarget::Parse {
        start: trace.start.clone(),
        input: args.input.clone().unwrap_or_default(),
        conflict: None,
    });
    explore(
        &project,
        &trace,
        source,
        args.input.as_deref().unwrap_or(""),
        url.as_deref(),
    )
}

fn print_json(value: &impl serde::Serialize) -> Result<(), String> {
    let mut out = io::stdout().lock();
    out.write_all(&playground::json(value)?)
        .and_then(|_| out.write_all(b"\n"))
        .map_err(|e| e.to_string())
}

fn alternatives(model: &playground::Diagram, select: Option<&str>) -> Result<(), String> {
    let mut found = false;
    for (name, lines) in &model.sources {
        if select.is_some_and(|s| s != name) {
            continue;
        }
        found = true;
        for line in lines {
            println!("{name} → {}", if line.is_empty() { "ε" } else { line });
        }
    }
    if found {
        Ok(())
    } else {
        Err("Unknown rule.".into())
    }
}

fn action_label(trace: &Trace, action: Action) -> String {
    match action {
        Action::Reduce { id } => {
            let rule = &trace.rules[id];
            let rhs = if rule.rhs.is_empty() {
                "ε".to_owned()
            } else {
                rule.rhs.join(" ")
            };
            format!("reduce {} → {rhs}", rule.lhs)
        }
        Action::Shift { target, .. } => format!("shift to {target}"),
    }
}

fn token_label(trace: &Trace, pos: usize) -> String {
    match trace.chars.get(pos) {
        Some(s) if trace.mode == "char" => format!("{:?}", s.chars().next().unwrap()),
        Some(s) => s.clone(),
        None => "EOF".into(),
    }
}

fn show(trace: &Trace, at: usize) {
    let step = &trace.steps[at];
    let event = match &step.event {
        Event::Decision { .. } | Event::Candidate { .. } | Event::Recovery { .. } => {
            unreachable!("only browser recovery traces contain recovery events")
        }
        Event::Start => "start".into(),
        Event::Shift { .. } => format!("shift {}", token_label(trace, step.pos - 1)),
        Event::Reduce { rule } => action_label(trace, Action::Reduce { id: *rule }),
        Event::Fork {
            number, actions, ..
        } => {
            let choices = actions
                .iter()
                .enumerate()
                .map(|(i, &a)| format!("{} {}", i + 1, action_label(trace, a)))
                .collect::<Vec<_>>();
            format!("fork {number} | {}", choices.join(" | "))
        }
        Event::Restore { fork, choice } => {
            format!("restore step {}, choice {}", fork + 1, choice + 1)
        }
        Event::Accept => "Accepted by the grammar (syntax only)".into(),
        Event::Prune { .. } => unreachable!("pruning applies only to comparison replay"),
        Event::Reject => "Rejected on this branch".into(),
    };
    let next = token_label(trace, step.pos);
    println!("step {}/{} | {event}", at + 1, trace.steps.len());
    println!(
        "  token {} {next} | state {} | checkpoints: {}",
        step.pos, step.state, step.checkpoints
    );
    let expected = step.expected.join(", ");
    println!(
        "  expected: {}",
        if expected.is_empty() {
            "(none)"
        } else {
            &expected
        }
    );
    let stack = step
        .stack
        .iter()
        .map(|&n| {
            let node = &trace.nodes[n];
            format!("{}@{}", node.label.escape_debug(), node.state)
        })
        .collect::<Vec<_>>();
    println!("  stack: {}", stack.join(" "));
}

fn context(trace: &Trace, at: usize) {
    let step = &trace.steps[at];
    let prefix = &trace.contexts[step.pos];
    let labels = |tokens: &[String]| {
        if tokens.is_empty() {
            "(none)".into()
        } else {
            tokens.join(", ")
        }
    };
    println!("Current stack | {}", labels(&step.expected));
    println!(
        "All paths after {} {} | {}",
        step.pos,
        if step.pos == 1 { "token" } else { "tokens" },
        labels(&prefix.expected)
    );
    for &i in &prefix.steps {
        let arrival = &trace.steps[i];
        println!(
            "  goto {} | branch {} | state {} | {}",
            i + 1,
            arrival.branch + 1,
            arrival.state,
            labels(&arrival.expected)
        );
    }
    println!("Pending checkpoints | {}", step.checkpoints);
    for &i in &step.restores {
        if let Event::Restore { fork, choice } = trace.steps[i].event {
            println!(
                "  goto {} | restore step {}, choice {} | token {} | branch {}",
                i + 1,
                fork + 1,
                choice + 1,
                trace.steps[i].pos,
                trace.steps[i].branch + 1
            );
        }
    }
}

fn optimization(report: &Comparison) {
    let a = &report.before;
    let b = &report.after;
    println!("Final LR tables | none → {}", report.level);
    println!("  Productions     {} → {}", a.rules, b.rules);
    println!("  States          {} → {}", a.states, b.states);
    println!("  Shift entries   {} → {}", a.shifts, b.shifts);
    println!("  Reduce entries  {} → {}", a.reductions, b.reductions);
    println!("  Shift chains    {} → {}", a.chains, b.chains);
    println!(
        "  Folded shifts   {} → {}",
        a.folded_shifts, b.folded_shifts
    );
    println!("  Conflict cells  {} → {}", a.conflicts, b.conflicts);
    println!("  Layout          {} → {}", a.layout, b.layout);
    println!("Changed productions | {}", report.rules.len());
    for rule in &report.rules {
        println!("  {} → {} | {}", rule.before, rule.after, rule.production);
    }
    println!(
        "Competing actions by lookahead | {} groups",
        report.decisions.len()
    );
    for d in &report.decisions {
        println!("  {} | {}", d.lookahead, d.actions.join(" | "));
        println!(
            "    none states {:?} | {} states {:?}",
            d.before, report.level, d.after
        );
    }
    println!(
        "State numbers belong to each table. Counts describe table entries. Runtime event counts can differ."
    );
}

fn print_position(url: Option<&str>, label: &str, suffix: impl FnOnce() -> String) {
    match url {
        Some(url) => println!("{label} in Playground: {url}/{}", suffix()),
        None => println!(
            "No local Playground document. Check the cache and --playground-links setting."
        ),
    }
}

const REPLAY_HELP: &str =
    "Enter/step | back | feed | play | goto FRAME | end | events | link | quit";

fn replay(
    data: &playground::replay::Replay,
    commands: &mut impl Iterator<Item = io::Result<String>>,
    url: Option<&str>,
) -> Result<(), String> {
    let tracks = [&data.before, &data.after];
    let last = data.frames.len() - 1;
    let summary = |t: &playground::replay::Track| {
        format!(
            "{} · Shift {} · Reduce {} · Fold {} · Restore {} · Accept {}",
            t.level, t.shifts, t.reductions, t.folds, t.restores, t.accepted
        )
    };
    println!(
        "Syntax replay · {} · input length {}. A dash holds the preceding step. Tied branches can change order across builds.",
        data.start,
        data.tokens.len()
    );
    if let Some(plan) = &data.planning {
        match plan.mode {
            Mode::First => println!("First result · up to {} following tokens", plan.window),
            Mode::Batch if plan.window == 0 => {
                println!("Batch · error token disables future lookahead")
            }
            Mode::Batch => println!("Batch · up to {} following tokens", plan.window),
            _ => println!("Incremental · current token only"),
        }
        if plan.merges {
            println!("Merge actions are skipped. Preview stops at reductions.");
        }
    }
    for t in tracks {
        let cuts = t
            .pruned
            .map_or_else(String::new, |n| format!(" · Prune {n}"));
        println!("{}{cuts}", summary(t));
    }
    println!("{REPLAY_HELP}");
    let mut at = 0;
    let mut play_until = 0;
    loop {
        let column = |side: usize| {
            let track = tracks[side];
            let i = data.frames[at][side];
            let op = &track.steps[i];
            let label = if at > 0 && data.frames[at - 1][side] == i {
                "—".to_string()
            } else {
                format!("{:?} {}", op.kind, op.detail)
            };
            let stack = op
                .stack
                .iter()
                .map(|&n| track.symbols[n].escape_debug().to_string())
                .collect::<Vec<_>>();
            [
                format!(
                    "{} · step {} · branch {}",
                    track.level,
                    i + 1,
                    op.branch + 1
                ),
                label,
                format!(
                    "state {} · token {} {} · saved {}",
                    op.state,
                    op.pos,
                    data.tokens.get(op.pos).map_or("EOF", String::as_str),
                    op.checkpoints
                ),
                format!("stack [{}]", stack.join(" ")),
            ]
        };
        println!("Frame {}/{}", at + 1, last + 1);
        let left = column(0);
        let width = left
            .iter()
            .map(|s| s.chars().count())
            .max()
            .unwrap_or(0)
            .max(38);
        for (a, b) in left.iter().zip(column(1)) {
            println!("{a:width$} │ {b}");
        }
        if at < play_until {
            at += 1;
            continue;
        }
        play_until = 0;
        print!("replay> ");
        io::stdout().flush().map_err(|e| e.to_string())?;
        let Some(line) = commands.next().transpose().map_err(|e| e.to_string())? else {
            return Ok(());
        };
        match line.split_whitespace().collect::<Vec<_>>().as_slice() {
            [] | ["step"] => at = (at + 1).min(last),
            ["back"] => at = at.saturating_sub(1),
            ["feed"] | ["play"] => {
                if at == last {
                    at = 0;
                }
                play_until = if line.trim() == "feed" {
                    data.stops.iter().copied().find(|&s| s > at).unwrap_or(last)
                } else {
                    last
                };
                at += 1;
            }
            ["end"] => at = last,
            ["goto", n] => match n
                .parse::<usize>()
                .ok()
                .filter(|n| (1..=last + 1).contains(n))
            {
                Some(n) => at = n - 1,
                None => println!("Unknown frame."),
            },
            ["link"] => print_position(url, &format!("Frame {}", at + 1), || {
                browser::position::frame(data, at)
            }),
            ["events"] => {
                use playground::replay::Kind;
                for (i, frame) in data.frames.iter().enumerate() {
                    let mut labels = Vec::new();
                    for (side, track) in tracks.iter().enumerate() {
                        let op = &track.steps[frame[side]];
                        if i > 0
                            && frame[side] != data.frames[i - 1][side]
                            && (matches!(
                                op.kind,
                                Kind::Fork
                                    | Kind::Prune
                                    | Kind::Reject
                                    | Kind::Restore
                                    | Kind::Accept
                            ) || op.fold.is_some())
                        {
                            labels.push(format!(
                                "{} {:?} {} @{}",
                                track.level, op.kind, op.detail, op.pos
                            ));
                        }
                    }
                    if !labels.is_empty() {
                        println!("goto {} | {}", i + 1, labels.join(" | "));
                        if url.is_some() {
                            print_position(url, "  Frame", || browser::position::frame(data, i));
                        }
                    }
                }
            }
            ["quit"] => return Ok(()),
            _ => println!("{REPLAY_HELP}"),
        }
    }
}

fn tree(trace: &Trace, roots: &[usize], level: usize, lists: Option<&playground::lists::Lists>) {
    for &index in roots {
        let node = &trace.nodes[index];
        let list = lists.and_then(|view| view.matched(index));
        println!(
            "{}{} [{}..{}] step {}",
            "  ".repeat(level),
            list.as_ref().map_or_else(
                || node.label.escape_debug().to_string(),
                ToString::to_string
            ),
            node.from,
            node.to,
            node.step + 1
        );
        if let Some(children) = &node.children {
            if let Some(view) = lists
                && list.is_some()
            {
                tree(trace, &view.children(index), level + 1, lists);
            } else {
                tree(trace, children, level + 1, lists);
            }
        }
    }
}

fn explore(
    project: &Project,
    trace: &Trace,
    source: &str,
    input: &str,
    url: Option<&str>,
) -> Result<(), String> {
    println!(
        "Syntax only | start {} | {} | --optimize none",
        trace.start, trace.mode
    );
    println!("Rust code, token patterns, merge actions and error recovery are disabled.");
    println!("{HELP}");
    let mut at = 0;
    let mut stops = BTreeSet::new();
    let mut commands = io::stdin().lock().lines();
    let steps = &trace.steps;
    let last = steps.len() - 1;
    loop {
        show(trace, at);
        print!("> ");
        io::stdout().flush().map_err(|e| e.to_string())?;
        let Some(line) = commands.next().transpose().map_err(|e| e.to_string())? else {
            return Ok(());
        };
        let words = line.split_whitespace().collect::<Vec<_>>();
        let number = words.get(1).and_then(|s| s.parse::<usize>().ok());
        let index = number.and_then(|i| i.checked_sub(1));
        match words.as_slice() {
            [] | ["step"] => at = (at + 1).min(last),
            ["feed"] => {
                if at == last {
                    at = 0;
                }
                // Print each intermediate action on this lookahead. The prompt
                // displays the final shift, branch boundary or breakpoint.
                while at < last {
                    at += 1;
                    if stops.contains(&steps[at].state)
                        || !matches!(steps[at].event, Event::Reduce { .. } | Event::Fork { .. })
                    {
                        break;
                    }
                    show(trace, at);
                }
            }
            ["back"] => at = at.saturating_sub(1),
            ["end"] => at = last,
            ["goto", _] => {
                if let Some(i) = index.filter(|&i| i <= last) {
                    at = i;
                } else {
                    println!("Unknown step.");
                }
            }
            ["run"] => {
                at = (at + 1..=last)
                    .find(|&i| {
                        stops.contains(&steps[i].state)
                            || matches!(
                                steps[i].event,
                                Event::Fork { .. }
                                    | Event::Restore { .. }
                                    | Event::Accept
                                    | Event::Reject
                            )
                    })
                    .unwrap_or(last);
            }
            ["context"] => context(trace, at),
            ["link"] | ["link", "context"] => {
                print_position(url, &format!("Step {}", at + 1), || {
                    browser::position::step(trace, at, words.len() == 2)
                });
            }
            ["events"] => {
                for (i, step) in steps.iter().enumerate() {
                    let label = match step.event {
                        Event::Fork { .. } => "Fork",
                        Event::Restore { .. } => "Restore",
                        Event::Reject => "Reject",
                        Event::Accept => "Accept",
                        _ => continue,
                    };
                    println!(
                        "goto {} | {label} | branch {} | token {}",
                        i + 1,
                        step.branch + 1,
                        step.pos
                    );
                    if url.is_some() {
                        print_position(url, "  Step", || browser::position::step(trace, i, false));
                    }
                }
            }
            ["replay"] | ["replay", _] | ["replay", _, _] => {
                let level = words.get(1).copied().unwrap_or("balanced");
                let mode = words.get(2).copied().unwrap_or("paths");
                let result = Mode::from_str(mode, false).and_then(|mode| {
                    Project::replay(source, input, Some(&trace.start), level, mode)
                });
                match result {
                    Ok(data) => replay(&data, &mut commands, url)?,
                    Err(error) => println!("{error}"),
                }
            }
            ["optimization"] | ["optimization", _] => {
                let level = words.get(1).copied().unwrap_or("balanced");
                match Project::compare(source, level) {
                    Ok(report) => optimization(&report),
                    Err(error) => println!("{error}"),
                }
            }
            ["state"] | ["state", _] | ["state", _, _] => {
                let state = if words.len() == 1 {
                    Some(steps[at].state)
                } else {
                    number
                };
                match state
                    .ok_or("Expected a state number.".to_owned())
                    .and_then(|i| match words.get(2) {
                        Some(level) => Project::inspect(source, i, level),
                        None => project.state(i),
                    }) {
                    Ok(text) => print!("{text}"),
                    Err(error) => println!("{error}"),
                }
            }
            ["break", _] => {
                if let Some(state) = number.filter(|&s| steps.iter().any(|step| step.state == s)) {
                    if stops.remove(&state) {
                        println!("Cleared breakpoint at state {state}.");
                    } else {
                        stops.insert(state);
                        println!("Breakpoint at state {state}.");
                    }
                } else {
                    println!("State not visited.");
                }
            }
            ["next", _] => {
                if let Some(i) = (at + 1..=last).find(|&i| Some(steps[i].state) == number) {
                    at = i;
                } else {
                    println!("No later visit.");
                }
            }
            ["branches"] => {
                for (i, branch) in trace.branches.iter().enumerate() {
                    let path = branch
                        .path
                        .iter()
                        .map(|c| format!("{}→{}", c.fork + 1, c.choice + 1))
                        .collect::<Vec<_>>();
                    println!(
                        "branch {} | {} | steps {}..{} | {}",
                        i + 1,
                        if branch.accepted { "accept" } else { "reject" },
                        branch.start + 1,
                        branch.end + 1,
                        path.join(", ")
                    );
                }
            }
            ["branch", _] => {
                if let Some(b) = index.and_then(|i| trace.branches.get(i)) {
                    at = b.end;
                } else {
                    println!("Unknown branch.");
                }
            }
            ["choose", _] => {
                if let (Event::Fork { actions, .. }, Some(choice)) = (&steps[at].event, index)
                    && choice < actions.len()
                {
                    if choice == 0 {
                        at += 1;
                    } else if let Some(i) = (at + 1..=last).find(|&i| {
                        matches!(steps[i].event, Event::Restore { fork, choice: c }
                            if fork == at && c == choice)
                    }) {
                        at = i;
                    }
                } else {
                    println!("Choose an action at a fork.");
                }
            }
            ["tree"] => tree(
                trace,
                &steps[at].stack,
                0,
                Some(&playground::lists::Lists::new(project, trace)),
            ),
            ["tree", "raw"] => tree(trace, &steps[at].stack, 0, None),
            ["diagram"] | ["diagram", _] => {
                if let Err(error) =
                    alternatives(&playground::diagram(source)?, words.get(1).copied())
                {
                    println!("{error}");
                }
            }
            ["quit"] => return Ok(()),
            _ => println!("{HELP}"),
        }
    }
}
