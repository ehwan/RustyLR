//! Human-readable DFS profile. The JSON renderer uses the shared report directly.
use crate::playground::profile::{Report, Site, Visit};
use std::collections::BTreeSet;
use std::io::{self, Write};

pub(super) fn show(report: &Report, ask: bool, details: bool) -> Result<(), String> {
    match display(report, ask, details, &mut io::stdout().lock()) {
        Err(e) if e.kind() != io::ErrorKind::BrokenPipe => Err(e.to_string()),
        _ => Ok(()),
    }
}

fn preview(
    report: &Report,
    change: &crate::playground::profile::preview::Preview,
    details: bool,
    out: &mut impl Write,
) -> io::Result<()> {
    use crate::playground::profile::preview::Change;
    let labels = change
        .edits
        .iter()
        .map(|loc| format!("{}:{}", loc.line, loc.column + 1))
        .collect::<Vec<_>>()
        .join(", ");
    writeln!(
        out,
        "\nGrammar preview · {} → {} · line:column {labels}",
        change.before, change.after
    )?;
    writeln!(
        out,
        "Rebuilt the edited grammar in memory. Source unchanged."
    )?;
    writeln!(
        out,
        "Before → after · shifts and reductions to the first success or failure and across all paths."
    )?;
    if report.search.is_some() {
        writeln!(
            out,
            "Generated examples from the original grammar. A missing example is inconclusive."
        )?;
    }
    if report.samples[0].weight.is_none() {
        writeln!(
            out,
            "No workload assumed. Use --weights with explicit inputs to compare totals."
        )?;
    }
    let diff = |a: u64, b: u64| {
        if a == b {
            format!("{a} → {b}")
        } else {
            format!("{a} → {b} ({:+})", b as i64 - a as i64)
        }
    };
    writeln!(
        out,
        "\n  {:<12}{:<22}{:<22}{:<12}Syntax",
        "Input", "First or failure", "All paths", "Results"
    )?;
    for row in &change.comparisons {
        let old = &row.before;
        let new = &row.after;
        let status = match row.change {
            Change::Reordered if row.first_changed => "First result and order changed",
            Change::Reordered => "Later results reordered",
            Change::ResultsChanged if row.first_changed => "Results changed, including the first",
            Change::ResultsChanged => "Results changed",
            Change::NowAccepts => "Now accepts",
            Change::NowRejects => "Now rejects",
            Change::BothReject => "Both reject",
            Change::FailureChanged => "Failure changed",
            Change::Same => "Same results and order",
        };
        writeln!(
            out,
            "  {:<12}{:<22}{:<22}{:<12}{status}",
            format!("#{}", row.sample + 1),
            diff(old.first as u64, new.first as u64),
            diff(old.all as u64, new.all as u64),
            format!("{} → {}", old.results.len(), new.results.len())
        )?;
    }
    if let Some(work) = &change.weighted {
        writeln!(
            out,
            "  {:<12}{:<21} {}",
            "Weighted",
            diff(work.first[0], work.first[1]),
            diff(work.all[0], work.all[1])
        )?;
    }
    for row in &change.comparisons {
        let sample = &report.samples[row.sample];
        write!(out, "\n  #{} {:?}", row.sample + 1, sample.input)?;
        if let Some(w) = sample.weight {
            write!(out, " · weight {w}")?;
        }
        writeln!(out)?;
        for (label, run) in [("Before", &row.before), ("After", &row.after)] {
            if let Some(f) = &run.failure {
                writeln!(
                    out,
                    "    {label} · rejected · furthest token {} · expected {}",
                    f.position,
                    f.expected.join(", ")
                )?;
            }
            for (i, result) in
                run.results
                    .iter()
                    .enumerate()
                    .take(if details { usize::MAX } else { 1 })
            {
                write!(out, "    {label} {} · ", i + 1)?;
                write_detail(out, result)?;
                writeln!(out)?;
            }
        }
        if matches!(row.change, Change::Reordered | Change::ResultsChanged) {
            let order = row
                .order
                .iter()
                .map(|n| n.map_or("new".into(), |id| id.to_string()))
                .collect::<Vec<_>>()
                .join(", ");
            writeln!(
                out,
                "    Edited order by original result number · [{order}]"
            )?;
        }
        if row.before.rejected != row.after.rejected {
            writeln!(
                out,
                "    Rejected paths · {} → {}",
                row.before.rejected, row.after.rejected
            )?;
        }
    }
    if !details {
        writeln!(
            out,
            "\nUse --details for every result and the original profile."
        )?;
    }
    writeln!(
        out,
        "Check Rust values, side effects and recovery with the generated parser before adopting the edit."
    )
}

fn write_detail(out: &mut impl Write, detail: &str) -> io::Result<()> {
    for ch in detail.chars() {
        if ch.is_control() {
            write!(out, "{}", ch.escape_debug())?;
        } else {
            write!(out, "{ch}")?;
        }
    }
    Ok(())
}

fn display(report: &Report, mut ask: bool, details: bool, out: &mut impl Write) -> io::Result<()> {
    writeln!(out, "Backtracking profile · {}", report.start)?;
    writeln!(
        out,
        "Syntax only · none table · Rust actions, recovery, merges and batch pruning off"
    )?;
    if let Some(change) = &report.preview {
        preview(report, change, details, out)?;
        if !details && !ask {
            return Ok(());
        }
        writeln!(out, "\nOriginal grammar · local priority estimates")?;
    }
    if let Some(search) = &report.search {
        writeln!(
            out,
            "Grammar search · {} of {} shift/reduce cells · {} candidates · {} incomplete",
            search.explored, search.cells, search.checked, search.incomplete
        )?;
        if search.cells == 0 {
            return writeln!(
                out,
                "No unresolved shift/reduce cell in this table. Pass an input to check other forks."
            );
        }
        writeln!(
            out,
            "Up to {} tokens. A missing example is inconclusive.",
            search.max_tokens
        )?;
        if report.sites.is_empty() {
            return writeln!(
                out,
                "No example found within the search limits. Try an explicit input."
            );
        }
    }
    if report.samples[0].weight.is_none() {
        writeln!(
            out,
            "No workload assumed. Use --weights with explicit inputs to compare totals."
        )?;
    }
    if details || report.search.is_none() {
        for (i, s) in report.samples.iter().enumerate() {
            let label = if s.accepted == 1 {
                "success"
            } else {
                "successes"
            };
            writeln!(
                out,
                "  #{} {:?} · {} {label} · first or failure {} · all {}",
                i + 1,
                s.input,
                s.accepted,
                s.first,
                s.all
            )?;
        }
    }
    if report.sites.is_empty() {
        return writeln!(
            out,
            "No fork was observed. Omit the input to search for examples."
        );
    }
    writeln!(
        out,
        "Token positions start at zero. Action 1 comes first in the current DFS order."
    )?;
    writeln!(
        out,
        "Work counts shifts and reductions. Each priority applies at every visit to one cell."
    )?;
    if !ask
        && report.sites.iter().any(|site| {
            site.visits
                .iter()
                .any(|v| v.outcomes.iter().filter(|o| o.successes > 0).count() > 1)
        })
    {
        writeln!(
            out,
            "Use --ask to choose between successful readings. No preference is assumed."
        )?;
    }
    for site in &report.sites {
        writeln!(
            out,
            "\nState {} on {} · {} visits · {} restores · {} repeated shifts",
            site.state,
            site.lookahead,
            site.visits.len(),
            site.restores,
            site.repeated_shifts
        )?;
        for (i, action) in site.actions.iter().enumerate() {
            writeln!(out, "  [{}] {}", i + 1, action)?;
        }
        if let Some(e) = &site.examples {
            writeln!(out)?;
            for (index, label) in [
                (e.shift_only, "Shift only"),
                (e.reduce_only, "Reduce only"),
                (e.both, "Both"),
            ] {
                if let Some(i) = index {
                    let v = &site.visits[i];
                    writeln!(
                        out,
                        "  {label} · {:?} · #{} at token {} · step {}",
                        report.samples[v.sample].input,
                        v.sample + 1,
                        v.position,
                        v.fork
                    )?;
                    if !details {
                        for (name, o) in site.priorities.iter().zip(&v.outcomes) {
                            if o.successes == 0 {
                                writeln!(out, "    {name} · {}", o.detail)?;
                            }
                        }
                    }
                } else if report.search.is_some() {
                    writeln!(out, "  {label} · not found within search limits")?;
                } else {
                    writeln!(out, "  {label} · not observed in these inputs")?;
                }
            }
        }
        work(report, site, out)?;
        writeln!(out, "\n  Hint · {}", site.hint)?;
        if let Some(hint) = &site.list {
            let name = hint.before.replace('\'', "'\\''");
            writeln!(out, "  Rebuild and compare · --preview='{name}'")?;
            if hint.occurrences.len() > 1 {
                writeln!(
                    out,
                    "  Applies to all {} locations. Use --occurrence N for one in source order.",
                    hint.occurrences.len()
                )?;
            }
        }
        let mut choices = BTreeSet::new();
        for (index, visit) in site.visits.iter().enumerate() {
            let ambiguous = visit.outcomes.iter().filter(|o| o.successes > 0).count() > 1;
            let representative = site
                .examples
                .as_ref()
                .is_none_or(|e| [e.shift_only, e.reduce_only, e.both].contains(&Some(index)));
            if !details && (!ambiguous || (report.search.is_some() && !representative)) {
                continue;
            }
            let sample = &report.samples[visit.sample];
            writeln!(
                out,
                "\n  #{} {:?} · token {} · step {}",
                visit.sample + 1,
                sample.input,
                visit.position,
                visit.fork
            )?;
            for (i, o) in visit.outcomes.iter().enumerate() {
                let name = &site.priorities[i];
                if let Some(b) = o.branch {
                    let label = if o.successes == 1 {
                        "success"
                    } else {
                        "successes"
                    };
                    write!(
                        out,
                        "    [{}] {name} · {} {label} · branch {b}",
                        i + 1,
                        o.successes
                    )?;
                    for list in &o.lists {
                        write!(out, " · {list} [{}..{})", list.from, list.to)?;
                    }
                    if let Some(g) = &o.group
                        && !o.lists.iter().any(|list| {
                            list.from == g.from && list.to == g.to && list.label == g.label
                        })
                    {
                        write!(out, " · {} {:?} [{}..{})", g.label, g.text, g.from, g.to)?;
                    }
                    writeln!(out)?;
                    if details || o.group.is_none() {
                        write!(out, "        ")?;
                        write_detail(out, &o.detail)?;
                        writeln!(out)?;
                    }
                } else {
                    writeln!(out, "    [{}] {name} · {}", i + 1, o.detail)?;
                }
            }
            if ask && ambiguous {
                ask = prompt(report, site, visit, &mut choices, out)?;
            }
        }
    }
    if !details {
        writeln!(
            out,
            "\nUse --details for every visit and tree preview, or --json for structured output."
        )?;
    }
    Ok(())
}

// Keep the matrix readable for two alternatives. A reduce/reduce cell
// can have many actions, so use a vertical list for wider reports.
fn work(report: &Report, site: &Site, out: &mut impl Write) -> io::Result<()> {
    writeln!(out)?;
    let compact = site.priorities.len() <= 3;
    let weighted = site.weighted_first.is_some();
    if compact {
        write!(out, "  {:<8}", "Input")?;
        if weighted {
            write!(out, "{:>8}", "Weight")?;
        }
        for name in &site.priorities {
            write!(out, "{:>17}", format!("{name} first"))?;
        }
        writeln!(out, "{:>12}", "All paths")?;
    }
    let mut changed = vec![];
    let mut row = |label: &str, weight: Option<u32>, first: &[u64], all: u64| -> io::Result<()> {
        if compact {
            write!(out, "  {label:<8}")?;
            if weighted {
                write!(
                    out,
                    "{:>8}",
                    weight.map(|n| n.to_string()).unwrap_or_default()
                )?;
            }
            for n in first {
                write!(out, "{n:>17}")?;
            }
            writeln!(out, "{all:>12}")
        } else {
            write!(out, "  {label}")?;
            if let Some(w) = weight {
                write!(out, " · weight {w}")?;
            }
            writeln!(out, " · all paths {all}")?;
            for (name, n) in site.priorities.iter().zip(first) {
                writeln!(out, "    {name} first · {n}")?;
            }
            Ok(())
        }
    };
    for (i, s) in report.samples.iter().enumerate() {
        let cost = site.costs.iter().find(|c| c.sample == i);
        if cost.is_none() && !weighted {
            continue;
        }
        let first = cost.map_or_else(
            || vec![s.first as u64; site.actions.len()],
            |c| c.first.iter().map(|&v| v as u64).collect(),
        );
        let label = format!("#{}", i + 1);
        row(&label, s.weight, &first, s.all as u64)?;
        if let Some(c) = cost
            && c.branches.iter().any(|b| b != &c.branches[0])
        {
            changed.push(label);
        }
    }
    if let Some(first) = &site.weighted_first {
        row("Weighted", None, first, site.weighted_all.unwrap())?;
        let min = *first.iter().min().unwrap();
        let best: Vec<_> = site
            .priorities
            .iter()
            .zip(first)
            .filter(|(_, v)| **v == min)
            .map(|(name, _)| name.as_str())
            .collect();
        if best.len() == first.len() {
            writeln!(out, "  All priorities tie on weighted work.")?;
        } else {
            writeln!(
                out,
                "  Lowest weighted work · {} first ({min})",
                best.join(" or ")
            )?;
        }
    }
    if !changed.is_empty() {
        writeln!(out, "  First branch changes for {}.", changed.join(", "))?;
    }
    Ok(())
}

fn prompt(
    report: &Report,
    site: &Site,
    visit: &Visit,
    choices: &mut BTreeSet<usize>,
    out: &mut impl Write,
) -> io::Result<bool> {
    let shortcuts = site.priorities.iter().any(|a| a == "Shift") && site.priorities.len() == 2;
    let keys = if shortcuts { "s/r, " } else { "" };
    loop {
        write!(
            out,
            "  Which successful path should come first? [number, {keys}Enter skips, q ends] "
        )?;
        out.flush()?;
        let mut line = String::new();
        if io::stdin().read_line(&mut line)? == 0 {
            return Ok(false);
        }
        let answer = line.trim().to_ascii_lowercase();
        let choice = match answer.as_str() {
            "" => return Ok(true),
            "q" => return Ok(false),
            "s" | "shift" if shortcuts => site.priorities.iter().position(|a| a == "Shift"),
            "r" | "reduce" if shortcuts => site.priorities.iter().position(|a| a == "Reduce"),
            _ => answer.parse::<usize>().ok().and_then(|n| n.checked_sub(1)),
        };
        if let Some(i) = choice
            && visit.outcomes.get(i).is_some_and(|o| o.successes > 0)
        {
            if let Some(totals) = &site.weighted_first
                && totals.iter().any(|&v| v < totals[i])
            {
                writeln!(
                    out,
                    "  Another priority uses fewer weighted steps across all visits. Check the intended reading."
                )?;
            }
            choices.insert(i);
            if choices.len() > 1 {
                writeln!(
                    out,
                    "  Preferences differ at this conflict. Inspect the callers before changing the order."
                )?;
            } else if i == 0 {
                writeln!(
                    out,
                    "  The current order already tries {} first. Keep it for this visit.",
                    site.priorities[i]
                )?;
            } else if let Some(list) = &site.list {
                writeln!(
                    out,
                    "  To try {} first, test {} → {} and check every caller.",
                    site.priorities[i], list.before, list.after
                )?;
            }
            let expectation = serde_json::json!({
                "input": report.samples[visit.sample].input, "start": report.start, "position": visit.position,
                "fork": visit.fork, "preferred_action": site.actions[i], "example_branch": visit.outcomes[i].branch
            });
            writeln!(out, "  Local expectation only · {expectation}")?;
            return Ok(true);
        }
        writeln!(
            out,
            "  Enter the number of a successful path or press Enter."
        )?;
    }
}
