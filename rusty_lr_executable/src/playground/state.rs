use rusty_lr_parser::grammar::{Grammar, StateDetails};
use std::fmt::Write;

fn format_fold(grammar: &Grammar, fold: rusty_lr_core::parser::table::FoldAction) -> String {
    let term_class_map = |term| grammar.class_pretty_name_list(term, 4);
    let nonterm_map = |nonterm| grammar.nonterm_pretty_name(nonterm);
    match fold {
        rusty_lr_core::parser::table::FoldAction::None => String::new(),
        rusty_lr_core::parser::table::FoldAction::Init { rule } => {
            let rule_str = grammar.builder.rules[rule as usize]
                .rule
                .clone()
                .map(term_class_map, nonterm_map)
                .to_string();
            format!(" [fold: Init({rule_str})]")
        }
        rusty_lr_core::parser::table::FoldAction::InitEmpty { rule } => {
            let rule_str = grammar.builder.rules[rule as usize]
                .rule
                .clone()
                .map(term_class_map, nonterm_map)
                .to_string();
            format!(" [fold: InitEmpty({rule_str})]")
        }
        rusty_lr_core::parser::table::FoldAction::AppendLoop { rule, pop_extra } => {
            let rule_str = grammar.builder.rules[rule as usize]
                .rule
                .clone()
                .map(term_class_map, nonterm_map)
                .to_string();
            format!(" [fold: AppendLoop({rule_str}, pop_extra={pop_extra})]")
        }
        rusty_lr_core::parser::table::FoldAction::AppendEmptyLoop { rule, pop_extra } => {
            let rule_str = grammar.builder.rules[rule as usize]
                .rule
                .clone()
                .map(term_class_map, nonterm_map)
                .to_string();
            format!(" [fold: AppendEmptyLoop({rule_str}, pop_extra={pop_extra})]")
        }
    }
}

pub fn render(
    grammar: &Grammar,
    label: &str,
    index: usize,
    details: Option<&StateDetails>,
) -> Result<String, String> {
    let mut out = String::new();
    let Some(StateDetails {
        state,
        from_states,
        similar_states,
    }) = details
    else {
        return Err(format!("{label} {index} does not exist."));
    };
    let term_class_map = |term| grammar.class_pretty_name_list(term, 4);
    let nonterm_map = |nonterm| grammar.nonterm_pretty_name(nonterm);

    writeln!(out, "{label} {index}:").unwrap();
    writeln!(out, "Production Rules: {{").unwrap();
    for rule in &state.ruleset {
        let rule = grammar.builder.rules[rule.production_idx]
            .rule
            .clone()
            .map(term_class_map, nonterm_map)
            .into_shifted(rule.dot);
        writeln!(out, "    {}", rule).unwrap();
    }
    writeln!(out, "}}").unwrap();
    if let Some(chain) = &state.chain {
        let steps = chain
            .steps
            .iter()
            .map(|(term, _)| term_class_map(*term))
            .collect::<Vec<_>>()
            .join(" -> ");
        writeln!(out, "Linear Shift Chain: {{").unwrap();
        writeln!(out, "    {steps} => {label} {}", chain.target).unwrap();
        writeln!(out, "}}").unwrap();
    }
    if !state.shift_goto_map_term.is_empty() {
        writeln!(out, "Shift/Goto on Terminals: {{").unwrap();
        for (term, target) in &state.shift_goto_map_term {
            let term = term_class_map(*term);
            let fold = format_fold(grammar, target.fold);
            writeln!(out, "    {term:>4} => {label} {}{fold}", target.state).unwrap();
        }
        writeln!(out, "}}").unwrap();
    }
    if !state.shift_goto_map_nonterm.is_empty() {
        writeln!(out, "Shift/Goto on Non-Terminals: {{").unwrap();
        for (nonterm, target) in &state.shift_goto_map_nonterm {
            let nonterm = nonterm_map(*nonterm);
            let fold = format_fold(grammar, target.fold);
            writeln!(out, "    {nonterm:>4} => {label} {}{fold}", target.state).unwrap();
        }
        writeln!(out, "}}").unwrap();
    }
    if !state.reduce_map.is_empty() {
        writeln!(out, "Reduce on Terminals: {{").unwrap();
        for (term, rules) in &state.reduce_map {
            let shift_first_tag = if state.shift_first_terms.binary_search(term).is_ok() {
                " [shift-first]"
            } else {
                ""
            };
            let term = term_class_map(*term);
            let preline = format!("    {term:>4} => {{ ");
            let mut rules = rules
                .iter()
                .map(|rule| {
                    grammar.builder.rules[*rule]
                        .rule
                        .clone()
                        .map(term_class_map, nonterm_map)
                        .to_string()
                })
                .collect::<Vec<_>>();
            for r in rules.iter_mut().skip(1) {
                *r = format!("\n{}{}", " ".repeat(preline.len()), r);
            }

            writeln!(out, "{}{} }}{shift_first_tag}", preline, rules.join("")).unwrap();
        }
        writeln!(out, "}}").unwrap();
    }
    if !from_states.is_empty() {
        writeln!(out, "From States: {{").unwrap();
        for from_state in from_states {
            writeln!(out, "    {label} {from_state}").unwrap();
        }
        writeln!(out, "}}").unwrap();
    }
    if !similar_states.is_empty() {
        writeln!(out, "Similar States: {{").unwrap();
        for similar_state in similar_states {
            writeln!(out, "    {label} {similar_state}").unwrap();
        }
        writeln!(out, "}}").unwrap();
    }
    Ok(out)
}

/// Keep the verbatim generator listing and the navigable row together.
/// A predecessor is a possible edge, not a claim about a particular parse.
#[cfg(target_arch = "wasm32")]
pub(super) fn view(g: &Grammar, index: usize, analysis: bool) -> Result<Vec<u8>, String> {
    use rusty_lr_core::{Symbol, TerminalSymbol, parser::table::IntermediateShift};
    use serde::Serialize;
    use std::collections::BTreeMap;

    #[derive(Serialize)]
    struct Item {
        id: usize,
        lhs: String,
        source: Option<String>,
        rhs: Vec<String>,
        dot: usize,
        next: Option<String>,
    }

    #[derive(Serialize)]
    struct Edge {
        symbol: String,
        target: usize,
        fold: String,
    }

    #[derive(Serialize)]
    struct Reduction {
        id: usize,
        production: String,
    }

    #[derive(Serialize)]
    struct Cell {
        key: String,
        token: String,
        shift: Option<Edge>,
        shift_first: bool,
        reductions: Vec<Reduction>,
    }

    #[derive(Serialize)]
    struct View<'a> {
        raw: String,
        items: Vec<Item>,
        cells: Vec<Cell>,
        gotos: Vec<Edge>,
        chain: Option<Edge>,
        from: &'a [usize],
        similar: &'a [usize],
    }

    let final_row;
    let (label, details) = if analysis {
        ("Analysis state", g.analysis_state.as_deref())
    } else {
        final_row = StateDetails::inspect(&g.states, index);
        ("State", final_row.as_ref())
    };
    let details = details.ok_or_else(|| format!("{label} {index} does not exist."))?;
    let row = &details.state;
    let terminal = |t| g.class_pretty_name_list(t, 4);
    let name = |n| g.nonterm_pretty_name(n);
    let items = row
        .ruleset
        .iter()
        .map(|item| {
            let id = item.production_idx;
            let rule = &g.builder.rules[id].rule;
            let nt = &g.nonterminals[rule.lhs];
            let augmented = matches!(
                rule.rhs.first(),
                Some(Symbol::Terminal(TerminalSymbol::VirtualStart(_)))
            );
            let source = (!nt.is_auto_generated() && !augmented).then(|| nt.name.value().clone());
            Item {
                id,
                lhs: name(rule.lhs),
                source,
                dot: item.dot,
                rhs: rule
                    .rhs
                    .iter()
                    .map(|s| match *s {
                        Symbol::Terminal(t) => terminal(t),
                        Symbol::NonTerminal(n) => name(n),
                    })
                    .collect(),
                next: match rule.rhs.get(item.dot) {
                    Some(Symbol::Terminal(t)) => Some(t.to_string()),
                    _ => None,
                },
            }
        })
        .collect();
    let edge = |symbol, target: &IntermediateShift| Edge {
        symbol,
        target: target.state,
        fold: format_fold(g, target.fold),
    };
    // Group only by terminal class. Two abbreviated display names may
    // coincide. Keep the reduction order established by the generator.
    let cell = |term: TerminalSymbol<usize>| Cell {
        key: term.to_string(),
        token: terminal(term),
        shift: None,
        shift_first: row.shift_first_terms.binary_search(&term).is_ok(),
        reductions: Vec::new(),
    };
    let mut cells = BTreeMap::new();
    for &(t, ref target) in &row.shift_goto_map_term {
        cells.insert(
            t,
            Cell {
                shift: Some(edge(terminal(t), target)),
                ..cell(t)
            },
        );
    }
    for (t, ids) in &row.reduce_map {
        cells.entry(*t).or_insert_with(|| cell(*t)).reductions = ids
            .iter()
            .map(|&id| Reduction {
                id,
                production: g.builder.rules[id]
                    .rule
                    .clone()
                    .map(terminal, name)
                    .to_string(),
            })
            .collect();
    }
    let gotos = row
        .shift_goto_map_nonterm
        .iter()
        .map(|(n, target)| edge(name(*n), target))
        .collect();
    let chain = row.chain.as_ref().map(|chain| Edge {
        symbol: chain
            .steps
            .iter()
            .map(|(t, _)| terminal(*t))
            .collect::<Vec<_>>()
            .join(" → "),
        target: chain.target,
        fold: String::new(),
    });
    super::json(&View {
        raw: render(g, label, index, Some(details))?,
        items,
        cells: cells.into_values().collect(),
        gotos,
        chain,
        from: &details.from_states,
        similar: &details.similar_states,
    })
}
