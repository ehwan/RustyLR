use rusty_lr_parser::grammar::{Grammar, StateDetails};
use std::fmt::Write;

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
    let format_fold = |fold: rusty_lr_core::parser::table::FoldAction| match fold {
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
    };
    if !state.shift_goto_map_term.is_empty() {
        writeln!(out, "Shift/Goto on Terminals: {{").unwrap();
        for (term, target) in &state.shift_goto_map_term {
            let term = term_class_map(*term);
            let fold = format_fold(target.fold);
            writeln!(out, "    {term:>4} => {label} {}{fold}", target.state).unwrap();
        }
        writeln!(out, "}}").unwrap();
    }
    if !state.shift_goto_map_nonterm.is_empty() {
        writeln!(out, "Shift/Goto on Non-Terminals: {{").unwrap();
        for (nonterm, target) in &state.shift_goto_map_nonterm {
            let nonterm = nonterm_map(*nonterm);
            let fold = format_fold(target.fold);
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
