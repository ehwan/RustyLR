use clap::{CommandFactory, Parser};

use std::path::Path;
use std::process::ExitCode;

mod arg;
mod lsp;
mod output;

fn main() -> ExitCode {
    let args = arg::Args::parse();

    if let Some(command) = args.command {
        match command {
            arg::Command::Lsp(_) => {
                if let Err(e) = lsp::run() {
                    eprintln!("RustyLR language server error: {e}");
                }
            }
        }
        return ExitCode::SUCCESS;
    }

    match run(args.generate) {
        Ok(()) => ExitCode::SUCCESS,
        Err(()) => ExitCode::FAILURE,
    }
}

fn run(args: arg::GenerateArgs) -> Result<(), ()> {
    let input_file = match args.input_file.as_deref() {
        Some(input_file) => input_file,
        None => {
            let _ = arg::Args::command().print_help();
            eprintln!();
            return Ok(());
        }
    };

    let mut builder = rusty_lr_buildscript::Builder::new();
    builder.is_executable = true;
    builder.file(input_file);
    if args.no_conflict {
        builder.note_conflicts(false);
    }
    if args.no_conflict_resolve {
        builder.note_conflicts_resolving(false);
    }
    if let Some(level) = args.optimize {
        builder.optimization(level);
    }
    if args.no_optimization {
        builder.note_optimization(false);
    }
    if args.no_backtrace {
        builder.note_backtrace(false);
    }
    builder.layout(args.layout.into());
    builder.dense_limit(args.dense_limit);

    // The builder reports its own diagnostics before returning an error.
    if args.analyze {
        let grammar = builder.analyze().map_err(drop)?;
        return print_state(&grammar, args.state);
    }

    let out = builder.build_impl().map_err(drop)?;
    print_state(&out.grammar, args.state)?;

    // format the generated code
    let user_code = if args.no_format {
        out.user_stream.to_string()
    } else {
        match syn::parse2(out.user_stream.clone()) {
            Ok(file) => prettyplease::unparse(&file),
            Err(e) => {
                eprintln!("Error parsing user code: {}", e);
                out.user_stream.to_string()
            }
        }
    };
    let generated_code = if args.no_format {
        out.generated_stream.to_string()
    } else {
        match syn::parse2(out.generated_stream.clone()) {
            Ok(file) => prettyplease::unparse(&file),
            Err(e) => {
                eprintln!("Error parsing generated code: {}", e);
                out.generated_stream.to_string()
            }
        }
    };

    let output_string = format!(
        r#"
// {:=^80}
{}
// {:=^80}
/*
{}
*/
// {:=^80}
{}
// {:=^80}
        "#,
        "User Codes Begin",
        user_code,
        "User Codes End",
        out.debug_comments,
        "Generated Codes Begin",
        generated_code,
        "Generated Codes End"
    );
    output::write(Path::new(&args.output_file), output_string.as_bytes())
        .map_err(|e| eprintln!("Error writing output file: {}: {e}", args.output_file))
}

fn print_state(
    grammar: &rusty_lr_parser::grammar::Grammar,
    state: Option<usize>,
) -> Result<(), ()> {
    if let Some(state_idx) = state {
        let term_class_map = |term| grammar.class_pretty_name_list(term, 4);
        let nonterm_map = |nonterm| grammar.nonterm_pretty_name(nonterm);

        if let Some(state) = grammar.states.get(state_idx) {
            let mut from_states = Vec::new();
            for (i, s) in grammar.states.iter().enumerate() {
                if s.shift_goto_map_term
                    .iter()
                    .any(|(_, t)| t.state == state_idx)
                    || s.shift_goto_map_nonterm
                        .iter()
                        .any(|(_, t)| t.state == state_idx)
                    || s.chain.as_ref().is_some_and(|c| c.target == state_idx)
                {
                    from_states.push(i);
                }
            }

            let mut similar_states = Vec::new();
            for (i, s) in grammar.states.iter().enumerate() {
                if state.ruleset == s.ruleset && i != state_idx {
                    similar_states.push(i);
                }
            }

            println!("State {state_idx}:");
            println!("Production Rules: {{");
            for rule in &state.ruleset {
                let rule = grammar.builder.rules[rule.production_idx]
                    .rule
                    .clone()
                    .map(&term_class_map, &nonterm_map)
                    .into_shifted(rule.dot);
                println!("    {}", rule);
            }
            println!("}}");
            if let Some(chain) = &state.chain {
                let steps = chain
                    .steps
                    .iter()
                    .map(|(term, _)| term_class_map(*term))
                    .collect::<Vec<_>>()
                    .join(" -> ");
                println!("Linear Shift Chain: {{");
                println!("    {steps} => State {}", chain.target);
                println!("}}");
            }
            let format_fold = |fold: rusty_lr_core::parser::table::FoldAction| match fold {
                rusty_lr_core::parser::table::FoldAction::None => String::new(),
                rusty_lr_core::parser::table::FoldAction::Init { rule } => {
                    let rule_str = grammar.builder.rules[rule as usize]
                        .rule
                        .clone()
                        .map(&term_class_map, &nonterm_map)
                        .to_string();
                    format!(" [fold: Init({rule_str})]")
                }
                rusty_lr_core::parser::table::FoldAction::InitEmpty { rule } => {
                    let rule_str = grammar.builder.rules[rule as usize]
                        .rule
                        .clone()
                        .map(&term_class_map, &nonterm_map)
                        .to_string();
                    format!(" [fold: InitEmpty({rule_str})]")
                }
                rusty_lr_core::parser::table::FoldAction::AppendLoop { rule, pop_extra } => {
                    let rule_str = grammar.builder.rules[rule as usize]
                        .rule
                        .clone()
                        .map(&term_class_map, &nonterm_map)
                        .to_string();
                    format!(" [fold: AppendLoop({rule_str}, pop_extra={pop_extra})]")
                }
                rusty_lr_core::parser::table::FoldAction::AppendEmptyLoop { rule, pop_extra } => {
                    let rule_str = grammar.builder.rules[rule as usize]
                        .rule
                        .clone()
                        .map(&term_class_map, &nonterm_map)
                        .to_string();
                    format!(" [fold: AppendEmptyLoop({rule_str}, pop_extra={pop_extra})]")
                }
            };
            if !state.shift_goto_map_term.is_empty() {
                println!("Shift/Goto on Terminals: {{");
                for (term, target) in &state.shift_goto_map_term {
                    let term = term_class_map(*term);
                    let fold = format_fold(target.fold);
                    println!("    {term:>4} => State {}{fold}", target.state);
                }
                println!("}}");
            }
            if !state.shift_goto_map_nonterm.is_empty() {
                println!("Shift/Goto on Non-Terminals: {{");
                for (nonterm, target) in &state.shift_goto_map_nonterm {
                    let nonterm = nonterm_map(*nonterm);
                    let fold = format_fold(target.fold);
                    println!("    {nonterm:>4} => State {}{fold}", target.state);
                }
                println!("}}");
            }
            if !state.reduce_map.is_empty() {
                println!("Reduce on Terminals: {{");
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
                                .map(&term_class_map, &nonterm_map)
                                .to_string()
                        })
                        .collect::<Vec<_>>();
                    for r in rules.iter_mut().skip(1) {
                        *r = format!("\n{}{}", " ".repeat(preline.len()), r);
                    }

                    println!("{}{} }}{shift_first_tag}", preline, rules.join(""));
                }
                println!("}}");
            }
            if !from_states.is_empty() {
                println!("From States: {{");
                for from_state in from_states {
                    println!("    State {}", from_state);
                }
                println!("}}");
            }
            if !similar_states.is_empty() {
                println!("Similar States: {{");
                for similar_state in similar_states {
                    println!("    State {}", similar_state);
                }
                println!("}}");
            }
        } else {
            eprintln!("State {state_idx} does not exist.");
            return Err(());
        }
    }
    Ok(())
}
