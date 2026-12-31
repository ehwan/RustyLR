use clap::{CommandFactory, Parser};
use rusty_lr_parser::grammar::{Grammar, StateDetails};

use std::path::Path;
use std::process::ExitCode;

mod arg;
mod conflicts;
mod locate;
mod lsp;
mod output;

fn main() -> ExitCode {
    let args = arg::Args::parse();

    let result = match args.command {
        Some(arg::Command::Lsp(options)) => lsp::run(options.grammar_sets)
            .map_err(|e| eprintln!("RustyLR language server error: {e}")),
        None => run(args.generate),
    };
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(()) => ExitCode::FAILURE,
    }
}

fn run(args: arg::GenerateArgs) -> Result<(), ()> {
    let args = arg::GenerateArgs {
        check: args.check || args.verify_certificate.is_some(),
        ..args
    };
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
    builder.require_verification(
        args.require_verification
            || args.emit_certificate.is_some()
            || args.verify_certificate.is_some(),
    );
    builder.track_ambiguity(args.track_ambiguity);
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
    if let Some(index) = args.analysis_state {
        builder.analysis_state(index);
    }
    builder.layout(args.layout.into());
    builder.dense_limit(args.dense_limit);

    // The builder reports its own diagnostics before returning an error.
    if args.analyze || args.save_conflicts.is_some() || args.check_conflicts.is_some() {
        let grammar = builder.analyze().map_err(drop)?;
        print_reports(&grammar, &args)?;
        if let Some(path) = &args.save_conflicts {
            return conflicts::save(&grammar, Path::new(input_file), path)
                .map_err(|e| eprintln!("Cannot save conflicts to {}: {e}", path.display()));
        }
        if let Some(path) = &args.check_conflicts {
            return conflicts::check(&grammar, path)
                .map_err(|e| eprintln!("Cannot check conflicts against {}: {e}", path.display()))?
                .then_some(())
                .ok_or(());
        }
        return Ok(());
    }

    let (out, certificate) = builder.build_with_certificate().map_err(drop)?;
    print_reports(&out.grammar, &args)?;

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
    let path = Path::new(&args.output_file);
    if let Some(file) = args
        .emit_certificate
        .as_ref()
        .or(args.verify_certificate.as_ref())
    {
        let certificate =
            certificate.ok_or_else(|| eprintln!("Missing verified generator certificate"))?;
        if args.verify_certificate.is_some() {
            // Byte equality binds the supplied witness to a fresh, checked translation.
            if !output::matches(file, certificate.as_bytes())
                .map_err(|e| eprintln!("Cannot check certificate {}: {e}", file.display()))?
            {
                eprintln!(
                    "Certificate differs from this translation: {}",
                    file.display()
                );
                return Err(());
            }
        } else {
            return output::write_pair(
                Path::new(input_file),
                path,
                output_string.as_bytes(),
                file,
                certificate.as_bytes(),
            )
            .map_err(|e| {
                eprintln!(
                    "Cannot write {} and {}: {e}",
                    path.display(),
                    file.display()
                )
            });
        }
    }
    if !args.check && args.locate.is_none() {
        return output::write(path, output_string.as_bytes())
            .map_err(|e| eprintln!("Error writing output file: {}: {e}", args.output_file));
    }
    let omit = match (args.check, args.locate) {
        (true, Some(_)) => "--check and --locate",
        (_, Some(_)) => "--locate",
        _ => "--check",
    };
    match output::matches(path, output_string.as_bytes()) {
        Ok(true) => {
            if let Some(at) = args.locate {
                let Some(origin) =
                    locate::lookup(&out, &output_string, &generated_code, args.no_format, at)
                else {
                    eprintln!(
                        "No exact grammar location for {}:{}:{}",
                        path.display(),
                        at.line,
                        at.column + 1
                    );
                    return Err(());
                };
                println!("{}:{}:{}", input_file, origin.line, origin.column + 1);
            }
            return Ok(());
        }
        Ok(false) => eprintln!(
            "Output file is out of date: {}. Regenerate it without {omit}.",
            path.display()
        ),
        Err(e) if e.kind() == std::io::ErrorKind::NotFound => eprintln!(
            "Output file is missing: {}. Generate it without {omit}.",
            path.display()
        ),
        Err(e) => eprintln!("Error reading output file: {}: {e}", path.display()),
    }
    Err(())
}

fn print_reports(grammar: &Grammar, args: &arg::GenerateArgs) -> Result<(), ()> {
    if args.explain_optimization {
        print!("{}", grammar.explain_optimization());
    }
    let runtime;
    let (label, index, details) = if let Some(index) = args.analysis_state {
        ("Analysis state", index, grammar.analysis_state.as_deref())
    } else if let Some(index) = args.state {
        runtime = StateDetails::inspect(&grammar.states, index);
        ("State", index, runtime.as_ref())
    } else {
        return Ok(());
    };
    let Some(StateDetails {
        state,
        from_states,
        similar_states,
    }) = details
    else {
        eprintln!("{label} {index} does not exist.");
        return Err(());
    };
    let term_class_map = |term| grammar.class_pretty_name_list(term, 4);
    let nonterm_map = |nonterm| grammar.nonterm_pretty_name(nonterm);

    println!("{label} {index}:");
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
        println!("    {steps} => {label} {}", chain.target);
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
            println!("    {term:>4} => {label} {}{fold}", target.state);
        }
        println!("}}");
    }
    if !state.shift_goto_map_nonterm.is_empty() {
        println!("Shift/Goto on Non-Terminals: {{");
        for (nonterm, target) in &state.shift_goto_map_nonterm {
            let nonterm = nonterm_map(*nonterm);
            let fold = format_fold(target.fold);
            println!("    {nonterm:>4} => {label} {}{fold}", target.state);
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
            println!("    {label} {from_state}");
        }
        println!("}}");
    }
    if !similar_states.is_empty() {
        println!("Similar States: {{");
        for similar_state in similar_states {
            println!("    {label} {similar_state}");
        }
        println!("}}");
    }
    Ok(())
}
