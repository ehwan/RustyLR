use clap::{CommandFactory, Parser};
use rusty_lr_parser::grammar::{Grammar, StateDetails};

use std::path::Path;
use std::process::ExitCode;

mod arg;
mod browser;
mod conflicts;
mod console;
mod locate;
mod lsp;
mod output;
mod playground;
mod verify;

fn main() -> ExitCode {
    let args = arg::Args::parse();

    let links = args.playground_links.enabled();
    let result = match args.command {
        Some(arg::Command::Verify(options)) => {
            return verify::run(options).unwrap_or_else(|e| {
                eprintln!("RustyLR verification: {e}");
                ExitCode::FAILURE
            });
        }
        Some(arg::Command::Playground(options)) => {
            console::run(*options, links).map_err(|e| eprintln!("Playground: {e}"))
        }
        Some(arg::Command::Lsp(options)) => lsp::run(options.grammar_sets)
            .map_err(|e| eprintln!("RustyLR language server error: {e}")),
        None => run(args.generate, links),
    };
    match result {
        Ok(()) => ExitCode::SUCCESS,
        Err(()) => ExitCode::FAILURE,
    }
}

fn run(args: arg::GenerateArgs, links: bool) -> Result<(), ()> {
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
    builder.require_unique(args.require_unique);
    builder.require_path_equivalence(args.require_path_equivalence);
    if let Some(contract) = &args.require_action_contract {
        builder.require_action_contract(contract);
    }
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
    builder.compact_lookahead(args.compact_lookahead);
    if let Some(index) = args.analysis_state {
        builder.analysis_state(index);
    }
    builder.layout(args.layout.into());
    builder.dense_limit(args.dense_limit);

    let mut summaries = Vec::new();
    let mut enrich = |grammar: &Grammar, source: &str| {
        browser::generation(&args, input_file, grammar, source, &mut summaries)
    };
    let notes: Option<&mut rusty_lr_buildscript::DiagnosticNotes<'_>> = if links
        && !args.check
        && args.locate.is_none()
        && args.save_conflicts.is_none()
        && args.check_conflicts.is_none()
    {
        Some(&mut enrich)
    } else {
        None
    };

    // The builder reports its own diagnostics before returning an error.
    if args.analyze || args.save_conflicts.is_some() || args.check_conflicts.is_some() {
        let grammar = builder.analyze_with_notes(notes).map_err(drop)?;
        print_reports(&grammar, &args)?;
        for link in summaries {
            println!("{link}");
        }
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

    let (out, certificate) = builder
        .build_with_certificate_and_notes(notes)
        .map_err(drop)?;
    print_reports(&out.grammar, &args)?;
    for link in summaries {
        println!("{link}");
    }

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
    if let Some(contract) = &args.require_action_contract
        && !args.check
        && args.locate.is_none()
    {
        for output in std::iter::once(path).chain(args.emit_certificate.as_deref()) {
            if output
                .try_exists()
                .map_err(|e| eprintln!("{}: {e}", output.display()))?
                && same_file::is_same_file(output, contract).map_err(|e| {
                    eprintln!(
                        "Cannot compare {} with {}: {e}",
                        output.display(),
                        contract.display()
                    )
                })?
            {
                eprintln!("Use separate files for the action contract and generated output");
                return Err(());
            }
        }
    }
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
    let text =
        playground::state::render(grammar, label, index, details).map_err(|e| eprintln!("{e}"))?;
    print!("{text}");
    Ok(())
}
