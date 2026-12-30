//! One fresh process per sample. The Python driver builds this helper outside
//! the benchmark crate so it cannot affect the layout of the timed parsers.
use rusty_lr_buildscript::Builder;
use std::{env, fs, time::Instant};

fn main() -> Result<(), Box<dyn std::error::Error>> {
    let mut args = env::args().skip(1);
    let input = args.next().unwrap();
    let level = args.next().unwrap().parse()?;
    let mut builder = Builder::new();
    builder
        .file(&input)
        .optimization(level)
        .note_conflicts(false)
        .note_conflicts_resolving(false)
        .note_optimization(false)
        .note_backtrace(false)
        .stderr(true);

    let start = Instant::now();
    let grammar = builder.analyze()?;
    let analysis = start.elapsed();

    let start = Instant::now();
    let source = grammar.emit_compiletime().to_string();
    let emission = start.elapsed();

    fs::write("generated.rs", source)?;
    println!(
        "{} {} {:?} {} {}",
        grammar.states.len(),
        grammar.builder.rules.len(),
        grammar.resolved_layout,
        analysis.as_nanos(),
        emission.as_nanos()
    );
    Ok(())
}
