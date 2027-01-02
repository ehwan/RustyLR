//! Hide one explicit result type at a time. Read the same local Git objects
//! for both generators, including tests changed by the implementation.
use proc_macro2::TokenStream;
use rusty_lr_parser::{Optimization, grammar::Grammar};
use std::process::Command;
use syn::visit::Visit;

#[derive(Default)]
struct Sample {
    grammars: usize,
    attempted: usize,
    inferred: usize,
}

impl Sample {
    fn inspect(&mut self, tokens: TokenStream) {
        let mut args = Grammar::parse_args(tokens).unwrap();
        assert!(args.error_recovered.is_empty());
        args.optimization = Optimization::Balanced;
        let original = Grammar::from_grammar_args(args.clone()).unwrap();
        self.grammars += 1;
        for (index, nt) in args.rules.iter().enumerate() {
            let Some(ty) = &nt.typename else { continue };
            let name = nt.name.value();
            if ty.to_string() == "_"
                || !nt.rule_lines.iter().any(|p| p.reduce_action.is_some())
                || original.nonterminal_type(name).unwrap().0.is_none()
            {
                continue;
            }
            self.attempted += 1;
            let mut trial = args.clone();
            trial.rules[index].typename = Some("_".parse().unwrap());
            if let Ok(g) = Grammar::from_grammar_args(trial)
                && g.nonterminal_type(name).unwrap().0.is_some()
            {
                self.inferred += 1;
            }
        }
    }
}

impl Visit<'_> for Sample {
    fn visit_macro(&mut self, mac: &syn::Macro) {
        if mac.path.segments.last().is_some_and(|s| s.ident == "lr1") {
            self.inspect(mac.tokens.clone());
        }
    }
}

fn git(args: &[&str]) -> String {
    let output = Command::new("git").args(args).output().unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
    String::from_utf8(output.stdout).unwrap()
}

fn main() {
    let revision = std::env::args().nth(1).unwrap_or_else(|| "5bee5d0b".into());
    let mut files = Sample::default();
    let mut examples = Sample::default();
    let mut tests = Sample::default();
    let paths = git(&["ls-tree", "-r", "--full-tree", "--name-only", &revision]);
    for path in paths.lines() {
        let source = || git(&["show", &format!("{revision}:{path}")]);
        if path.ends_with(".rustylr") {
            let input = source();
            let (_, grammar) = input.split_once("%%").unwrap();
            files.inspect(grammar.parse().unwrap());
        } else if path.ends_with(".rs") {
            let target = if path.starts_with("rusty_lr/tests/") {
                &mut tests
            } else if ["rusty_lr/examples/", "example/", "benchmark/examples/"]
                .iter()
                .any(|p| path.starts_with(p))
            {
                &mut examples
            } else {
                continue;
            };
            target.visit_file(&syn::parse_file(&source()).unwrap());
        }
    }
    println!("sample,grammars,attempted,inferred");
    for (label, sample) in [("files", files), ("examples", examples), ("tests", tests)] {
        println!(
            "{label},{},{},{}",
            sample.grammars, sample.attempted, sample.inferred
        );
    }
}
