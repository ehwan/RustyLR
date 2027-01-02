//! Evidence about one successful read of a RustyLR grammar.
//! A generator certificate describes the later translation, so keep this
//! concrete input out of its stable, independently replayable bytes.

use crate::parser::lexer::{Lexed, Observe};
use crate::parser::parser_expanded::{GrammarContext, TerminalClasses};
use rusty_lr_core::parser::terminalclass::TerminalClass;
use serde_json::{Value, json};

// The verifier needs the winning *original* pattern. Using the emitted
// TerminalClass here would hide a classifier or quotient error.
macro_rules! patterns {
    ($($name:ident),+ $(,)?) => {
        enum Pattern { $($name,)+ Other }

        fn pattern(term: &Lexed) -> usize {
            match term {
                $(Lexed::$name { .. } => Pattern::$name as usize,)+
                Lexed::OtherPunct(_) | Lexed::BracketGroup(_) | Lexed::NoneGroup(_)
                | Lexed::LBrace | Lexed::RBrace => Pattern::Other as usize,
            }
        }

        #[test]
        fn lexer_patterns_follow_the_grammar() {
            let declared = include_str!("../parser/parser.rustylr").lines()
                .filter(|line| line.starts_with("%token "))
                .map(|line| line.split_once("Lexed::").unwrap().1.split(['(', ';']).next().unwrap())
                .collect::<Vec<_>>();
            assert_eq!(declared, [$(stringify!($name),)+]);
        }
    };
}

patterns! {
    Ident, Colon, Semicolon, Pipe, Percent, Equal, Plus, Star, Question, Caret, Minus,
    Exclamation, Dot, Dollar, Comma, IntLiteral, ByteLiteral, ByteStrLiteral, CharLiteral,
    StrLiteral, OtherLiteral, ParenGroup, BraceGroup, Bounds, LParen, RParen, LBracket,
    RBracket, Left, Right, Token, Merge, Start, TokenType, ErrorType, ModulePrefix,
    Lalr, Prec, Precedence, Optimize, DPrec, Location, Allow, Deny,
}

struct Row {
    token: usize,
    column: usize,
    candidate: Option<usize>,
    state: (usize, u16),
    probe: Option<(usize, bool)>,
}

/// The lexer decisions and parser state for one grammar input.
#[derive(Default)]
pub(super) struct GrammarInput {
    initial: (usize, u16),
    rows: Vec<Row>,
    candidate: Option<usize>,
    pending: Option<(usize, bool)>,
    pub(super) recovered: bool,
}

impl Observe for GrammarInput {
    fn initial(&mut self, context: &GrammarContext) {
        self.initial = context.verification_position().unwrap();
    }

    fn candidate(&mut self, term: &Lexed) {
        // Observe the original lexical form before asking the parser.
        // Even a bypassed query must leave its candidate in the report.
        self.recovered |= self.candidate.replace(pattern(term)).is_some();
    }

    fn probe(&mut self, term: &Lexed, answer: bool) {
        // Each decision commits either the probed token or its fallback.
        self.recovered |= self.pending.replace((pattern(term), answer)).is_some();
    }

    fn token(&mut self, term: &Lexed) {
        self.rows.push(Row {
            token: pattern(term),
            column: TerminalClasses::from_term(term).to_usize(),
            state: (0, 0),
            candidate: self.candidate.take(),
            probe: self.pending.take(),
        });
    }

    fn shifted(&mut self, context: &GrammarContext) {
        let row = self.rows.last_mut().unwrap();
        if let Some(state) = context.verification_position() {
            row.state = state;
        } else {
            self.recovered = true;
        }
        #[cfg(all(test, feature = "bootstrap-verification"))]
        rusty_lr_core::parser::nondeterministic::dfs::verification::shifted();
    }
}

impl GrammarInput {
    pub(super) fn report(&self) -> Value {
        let rows = self
            .rows
            .iter()
            .map(|r| {
                json!({
                    "token": r.token, "column": r.column, "state": r.state,
                    "candidate": r.candidate, "probe": r.probe,
                })
            })
            .collect::<Vec<_>>();
        json!({
            "version": 1, "model": include_str!("../parser/frontend.id").trim(),
            "initial": self.initial, "rows": rows,
            "recovered": self.recovered || self.pending.is_some() || self.candidate.is_some(),
        })
    }
}

// Run on each newly compiled parser. Nothing from this module is linked
// into an ordinary build of the runtime or the generator.
#[cfg(all(test, feature = "bootstrap-verification"))]
mod bootstrap {
    use super::*;
    use crate::parser::{lexer, location::SpanManager};
    use rusty_lr_core::parser::nondeterministic::dfs::verification;

    fn execution(body: &str, start: &str) -> Value {
        let mut evidence = GrammarInput::default();
        let (parsed, moves) = verification::record_moves(|| {
            let mut ctx = GrammarContext::try_new().unwrap();
            ctx.begin_strict_witness().unwrap();
            verification::shifted(); // Virtual start.
            evidence.initial(&ctx);
            let mut spans = SpanManager::new();
            lexer::feed_recursive(&mut evidence, body.parse().unwrap(), &mut ctx, &mut spans)
                .unwrap();
            let answer = ctx.accept_with_witness().unwrap();
            verification::shifted(); // EOF.
            answer
        });
        assert!(parsed.value.error_recovered.is_empty());
        assert_eq!(parsed.value.start_rule_name[0].value, start);
        assert!(!parsed.value.rules.is_empty());
        assert!(
            parsed.witness.slots.is_empty(),
            "the grammar parser must be deterministic"
        );
        assert_eq!(
            moves.iter().filter(|&&x| x == 0).count(),
            evidence.rows.len() + 2
        );
        assert!(moves.iter().any(|&x| x > 0));
        json!({
            "report": evidence.report(),
            "witness": {"version": 1, "start": parsed.witness.start, "slots": parsed.witness.slots.as_slice()},
            "moves": moves,
        })
    }

    // Stage a new grammar parser even when the running parser uses old
    // token IDs. This test-only entry point requires the full generator
    // proof, but cannot check live input against the new model yet.
    #[test]
    #[ignore = "only for verification/refresh_frontend.py"]
    fn stage_parser() {
        use crate::grammar::Grammar;
        let path = std::path::PathBuf::from(std::env::var_os("RUSTYLR_BOOTSTRAP_STAGE").unwrap());
        let (header, body) = include_str!("../parser/parser.rustylr")
            .split_once("%%")
            .unwrap();
        let args = Grammar::parse_args(body.parse().unwrap()).unwrap();
        assert!(args.error_recovered.is_empty());
        Grammar::arg_check_error(&args).unwrap();
        let mut grammar = Grammar::from_grammar_args(args).unwrap();
        grammar.prepare_verification(true).unwrap();
        grammar.optimize(25);
        grammar.builder = grammar.create_builder().unwrap();
        grammar.build_grammar();
        assert!(grammar.render_conflict_errors().is_empty());
        let expanded = grammar.emit_compiletime();
        let proof = grammar.verify_emission().unwrap().unwrap();
        std::fs::write(path.join("self.json"), proof).unwrap();
        std::fs::write(path.join("stage.rs"), format!("{header}\n{expanded}\n")).unwrap();
    }

    #[test]
    #[ignore = "requires a matching bootstrap certificate and output path"]
    fn record_rebuilt_parser() {
        lexer_patterns_follow_the_grammar();
        let body = include_str!("../parser/parser.rustylr")
            .split_once("%%")
            .unwrap()
            .1;
        let runs = [
            execution(body, "Grammar"),
            execution("%tokentype char; %start E; E: E '+' E | 'x';", "E"),
            execution(
                "%tokentype char; %start start; start: ('a' | 'b'){1,3}? ['x'-'z']!;",
                "start",
            ),
            execution(
                "%tokentype char; %start A; %merge A { left }; A(u8): 'a' { 1 + 1 } | { 0 };",
                "A",
            ),
            // The grammar parser accepts Rust pattern tokens independently
            // of the later type checker. Exercise the remaining variants.
            execution(
                r#"
                %tokentype Token;
                %start S;
                %lalr;
                %optimize speed;
                %error ();
                %right dot;
                %token dot Token::Dot;
                %token byte b'x';
                %token bytes b"yz";
                %token text "a";
                %token float 1.5;
                S: . %dprec 2 | byte | bytes | text | float;
            "#,
                "S",
            ),
        ];
        let path = std::env::var_os("RUSTYLR_BOOTSTRAP_REPORTS").unwrap();
        std::fs::write(path, serde_json::to_vec(&runs).unwrap()).unwrap();
    }
}
