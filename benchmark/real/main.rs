#[allow(dead_code, unused_imports, non_camel_case_types, unused_variables, unused_mut)]
#[rustfmt::skip]
#[path = "sources/c/src/ast/mod.rs"]
mod ast;
#[allow(dead_code, unused_imports, non_camel_case_types, unused_variables, unused_mut)]
#[rustfmt::skip]
#[path = "sources/c/src/preprocess/mod.rs"]
mod preprocess;
#[rustfmt::skip]
#[path = "sources/c/src/token/mod.rs"]
#[allow(dead_code)]
mod token;
#[rustfmt::skip]
#[path = "sources/lua/parser/src/lib.rs"]
#[allow(unexpected_cfgs)]
mod lua;
pub use lua::*;

use rusty_lr_parser::grammar::Grammar;
use std::fmt::Debug;
use std::{hint::black_box, path::Path, time::Instant};

fn c_tokens(source: &str) -> Vec<token::Token> {
    let pp = preprocess::parser::PreprocessorParser::new();
    pp.preprocess(&pp.parse_lines(&pp.tokenize(source)))
        .into_iter()
        .flatten()
        .collect()
}

fn lua_tokens(source: &str) -> Vec<Token> {
    Tokenizer::new(source).collect::<Result<_, _>>().unwrap()
}

// Upstream ASTs implement Debug but lack structural equality. Keep one
// FNV-1a digest per tree so a reordered or repeated result is visible.
fn digest(ast: &impl Debug) -> u64 {
    format!("{ast:?}")
        .bytes()
        .fold(0xcbf29ce484222325, |hash, b| {
            (hash ^ u64::from(b)).wrapping_mul(0x100000001b3)
        })
}

const DECL: &str = "typedef int T; int f() { T * x; }";
const CALL: &str = "a:b(1, 2)";

mod payload {
    include!(concat!(env!("OUT_DIR"), "/payload.rs"));
}

fn median_ns<I, O>(prepare: impl Fn() -> I, run: impl Fn(I) -> O) -> f64 {
    for _ in 0..5 {
        drop(black_box(run(black_box(prepare()))));
    }
    let mut samples = [0; 30];
    for sample in &mut samples {
        let input = black_box(prepare());
        let start = Instant::now();
        drop(black_box(run(input)));
        *sample = start.elapsed().as_nanos();
    }
    samples.sort_unstable();
    (samples[14] + samples[15]) as f64 / 2.0
}

struct Case<'a> {
    name: &'a str,
    tokens: usize,
    expected: Vec<u64>,
}

// The generated context methods have different concrete types. Keep identical
// verification and timing boundaries for all three without dynamic dispatch.
macro_rules! ast_bench {
    ($case:expr, $parser:ident, $context:ident, $input:expr, $data:expr, $time:expr) => {{
        let case = $case;
        let tokens = $input;
        let data = $data;
        assert_eq!(tokens.len(), case.tokens, "{}", case.name);
        let prepare = || ($parser::$context::new(data.clone()), tokens.clone());
        let (mut ctx, input) = prepare();
        let (first, returned) = ctx.parse(input).unwrap();
        assert_eq!(returned, data);
        assert_eq!(digest(&first), case.expected[0], "{} first", case.name);
        let (mut ctx, input) = prepare();
        let ordered: Vec<_> = ctx
            .parse_all(input)
            .unwrap()
            .map(|result| {
                let (ast, returned) = result.unwrap();
                assert_eq!(returned, data);
                digest(&ast)
            })
            .collect();
        assert_eq!(ordered, case.expected, "{} enumeration", case.name);

        // At an exact limit, take skips the final probe for exhaustion.
        #[cfg(any(test, feature = "prefixes"))]
        let prefixes = [(1, "take_1"), (2, "take_2"), (4, "take_4")]
            .into_iter()
            .filter(|&(limit, _)| limit <= case.expected.len());
        #[cfg(any(test, feature = "prefixes"))]
        for (limit, mode) in prefixes.clone() {
            let (mut ctx, input) = prepare();
            let mut prefix = ctx.parse_all(input).unwrap().take(limit);
            for &expected in &case.expected[..limit] {
                let (ast, returned) = prefix.next().unwrap().unwrap();
                assert_eq!(returned, data);
                assert_eq!(digest(&ast), expected, "{} {mode}", case.name);
            }
        }

        // Sample the active stack only between feeds on a separate parse.
        let (mut ctx, input) = prepare();
        let mut peak = ctx.state_stack().count();
        for token in input {
            ctx.feed(token).unwrap();
            peak = peak.max(ctx.state_stack().count());
        }
        assert_eq!(digest(&ctx.accept().unwrap().0), case.expected[0]);

        if $time {
            let first = median_ns(prepare, |(mut ctx, input)| ctx.parse(input).unwrap());
            let all = median_ns(prepare, |(mut ctx, input)| {
                for result in ctx.parse_all(input).unwrap() {
                    drop(black_box(result.unwrap()));
                }
            });
            let (states, rr, shared) = $parser::TABLE;
            let rows = [("parse", first), ("parse_all", all)];
            #[cfg(feature = "prefixes")]
            let rows = rows.into_iter().chain(prefixes.map(|(limit, mode)| {
                let ns = median_ns(prepare, |(mut ctx, input)| {
                    for result in ctx.parse_all(input).unwrap().take(limit) {
                        drop(black_box(result.unwrap()));
                    }
                });
                (mode, ns)
            }));
            for (mode, ns) in rows {
                println!(
                    "{}\t{mode}\t{}\t{}\t{states}\t{rr}\t{shared}\t{peak}\t{ns:.1}",
                    case.name,
                    tokens.len(),
                    ordered.len()
                );
            }
        }
    }};
}

fn source(path: String) -> String {
    std::fs::read_to_string(
        Path::new(env!("CARGO_MANIFEST_DIR"))
            .join("sources")
            .join(path),
    )
    .unwrap()
}

fn corpus(time: bool) {
    use ast::parser_lr_expanded as c;
    use lua::parser_expanded as lua_parser;
    let mut counts = [0, 0];
    for line in include_str!("cases.tsv").lines().skip(1) {
        let mut fields = line.split('\t');
        let name = fields.next().unwrap();
        let tokens = fields.next().unwrap().parse().unwrap();
        let expected = fields
            .next()
            .unwrap()
            .split_whitespace()
            .map(|s| u64::from_str_radix(s, 16).unwrap())
            .collect();
        let case = Case {
            name,
            tokens,
            expected,
        };
        match name.split_once('/').unwrap() {
            ("c", stem) => {
                counts[0] += 1;
                let text = if stem == "decl" {
                    DECL.to_owned()
                } else {
                    source(format!("c/samples/{stem}.c"))
                };
                ast_bench!(&case, c, translation_unitContext, c_tokens(&text), (), time);
            }
            ("lua", stem) => {
                counts[1] += 1;
                let text = if stem == "repl" {
                    CALL.to_owned()
                } else {
                    source(format!("lua/{stem}.lua"))
                };
                ast_bench!(
                    &case,
                    lua_parser,
                    ChunkOrExpressionsContext,
                    lua_tokens(&text),
                    (),
                    time
                );
                if stem == "repl" {
                    assert_eq!(payload::TABLE, lua_parser::TABLE);
                    for (name, size) in [("userdata/empty", 0), ("userdata/64KiB", 65536)] {
                        let variant = Case {
                            name,
                            tokens,
                            expected: case.expected.clone(),
                        };
                        ast_bench!(
                            &variant,
                            payload,
                            ChunkOrExpressionsContext,
                            lua_tokens(&text),
                            vec![42u8; size],
                            time
                        );
                    }
                }
            }
            _ => panic!("unknown case {name}"),
        }
    }
    assert_eq!(counts, [17, 4]);
}

fn editor(time: bool) {
    let invalid = lua_tokens("a:b(1,)");
    let mut ctx = Context::new(());
    ctx.feed_many(lua_tokens("a:b(1,")).unwrap();
    let complete = lua_tokens(CALL);
    let valid = &complete[6];
    assert!(ctx.can_feed(valid));
    assert!(!ctx.can_feed(&invalid[6]));
    assert!(!ctx.can_accept());
    let expected: Vec<_> = ctx.expected_token_str().0.collect();
    assert!(expected.contains(&"numeric_literal"));
    assert!(!expected.contains(&"rparen"));
    let rusty_lr::parser::Failure::Syntax(error) =
        Context::new(()).parse(invalid.clone()).unwrap_err()
    else {
        panic!("expected a syntax error");
    };
    assert_eq!(error.input_index, 6);
    let rusty_lr::TerminalSymbol::Terminal(token) = &error.term else {
        panic!("diagnostic should point to the closing parenthesis");
    };
    assert!(matches!(token.token_type, lua_tokenizer::TokenType::RParen));
    assert_eq!(token.span(), Span::new(6, 7));
    assert_eq!(
        error.expected_token_str().unwrap().collect::<Vec<_>>(),
        expected
    );
    if time {
        let error_ns = median_ns(
            || (Context::new(()), invalid.clone()),
            |(mut ctx, input)| ctx.parse(input),
        );
        let can_ns = median_ns(|| (&ctx, valid), |(ctx, token)| ctx.can_feed(token));
        let expected_ns = median_ns(|| &ctx, |ctx| ctx.expected_token());
        let (states, rr, shared) = lua::parser_expanded::TABLE;
        for (mode, len, ns) in [
            ("syntax_error", invalid.len(), error_ns),
            ("can_feed", 6, can_ns),
            ("expected_token", 6, expected_ns),
        ] {
            println!("lua/editor\t{mode}\t{len}\t-\t{states}\t{rr}\t{shared}\t-\t{ns:.1}");
        }
    }
    // Queries must leave a consumable prefix.
    assert_eq!(
        digest(&ctx.parse(complete[6..].to_vec()).unwrap().0),
        digest(&Context::new(()).parse(complete).unwrap().0)
    );
}

fn self_host(time: bool) {
    let source = include_str!("../../rusty_lr_parser/src/parser/parser.rustylr")
        .split_once("%%")
        .unwrap()
        .1;
    let input: proc_macro2::TokenStream = source.parse().unwrap();
    let args = Grammar::parse_args(input.clone())
        .ok()
        .expect("parse RustyLR's grammar");
    assert!(args.error_recovered.is_empty());
    assert_eq!(args.start_rule_name[0].value, "Grammar");
    // This input tracks the checkout, so its symbol counts can grow.
    assert!(args.terminals.iter().any(|(name, _)| name.value == "ident"));
    for name in ["Grammar", "GrammarLine", "Pattern"] {
        assert!(
            args.rules
                .iter()
                .any(|rule| rule.name.value == name && !rule.rule_lines.is_empty()),
            "missing production for {name}"
        );
    }
    if time {
        let ns = median_ns(|| input.clone(), Grammar::parse_args);
        println!("rustylr/self\tparse_args\t-\t-\t-\t-\t-\t-\t{ns:.1}");
    }
}

fn main() {
    assert!(!cfg!(debug_assertions), "run with --release");
    println!(
        "case\tmode\ttokens\ttotal_results\tstates\trr_cells\tshared_cells\tpeak_stk\tmedian_ns"
    );
    corpus(true);
    editor(true);
    self_host(true);
}

#[test]
fn ordered_asts() {
    corpus(false);
}

#[test]
fn editor_queries_and_diagnostics() {
    editor(false);
}

#[test]
fn parse_own_grammar() {
    self_host(false);
}

#[test]
fn typedef_and_product_order() {
    use ast::Statement::{Compound, Declaration, Expression, FunctionDefinition};
    let mut ctx = ast::parser_lr_expanded::translation_unitContext::new(());
    let paths: Vec<_> = ctx
        .parse_all(c_tokens(DECL))
        .unwrap()
        .map(|result| {
            let unit = result.unwrap().0;
            let [Declaration(ty), FunctionDefinition(f)] = unit.statements.as_slice() else {
                panic!("expected a typedef and a function");
            };
            let Compound(body) = &*f.body else {
                panic!("expected a block")
            };
            let kind = match body.statements.as_slice() {
                [Expression(expr)] => {
                    let ast::Expression::Binary(op) = &expr.expression else {
                        panic!("expected multiplication");
                    };
                    assert!(matches!(op.op, ast::ExprBinaryOperator::Mul));
                    "product"
                }
                [Declaration(decl)] => {
                    let init = &decl.inits.as_ref().unwrap()[0];
                    assert!(matches!(&*init.declarator, ast::Declarator::Pointer(_)));
                    "pointer"
                }
                _ => panic!("unexpected interpretation of T * x"),
            };
            (ty.inits.is_some(), kind)
        })
        .collect();
    assert_eq!(
        paths,
        [
            (false, "product"),
            (false, "pointer"),
            (true, "product"),
            (true, "pointer")
        ]
    );
}

#[test]
fn repl_call_is_a_chunk_then_an_expression() {
    let results: Vec<_> = Context::new(())
        .parse_all(lua_tokens(CALL))
        .unwrap()
        .map(|result| result.unwrap().0)
        .collect();
    let [
        ChunkOrExpressions::Chunk(block),
        ChunkOrExpressions::Expressions(values),
    ] = results.as_slice()
    else {
        panic!("unexpected REPL order");
    };
    let [Statement::FunctionCall(stmt)] = block.statements.as_slice() else {
        panic!("expected a call statement");
    };
    let [Expression::FunctionCall(expr)] = values.as_slice() else {
        panic!("expected a call expression");
    };
    for call in [stmt, expr] {
        assert_eq!(call.method.as_ref().unwrap().as_str(), "b");
        assert_eq!(call.args.args.len(), 2);
        assert_eq!(call.span(), Span::new(0, CALL.len()));
    }
}
