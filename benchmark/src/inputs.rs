//! Deterministic benchmark input generators for the benchmark grammars.

use crate::tokens::{
    AstToken, CAmbigToken, ChainToken, DslToken, ErrToken, GlrToken, LangToken, RepToken,
};

/// Named input payload for byte-oriented (`u8`) grammars.
pub struct ByteInput {
    pub name: &'static str,
    pub data: Vec<u8>,
}

/// Named input payload for token-oriented grammars.
pub struct TokenInput<T> {
    pub name: &'static str,
    pub data: Vec<T>,
}

impl<T> TokenInput<T> {
    pub fn full(name: &'static str, data: Vec<T>) -> Self {
        Self { name, data }
    }
}

/// One else after a chain of if statements gives one attachment per level.
#[cfg(not(bison_comparison))]
pub fn dangling_else_inputs() -> [(ByteInput, u64); 2] {
    [("nested_64", 64), ("nested_128", 128)].map(|(name, depth)| {
        let mut data = vec![b'i'; depth];
        data.extend_from_slice(b"xex");
        (ByteInput { name, data }, depth as u64)
    })
}

/// Build all `json` benchmark inputs.
pub fn json_inputs() -> Vec<ByteInput> {
    vec![
        ByteInput {
            name: "small_compact",
            data: build_json_small_compact(),
        },
        ByteInput {
            name: "medium_nested_api",
            data: build_json_medium_nested_api(),
        },
        ByteInput {
            name: "large_array_50kb",
            data: build_json_large_array_50kb(),
        },
        ByteInput {
            name: "whitespace_heavy",
            data: build_json_whitespace_heavy(),
        },
        ByteInput {
            name: "keyword_heavy",
            data: build_json_keyword_heavy(),
        },
    ]
}

fn build_json_small_compact() -> Vec<u8> {
    br#"{"id":42,"name":"rustylr","active":true,"deleted":false,"meta":null,"score":-12.75e+2,"tags":["lr1","glr","bench"],"empty_obj":{},"empty_arr":[],"esc":"a\"b\\c\n\u0041"}"#
        .to_vec()
}

fn build_json_medium_nested_api() -> Vec<u8> {
    let mut s = String::with_capacity(6 * 1024);
    s.push_str(r#"{"api_version":"2.4.1","ok":true,"cursor":null,"page":1,"items":["#);
    for i in 0..24u32 {
        if i > 0 {
            s.push(',');
        }
        s.push_str(&format!(
            concat!(
                r#"{{"id":{i},"slug":"service-{i}","enabled":{enabled},"deprecated":{dep},"#,
                r#""owner":{{"name":"team_{team}","verified":true,"backup":null}},"#,
                r#""latency_ms":[{l0}.{i},{l1}.5e-1,-0.25],"#,
                r#""note":"line1\nline2\t\"quoted\"\\path/\u004fK"}}"#
            ),
            i = i,
            enabled = if i % 3 == 0 { "false" } else { "true" },
            dep = if i % 5 == 0 { "true" } else { "false" },
            team = i % 7,
            l0 = 10 + (i * 7) % 90,
            l1 = 1 + (i * 3) % 50,
        ));
    }
    s.push_str(r#"],"summary":{"total":24,"warnings":[],"next_token":null}}"#);
    s.into_bytes()
}

fn build_json_large_array_50kb() -> Vec<u8> {
    let mut s = String::with_capacity(52 * 1024);
    s.push('[');
    for i in 0..338u32 {
        if i > 0 {
            s.push(',');
        }
        s.push_str(&format!(
            concat!(
                r#"{{"seq":{i},"kind":"record_{k}","active":{act},"err":{err},"#,
                r#""metrics":{{"cpu":{cpu}.{f},"mem":{mem},"ok":true}},"#,
                r#""labels":["alpha","beta_{b}","gamma"],"extra":null}}"#
            ),
            i = i,
            k = i % 16,
            act = if i % 2 == 0 { "true" } else { "false" },
            err = if i % 7 == 0 { "true" } else { "false" },
            cpu = 1 + (i * 13) % 99,
            f = (i * 3) % 10,
            mem = 1024 + i * 17,
            b = i % 9,
        ));
    }
    s.push(']');
    s.into_bytes()
}

fn build_json_whitespace_heavy() -> Vec<u8> {
    let mut s = String::with_capacity(20 * 1024);
    let pad_spaces = " ".repeat(100);
    let pad_mixed = " \t\n\r  ".repeat(18);
    s.push_str(&pad_spaces);
    s.push('[');
    for i in 0..80u32 {
        if i > 0 {
            s.push_str(&pad_spaces);
            s.push(',');
        }
        s.push_str(&pad_mixed);
        s.push_str(&format!(
            r#"{{ "k{i}" : {val} }}"#,
            i = i,
            val = if i % 3 == 0 {
                "true"
            } else if i % 3 == 1 {
                "false"
            } else {
                "null"
            }
        ));
    }
    s.push_str(&pad_spaces);
    s.push(']');
    s.push_str(&pad_mixed);
    s.into_bytes()
}

fn build_json_keyword_heavy() -> Vec<u8> {
    let mut s = String::with_capacity(18 * 1024);
    s.push('[');
    for i in 0..3000u32 {
        if i > 0 {
            s.push(',');
        }
        match i % 3 {
            0 => s.push_str("true"),
            1 => s.push_str("false"),
            _ => s.push_str("null"),
        }
    }
    s.push(']');
    s.into_bytes()
}

/// Build all `calc_u8` benchmark inputs.
pub fn calc_u8_inputs() -> Vec<ByteInput> {
    vec![
        ByteInput {
            name: "flat_long_expr",
            data: build_calc_flat_long_expr(),
        },
        ByteInput {
            name: "deep_parens",
            data: build_calc_deep_parens(),
        },
        ByteInput {
            name: "many_digits",
            data: build_calc_many_digits(),
        },
    ]
}

fn build_calc_flat_long_expr() -> Vec<u8> {
    let mut s = String::with_capacity(14 * 1024);
    s.push_str("100");
    for i in 1..=1600u32 {
        let op = match i % 4 {
            0 => " + ",
            1 => " - ",
            2 => " * ",
            _ => " / ",
        };
        s.push_str(op);
        let rhs = if i % 4 == 3 {
            1 + (i % 7)
        } else {
            1 + (i * 13) % 997
        };
        s.push_str(&rhs.to_string());
    }
    s.into_bytes()
}

fn build_calc_deep_parens() -> Vec<u8> {
    let depth = 160usize;
    let mut s = String::with_capacity(6 * 1024);
    for group in 0..8usize {
        if group > 0 {
            s.push_str(" + ");
        }
        for i in 0..depth {
            s.push('(');
            if i % 4 == 0 {
                s.push_str("1 + ");
            }
        }
        s.push_str(&format!("{}", 7 + group));
        for i in (0..depth).rev() {
            if i % 5 == 0 {
                s.push_str(" * 2");
            }
            s.push(')');
        }
    }
    s.into_bytes()
}

fn build_calc_many_digits() -> Vec<u8> {
    let mut s = String::with_capacity(12 * 1024);
    for i in 0..320u32 {
        if i > 0 {
            s.push_str(if i % 2 == 0 { " + " } else { " - " });
        }
        let len = 18 + (i % 15) as usize;
        for d in 0..len {
            let ch = b'0' + (((i as usize + d * 7) % 9) as u8 + 1);
            s.push(ch as char);
        }
    }
    s.into_bytes()
}

/// Build all `token_lang` benchmark inputs.
pub fn token_lang_inputs() -> Vec<TokenInput<LangToken>> {
    vec![
        TokenInput::full("small_prog", build_token_lang_small_prog()),
        TokenInput::full("large_prog", build_token_lang_large_prog()),
        TokenInput::full(
            "keyword_chain_heavy",
            build_token_lang_keyword_chain_heavy(),
        ),
        TokenInput::full("optional_heavy", build_token_lang_optional_heavy()),
    ]
}

fn push_table_decl(out: &mut Vec<LangToken>, id: u32, cols: u32) {
    use LangToken::*;
    out.extend_from_slice(&[Create, Or, Replace, Table, Ident(id), LParen]);
    for c in 0..cols {
        if c > 0 {
            out.push(Comma);
        }
        out.extend_from_slice(&[Ident(id * 10 + c), Colon, TypeName((c % 4) + 1)]);
    }
    out.extend_from_slice(&[RParen, Semi]);
}

fn push_drop_decl(out: &mut Vec<LangToken>, id: u32) {
    use LangToken::*;
    out.extend_from_slice(&[Drop, If, Exists, View, Ident(id), Semi]);
}

fn push_fast_fn_decl(out: &mut Vec<LangToken>, id: u32, attr_count: u32, stmt_count: u32) {
    use LangToken::*;
    for a in 0..attr_count {
        out.extend_from_slice(&[Hash, LBracket, Ident(a + 1), RBracket]);
    }
    out.extend_from_slice(&[
        Pub,
        Async,
        Unsafe,
        Fn,
        Ident(id),
        LParen,
        Ident(1),
        Colon,
        TypeName(1),
        Comma,
        Ident(2),
        Colon,
        TypeName(2),
        RParen,
        Arrow,
        TypeName(3),
        LBrace,
    ]);
    for s in 0..stmt_count {
        out.extend_from_slice(&[
            Let,
            Mut,
            Ident(s + 10),
            Colon,
            TypeName(1),
            Eq,
            Ident(1),
            Plus,
            Int((s + 1) as u64),
            Star,
            Int(3),
            Semi,
        ]);
    }
    out.extend_from_slice(&[Return, Ident(10), Semi, RBrace]);
}

fn push_opt_fn_decl(out: &mut Vec<LangToken>, id: u32, variant: u32, with_nested_if: bool) {
    use LangToken::*;
    if variant & 1 != 0 {
        out.push(Pub);
    }
    if variant & 2 != 0 {
        out.push(Async);
    }
    if variant & 4 != 0 {
        out.push(Unsafe);
    }
    out.extend_from_slice(&[Fn, Ident(id), LParen]);
    let nparams = variant % 4;
    for p in 0..nparams {
        if p > 0 {
            out.push(Comma);
        }
        out.extend_from_slice(&[Ident(p + 1), Colon, TypeName((p % 3) + 1)]);
    }
    out.push(RParen);
    if variant % 2 == 0 {
        out.extend_from_slice(&[Arrow, TypeName(2)]);
    }
    out.push(LBrace);

    // Optional mut and optional type annotation in `let`
    out.push(Let);
    if variant % 2 == 1 {
        out.push(Mut);
    }
    out.push(Ident(50));
    if variant % 3 == 0 {
        out.extend_from_slice(&[Colon, TypeName(1)]);
    }
    out.extend_from_slice(&[
        Eq,
        Ident(99),
        LParen,
        Int(1),
        Comma,
        Int(2),
        Plus,
        Int(3),
        RParen,
        Semi,
    ]);

    if with_nested_if {
        out.extend_from_slice(&[If, Ident(50), LBrace, Ident(50), Plus, Int(1), Semi, RBrace]);
        if variant % 2 == 0 {
            out.extend_from_slice(&[Else, LBrace, Return, Semi, RBrace]);
        }
    }

    out.push(Return);
    if variant % 3 != 0 {
        out.push(Ident(50));
    }
    out.extend_from_slice(&[Semi, RBrace]);
}

fn build_token_lang_small_prog() -> Vec<LangToken> {
    let mut out = Vec::with_capacity(200);
    push_table_decl(&mut out, 1, 3);
    push_drop_decl(&mut out, 2);
    push_fast_fn_decl(&mut out, 3, 2, 2);
    push_opt_fn_decl(&mut out, 4, 5, true);
    out
}

fn build_token_lang_large_prog() -> Vec<LangToken> {
    let mut out = Vec::with_capacity(10_500);
    for i in 0..95u32 {
        push_table_decl(&mut out, i * 4, 4);
        push_drop_decl(&mut out, i * 4 + 1);
        push_fast_fn_decl(&mut out, i * 4 + 2, 1 + (i % 2), 2);
        push_opt_fn_decl(&mut out, i * 4 + 3, i, true);
    }
    out
}

fn build_token_lang_keyword_chain_heavy() -> Vec<LangToken> {
    let mut out = Vec::with_capacity(8_500);
    for i in 0..220u32 {
        push_table_decl(&mut out, i * 3, 2);
        push_drop_decl(&mut out, i * 3 + 1);
        push_fast_fn_decl(&mut out, i * 3 + 2, 1, 0);
    }
    out
}

fn build_token_lang_optional_heavy() -> Vec<LangToken> {
    let mut out = Vec::with_capacity(6_500);
    for i in 0..170u32 {
        push_opt_fn_decl(&mut out, i, i, i % 2 == 0);
    }
    out
}

/// Build all `repetition_stress` benchmark inputs.
pub fn repetition_stress_inputs() -> Vec<TokenInput<RepToken>> {
    vec![
        TokenInput::full("valued_t_plus_4k", build_rep_valued_t_plus(4_000)),
        TokenInput::full("valueless_t_plus_10k", build_rep_valueless_t_plus(10_000)),
        TokenInput::full("valueless_t_star_10k", build_rep_valueless_t_star(10_000)),
        TokenInput::full(
            "valueless_nt_plus_20k",
            build_rep_compound(RepToken::TagValuelessNtPlus, 20_000),
        ),
        TokenInput::full(
            "valueless_nt_star_20k",
            build_rep_compound(RepToken::TagValuelessNtStar, 20_000),
        ),
        TokenInput::full(
            "valueless_sep_nt_20k",
            build_rep_compound(RepToken::TagValuelessSepNt, 20_000),
        ),
        TokenInput::full(
            "valueless_nt_action_20k",
            build_rep_compound(RepToken::TagValuelessNtAction, 20_000),
        ),
        TokenInput::full("sep_list_4k", build_rep_sep_t(2_000)),
        TokenInput::full("sep_nt_2k", build_rep_sep_nt(650)),
        TokenInput::full("nt_plus_2k", build_rep_nt_plus(1_000)),
        TokenInput::full("opt_entries_2k", build_rep_opt_entries(1_000)),
        TokenInput::full("literal_chains_2k", build_rep_literal_chains(350)),
    ]
}

fn build_rep_valued_t_plus(count: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(count + 1);
    out.push(RepToken::TagValuedTPlus);
    for i in 0..count {
        out.push(RepToken::Item((i % 251) as u32 + 1));
    }
    out
}

fn build_rep_valueless_t_plus(count: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(count + 1);
    out.push(RepToken::TagValuelessTPlus);
    for i in 0..count {
        out.push(RepToken::Item((i % 13) as u32));
    }
    out
}

fn build_rep_valueless_t_star(count: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(count + 1);
    out.push(RepToken::TagValuelessTStar);
    for i in 0..count {
        out.push(RepToken::Item((i % 13) as u32));
    }
    out
}

fn build_rep_compound(tag: RepToken, count: usize) -> Vec<RepToken> {
    let separated = tag == RepToken::TagValuelessSepNt;
    let mut out = Vec::with_capacity(1 + count * if separated { 4 } else { 3 });
    out.push(tag);
    for i in 0..count {
        if separated && i > 0 {
            out.push(RepToken::Comma);
        }
        out.extend([RepToken::LParen, RepToken::Item(i as u32), RepToken::RParen]);
    }
    out
}

fn build_rep_sep_t(items: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(items * 2);
    out.push(RepToken::TagSepT);
    for i in 0..items {
        if i > 0 {
            out.push(RepToken::Comma);
        }
        out.push(RepToken::Item((i % 199) as u32 + 1));
    }
    out
}

fn build_rep_sep_nt(items: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(items * 3 + 1);
    out.push(RepToken::TagSepNt);
    for i in 0..items {
        if i > 0 {
            out.push(RepToken::Comma);
        }
        if i % 2 == 0 {
            out.extend_from_slice(&[
                RepToken::LParen,
                RepToken::Item((i % 97) as u32 + 1),
                RepToken::RParen,
            ]);
        } else {
            out.push(RepToken::Num((i % 97) as u64 + 1));
        }
    }
    out
}

fn build_rep_nt_plus(items: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(items * 2 + 1);
    out.push(RepToken::TagValuedNtPlus);
    for i in 0..items {
        if i % 2 == 0 {
            out.extend_from_slice(&[
                RepToken::LParen,
                RepToken::Item((i % 127) as u32 + 1),
                RepToken::RParen,
            ]);
        } else {
            out.push(RepToken::Num((i % 127) as u64 + 1));
        }
    }
    out
}

fn build_rep_opt_entries(entries: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(entries * 2 + 1);
    out.push(RepToken::TagOpt);
    for i in 0..entries {
        out.push(RepToken::Item((i % 31) as u32 + 1));
        if i % 2 == 0 {
            out.push(RepToken::OptA);
        }
        if i % 3 == 0 {
            out.push(RepToken::OptB);
        }
    }
    out
}

fn build_rep_literal_chains(reps: usize) -> Vec<RepToken> {
    let mut out = Vec::with_capacity(reps * 6 + 1);
    out.push(RepToken::TagLitChain);
    for _ in 0..reps {
        out.extend_from_slice(&[
            RepToken::Kw1,
            RepToken::Kw2,
            RepToken::Kw3,
            RepToken::Kw4,
            RepToken::Kw5,
            RepToken::Kw6,
        ]);
    }
    out
}

/// Build all `ambiguous_glr` benchmark inputs.
///
/// Returns `(input, expected_tree_count)` so verification checks exact ambiguity counts
/// (e.g., Catalan numbers $C_5 = 42$, $C_7 = 429$) and that the first result matches accept().
pub fn ambiguous_glr_inputs() -> Vec<(TokenInput<GlrToken>, usize)> {
    vec![
        (
            TokenInput::full("ambig_expr_small", build_ambig_expr(5)),
            42,
        ),
        (
            TokenInput::full("ambig_expr_medium", build_ambig_expr(7)),
            429,
        ),
        (
            TokenInput::full("backtrack_greedy_lazy", build_backtrack_greedy_lazy(40, 12)),
            1, // Unambiguous overall, but forces repeated greedy/lazy DFS backtracking
        ),
    ]
}

fn build_ambig_expr(num_ops: usize) -> Vec<GlrToken> {
    let mut out = Vec::with_capacity(num_ops * 2 + 2);
    out.push(GlrToken::TagExpr);
    out.push(GlrToken::Num(1));
    for i in 0..num_ops {
        out.push(if i % 2 == 0 {
            GlrToken::Plus
        } else {
            GlrToken::Star
        });
        out.push(GlrToken::Num((i + 2) as u64));
    }
    out
}

fn build_backtrack_greedy_lazy(segments: usize, run_len: usize) -> Vec<GlrToken> {
    let mut out = Vec::with_capacity(segments * (run_len + 1) + 1);
    out.push(GlrToken::TagBacktrack);
    for seg in 0..segments {
        for _ in 0..run_len {
            out.push(GlrToken::TokA);
        }
        // Even segments end with TokB (greedy `tok_a+` overshoots and backtracks by 1);
        // odd segments end with TokC (lazy `tok_a*?` undershoots and backtracks step-by-step).
        out.push(if seg % 2 == 0 {
            GlrToken::TokB
        } else {
            GlrToken::TokC
        });
    }
    out
}

/// Build all `calc_range_loc` benchmark inputs (reuses `calc_u8` expressions).
pub fn calc_range_loc_inputs() -> Vec<ByteInput> {
    vec![
        ByteInput {
            name: "flat_long_expr",
            data: build_calc_flat_long_expr(),
        },
        ByteInput {
            name: "deep_parens",
            data: build_calc_deep_parens(),
        },
    ]
}

/// Build all `ast_lang` benchmark inputs (non-Copy `String` tokens + real AST nodes).
pub fn ast_lang_inputs() -> Vec<TokenInput<AstToken>> {
    vec![
        TokenInput::full("ast_program", build_ast_program(65)),
        TokenInput::full("ast_expr_heavy", build_ast_expr_heavy(90)),
    ]
}

fn build_ast_program(funcs: usize) -> Vec<AstToken> {
    use AstToken::*;
    let mut out = Vec::with_capacity(funcs * 55);
    for i in 0..funcs {
        if i % 5 == 0 {
            // Raw catch-all block exercising global `data_used` on punctuation/keywords.
            out.extend([
                Raw,
                LBracket,
                Fn,
                Ident(format!("raw_ident_{i}")),
                Plus,
                Int(i as i64),
                Comma,
                StrLit(format!("payload_{i}")),
                RBracket,
                Semi,
            ]);
        }
        out.extend([
            Fn,
            Ident(format!("compute_item_{i}")),
            LParen,
            Ident(format!("arg_alpha_{i}")),
            Colon,
            Ident("ValueType".to_string()),
            Comma,
            Ident(format!("arg_beta_{i}")),
            Colon,
            Ident("Counter".to_string()),
            RParen,
            Arrow,
            Ident("ResultVal".to_string()),
            LBrace,
        ]);
        out.extend([
            Let,
            Ident(format!("local_x_{i}")),
            Colon,
            Ident("Int64".to_string()),
            Eq,
            Ident(format!("arg_alpha_{i}")),
            Plus,
            Ident("helper_fn".to_string()),
            LParen,
            StrLit(format!("label_str_{i}")),
            Comma,
            Int((i * 7 + 3) as i64),
            Star,
            Int(5),
            RParen,
            Semi,
        ]);
        if i % 2 == 0 {
            out.extend([
                If,
                Ident(format!("local_x_{i}")),
                LBrace,
                Return,
                Ident(format!("local_x_{i}")),
                Semi,
                RBrace,
                Else,
                LBrace,
                Ident(format!("arg_beta_{i}")),
                Minus,
                Int(1),
                Semi,
                RBrace,
            ]);
        }
        out.extend([Return, Ident(format!("local_x_{i}")), Semi, RBrace]);
    }
    out
}

fn build_ast_expr_heavy(stmts: usize) -> Vec<AstToken> {
    use AstToken::*;
    let mut out = Vec::with_capacity(stmts * 32);
    out.extend([Fn, Ident("expr_driver".to_string()), LParen, RParen, LBrace]);
    for i in 0..stmts {
        out.extend([
            Let,
            Ident(format!("var_{i}")),
            Eq,
            LParen,
            Ident(format!("src_{i}")),
            Plus,
            Int(i as i64 + 1),
            RParen,
            Star,
            Ident("combine_vals".to_string()),
            LParen,
            Ident(format!("lhs_{i}")),
            Minus,
            Int(3),
            Comma,
            StrLit(format!("tag_{i}")),
            Comma,
            Int((i % 19) as i64 + 2),
            Slash,
            Int(2),
            RParen,
            Semi,
        ]);
    }
    out.extend([Return, Ident("var_0".to_string()), Semi, RBrace]);
    out
}

/// Build all `large_dsl_sparse` benchmark inputs (873/936 states, `u16` `StateIndex`, `SparseFlatTables`).
pub fn large_dsl_sparse_inputs() -> Vec<TokenInput<DslToken>> {
    vec![
        TokenInput::full("sql_queries", build_dsl_sql_queries(70)),
        TokenInput::full("mixed_ddl_fn", build_dsl_mixed_ddl_fn(50)),
    ]
}

fn push_dsl_select(out: &mut Vec<DslToken>, i: u32) {
    use DslToken::*;
    out.push(Select);
    if i % 2 == 0 {
        out.push(Distinct);
    }
    out.extend_from_slice(&[
        Ident(i + 1),
        Dot,
        Ident(10),
        As,
        Ident(20),
        Comma,
        Case,
        When,
        Ident(11),
        Gt,
        Int(100),
        Then,
        Ident(11),
        Plus,
        Int(1),
        Else,
        Int(0),
        End,
        As,
        Ident(21),
        From,
        Ident(100 + (i % 7)),
        As,
        Ident(1),
        Left,
        Outer,
        Join,
        Ident(200 + (i % 5)),
        As,
        Ident(2),
        On,
        Ident(1),
        Dot,
        Ident(3),
        EqEq,
        Ident(2),
        Dot,
        Ident(3),
        Where,
        Not,
        Ident(1),
        Dot,
        Ident(4),
        Is,
        Null,
        And,
        Ident(2),
        Dot,
        Ident(5),
        In,
        LParen,
        Int(1),
        Comma,
        Int(2),
        Comma,
        Int(3),
        RParen,
        Group,
        By,
        Ident(1),
        Dot,
        Ident(10),
        Having,
        Ident(11),
        Ge,
        Int(5),
        Order,
        By,
        Ident(20),
        Desc,
        Limit,
        Int(50),
        Offset,
        Int(10),
        Semi,
    ]);
}

fn build_dsl_sql_queries(count: u32) -> Vec<DslToken> {
    let mut out = Vec::with_capacity(count as usize * 75);
    for i in 0..count {
        push_dsl_select(&mut out, i);
    }
    out
}

fn build_dsl_mixed_ddl_fn(count: u32) -> Vec<DslToken> {
    use DslToken::*;
    let mut out = Vec::with_capacity(count as usize * 90);
    for i in 0..count {
        // CREATE TABLE + CREATE INDEX + INSERT + UPDATE + DELETE
        out.extend_from_slice(&[
            Create,
            Table,
            Ident(i + 1),
            LParen,
            Ident(1),
            Ident(500),
            Primary,
            Key,
            Comma,
            Ident(2),
            Ident(501),
            Not,
            Null,
            Unique,
            Default,
            Int(0),
            RParen,
            Semi,
            Create,
            Unique,
            Index,
            Ident(i + 50),
            On,
            Ident(i + 1),
            LParen,
            Ident(1),
            Comma,
            Ident(2),
            RParen,
            Semi,
            Insert,
            Into,
            Ident(i + 1),
            LParen,
            Ident(1),
            Comma,
            Ident(2),
            RParen,
            Values,
            LParen,
            Int(i as u64),
            Comma,
            Str(i),
            RParen,
            Semi,
            Update,
            Ident(i + 1),
            Set,
            Ident(2),
            Eq,
            Ident(2),
            Plus,
            Int(1),
            Where,
            Ident(1),
            EqEq,
            Int(i as u64),
            Semi,
            Delete,
            From,
            Ident(i + 1),
            Where,
            Ident(1),
            Lt,
            Int(2),
            Semi,
        ]);
        // Systems DSL: STRUCT + ENUM + FN with match/while/for
        out.extend_from_slice(&[
            Struct,
            Ident(i + 300),
            LBrace,
            Ident(1),
            Colon,
            LBracket,
            Ident(500),
            Semi,
            Int(4),
            RBracket,
            RBrace,
            Enum,
            Ident(i + 400),
            LBrace,
            Ident(1),
            LParen,
            Ident(500),
            RParen,
            Comma,
            Ident(2),
            RBrace,
            Fn,
            Ident(i + 600),
            LParen,
            Mut,
            Ident(1),
            Colon,
            Ident(500),
            RParen,
            Arrow,
            Ident(500),
            LBrace,
            Let,
            Mut,
            Ident(2),
            Colon,
            Ident(500),
            Eq,
            Ident(1),
            Plus,
            Int(1),
            Semi,
            While,
            Ident(2),
            Lt,
            Int(10),
            LBrace,
            Match,
            Ident(2),
            LBrace,
            Int(0),
            Pipe,
            Int(1),
            FatArrow,
            Int(2),
            Comma,
            Ident(9),
            FatArrow,
            Ident(2),
            Star,
            Int(3),
            RBrace,
            RBrace,
            For,
            Ident(3),
            In,
            LBracket,
            Int(1),
            Comma,
            Int(2),
            RBracket,
            LBrace,
            Ident(3),
            LParen,
            Ident(2),
            RParen,
            Semi,
            RBrace,
            Return,
            Ident(2),
            Semi,
            RBrace,
        ]);
    }
    out
}

/// Build all `c_ambig_glr` benchmark inputs: `(input, strict_types, expected_trees)`.
pub fn c_ambig_glr_inputs() -> Vec<(TokenInput<CAmbigToken>, bool, usize)> {
    vec![
        (
            TokenInput::full("ambig_decls_8", build_c_ambig_decls(8)),
            false,
            1 << 8, // 2^8 = 256 parse trees with non-Copy String values
        ),
        (
            TokenInput::full("semantic_prune_160", build_c_semantic_prune(160)),
            true,
            1, // Typedef symbol table prunes every invalid branch via Err(1)
        ),
    ]
}

fn build_c_ambig_decls(stmts: usize) -> Vec<CAmbigToken> {
    use CAmbigToken::*;
    let mut out = Vec::with_capacity(stmts * 4);
    for i in 0..stmts {
        // `T_i * x_i ;` is ambiguous between pointer decl and multiplication.
        out.extend([
            Ident(format!("TypeOrVar_{i}")),
            Star,
            Ident(format!("target_name_{i}")),
            Semi,
        ]);
    }
    out
}

fn build_c_semantic_prune(stmts: usize) -> Vec<CAmbigToken> {
    use CAmbigToken::*;
    let mut out = Vec::with_capacity(stmts * 5 + 16);
    for t in 0..4 {
        out.extend([Typedef, Ident(format!("MyType_{t}")), Semi]);
    }
    for i in 0..stmts {
        if i % 2 == 0 {
            // Valid pointer declaration (Expr branch pruned by typedef check).
            out.extend([
                Ident(format!("MyType_{}", i % 4)),
                Star,
                Ident(format!("ptr_{i}")),
                Semi,
            ]);
        } else {
            // Valid multiplication expression (Decl branch pruned by typedef check).
            out.extend([
                Ident(format!("var_{i}")),
                Star,
                Ident(format!("scale_{i}")),
                Plus,
                Int(i as i64),
                Semi,
            ]);
        }
    }
    out
}

/// Build all `error_recovery` benchmark inputs.
pub fn error_recovery_inputs() -> Vec<TokenInput<ErrToken>> {
    vec![
        TokenInput::full("periodic_errors", build_err_periodic(240)),
        TokenInput::full("burst_errors", build_err_bursts(80)),
    ]
}

fn build_err_periodic(stmts: usize) -> Vec<ErrToken> {
    use ErrToken::*;
    let mut out = Vec::with_capacity(stmts * 9);
    for i in 0..stmts {
        if i % 5 == 2 {
            // Malformed statement triggers panic-mode unwind to `Stmt -> error ;`.
            out.extend_from_slice(&[Let, Eq, Plus, Star, Bad, Ident(i as u32), Semi]);
        } else if i % 2 == 0 {
            out.extend_from_slice(&[
                Let,
                Ident(i as u32),
                Eq,
                Num(i as u64 + 1),
                Plus,
                Num(3),
                Star,
                Num(2),
                Semi,
            ]);
        } else {
            out.extend_from_slice(&[Return, Ident(i as u32), Plus, Num(7), Semi]);
        }
    }
    out
}

fn build_err_bursts(groups: usize) -> Vec<ErrToken> {
    use ErrToken::*;
    let mut out = Vec::with_capacity(groups * 22);
    for i in 0..groups {
        out.extend_from_slice(&[
            Let,
            Ident(i as u32),
            Eq,
            LParen,
            Num(i as u64),
            Plus,
            Num(1),
            RParen,
            Semi,
        ]);
        // Long error burst absorbed by the `error` token before `;`.
        out.extend_from_slice(&[
            Bad,
            Plus,
            Star,
            Bad,
            Eq,
            Bad,
            Ident(99),
            Bad,
            Plus,
            Bad,
            Semi,
        ]);
    }
    out
}

/// Build all `deep_reduce_chain` benchmark inputs.
pub fn deep_reduce_chain_inputs() -> Vec<TokenInput<ChainToken>> {
    vec![
        TokenInput::full("right_rec_500", build_chain_right_rec(500)),
        TokenInput::full("right_rec_2000", build_chain_right_rec(2_000)),
        TokenInput::full("layered_expr_2k", build_chain_layered(1_000)),
    ]
}

fn build_chain_right_rec(items: usize) -> Vec<ChainToken> {
    let mut out = Vec::with_capacity(items + 1);
    out.push(ChainToken::TagRightRec);
    for i in 0..items {
        out.push(ChainToken::Item((i % 251) as u32 + 1));
    }
    out
}

fn build_chain_layered(atoms: usize) -> Vec<ChainToken> {
    use ChainToken::*;
    let mut out = Vec::with_capacity(atoms * 2 + 1);
    out.push(TagLayered);
    for i in 0..atoms {
        if i > 0 {
            let sep = match i % 6 {
                0 => Semi,
                1 => Op0,
                2 => Op1,
                3 => Op2,
                4 => Op3,
                _ => Op4,
            };
            out.push(sep);
        }
        out.push(Item((i % 199) as u32 + 1));
    }
    out
}
