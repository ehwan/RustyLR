use rusty_lr::parser::{Parser, table::ParserTables};
#[path = "../src/inputs.rs"]
mod inputs;
#[path = "../src/parsers.rs"]
mod parsers;
#[path = "../src/tokens.rs"]
pub mod tokens;
use parsers::*;
use std::{ffi::CString, hint::black_box, time::Instant};
use tokens::*;

#[repr(C)]
struct Token(i32, u64);
trait Encode {
    fn encode(&self, strings: &mut Vec<CString>) -> Token;
}
#[allow(clippy::unnecessary_cast)] // The generated arms normalize several integer widths.
mod ffi {
    use super::*;
    include!(concat!(env!("OUT_DIR"), "/bindings.rs"));
}

type Output = [u64; 1024];

fn sample<I>(
    prepare: &impl Fn() -> I,
    repeats: usize,
    parse: &impl Fn(I, &mut Output) -> usize,
    out: &mut Output,
) -> u128 {
    if repeats > 1 {
        let mut inputs = (0..repeats).map(|_| prepare()).collect::<Vec<_>>();
        let start = Instant::now();
        for input in inputs.drain(..) {
            let n = parse(black_box(input), out);
            black_box(&out[..n]);
        }
        return (start.elapsed().as_nanos() + repeats as u128 / 2) / repeats as u128;
    }
    let input = prepare();
    let start = Instant::now();
    let n = parse(black_box(input), out);
    black_box(&out[..n]);
    start.elapsed().as_nanos()
}

fn measure<I>(
    label: &str,
    prepare: impl Fn() -> I,
    rust: impl Fn(I, &mut Output) -> usize,
    bison: impl Fn((), &mut Output) -> usize,
    repeats: usize,
    expected: usize,
    peak: usize,
    verify_only: bool,
) {
    let mut a = [0; 1024];
    let mut b = [0; 1024];
    assert_eq!(rust(prepare(), &mut a), expected, "{label}");
    assert_eq!(bison((), &mut b), expected, "{label}");
    a[..expected].sort_unstable();
    b[..expected].sort_unstable();
    assert_eq!(&a[..expected], &b[..expected], "{label}");
    if verify_only {
        return;
    }
    // Alternate the leading parser. Cloning owned inputs happens before sample().
    for i in 0..36 {
        let (r, y) = if i % 2 == 0 {
            (
                sample(&prepare, repeats, &rust, &mut a),
                sample(&|| (), repeats, &bison, &mut b),
            )
        } else {
            let y = sample(&|| (), repeats, &bison, &mut b);
            (sample(&prepare, repeats, &rust, &mut a), y)
        };
        if i >= 6 {
            println!("{label}\t{expected}\t{peak}\t{}\t{r}\t{y}", i - 6);
        }
    }
}

macro_rules! feed {
    (location, $ctx:ident, $i:ident, $tok:ident) => {
        $ctx.feed_location(*$tok, $i..$i + 1).unwrap()
    };
    (owned, $ctx:ident, $i:ident, $tok:ident) => {
        $ctx.feed($tok).unwrap()
    };
    (copy, $ctx:ident, $i:ident, $tok:ident) => {
        $ctx.feed(*$tok).unwrap()
    };
}
#[cfg(not(feature = "batch"))]
macro_rules! batch {
    (location,$ctx:ident,$input:ident) => {
        for (i, t) in $input.iter().enumerate() {
            feed!(location, $ctx, i, t);
        }
    };
    (copy,$ctx:ident,$input:ident) => {
        for t in $input.iter() {
            feed!(copy, $ctx, i, t);
        }
    };
    (owned,$ctx:ident,$input:ident) => {
        for t in $input {
            feed!(owned, $ctx, i, t);
        }
    };
}
// Keep the same result checks and output conversion in all modes. The
// complete-input API can specialize borrowed bytes but custom tokens still
// arrive as an iterator, just as they do in a lexer.
#[cfg(feature = "batch")]
macro_rules! parse_input {
    (bytes, copy, $input:ident) => {
        $input
    };
    (tokens, copy, $input:ident) => {
        $input.iter().copied()
    };
    (tokens, owned, $input:ident) => {
        $input
    };
}
#[cfg(feature = "batch")]
macro_rules! parse_result {
    ($kind:ident,location,single,$ctx:ident,$input:ident) => {
        $ctx.parse_with_locations(
            $input
                .iter()
                .copied()
                .enumerate()
                .map(|(i, t)| (t, i..i + 1)),
        )
    };
    ($kind:ident,$feed:ident,all,$ctx:ident,$input:ident) => {
        $ctx.parse_all(parse_input!($kind, $feed, $input))
    };
    ($kind:ident,$feed:ident,$mode:ident,$ctx:ident,$input:ident) => {
        $ctx.parse(parse_input!($kind, $feed, $input))
    };
}
#[cfg(not(feature = "batch"))]
macro_rules! parse_result {
    ($kind:ident,$feed:ident,all,$ctx:ident,$input:ident) => {{
        batch!($feed, $ctx, $input);
        $ctx.accept_all()
    }};
    ($kind:ident,$feed:ident,$mode:ident,$ctx:ident,$input:ident) => {{
        batch!($feed, $ctx, $input);
        $ctx.accept()
    }};
}
macro_rules! finish {
    (single, $result:ident, $out:ident) => {{
        $out[0] = $result.unwrap() as u64;
        1
    }};
    (reject, $result:ident, $out:ident) => {{
        let _ = $out;
        let err = $result
            .unwrap_err()
            .into_syntax()
            .expect("expected a syntax error");
        assert!(matches!(err.term, rusty_lr::TerminalSymbol::Eof));
        0
    }};
    (tree, $result:ident, $out:ident) => {{
        $out[0] = $result.unwrap().iter().fold(0u64, |h, item| {
            h.wrapping_mul(31).wrapping_add(item.checksum())
        });
        1
    }};
    (all, $result:ident, $out:ident) => {{
        let mut n = 0;
        for item in $result.unwrap() {
            let value = item.unwrap();
            $out[n] = value;
            n += 1;
        }
        n
    }};
}
macro_rules! prepare {
    (owned, $data:expr) => {
        $data.clone()
    };
    ($other:ident, $data:expr) => {
        $data.as_slice()
    };
}
macro_rules! encode {
    (bytes, $data:expr, $strings:expr) => {
        $data.as_slice()
    };
    (tokens, $data:expr, $strings:expr) => {
        $data
            .iter()
            .map(|t| t.encode(&mut $strings))
            .collect::<Vec<_>>()
    };
}

fn suite(verify_only: bool) {
    // Each generated C parser owns global state. Serialize entire runs
    // so the lock is outside the measured region on both sides.
    static SERIAL: std::sync::Mutex<()> = std::sync::Mutex::new(());
    let _guard = SERIAL.lock().unwrap();
    if !verify_only {
        println!(
            "grammar\tinput\ttokens\trust_states\tbison_states\tresults\tpeak\tsample\trust_ns\tbison_ns"
        );
    }
    macro_rules! make {
        ($name:ident,$ctx:ident) => {
            $name::$ctx::new()
        };
    }
    macro_rules! parse {
        ($kind:ident,$feed:ident,$mode:ident,$input:ident,$out:ident,$name:ident,$ctx:tt) => {{
            let mut ctx = make!($name, $ctx);
            let result = parse_result!($kind, $feed, $mode, ctx, $input);
            finish!($mode, result, $out)
        }};
    }
    macro_rules! case {
        ($name:ident,$states:ident,$input:ident,$kind:ident,$feed:ident,$ctx:tt,$mode:ident,$count:expr,$strict:expr) => {{
            let data = $input.data;
            #[allow(unused_mut, unused_variables)]
            let mut strings = Vec::<CString>::new();
            let encoded = encode!($kind, data, strings);
            let prepare = || prepare!($feed, data);
            let mut ctx = make!($name, $ctx);
            let mut peak = ctx.state_stack().count();
            for (_i, t) in prepare().into_iter().enumerate() {
                feed!($feed, ctx, _i, t);
                peak = peak.max(ctx.state_stack().count());
            }
            drop(ctx);
            let label = format!(
                "{}\t{}\t{}\t{}\t{}",
                stringify!($name),
                $input.name,
                data.len(),
                $name::Parser::get_tables().state_count(),
                unsafe { ffi::$states() }
            );
            measure(
                &label,
                prepare,
                |input, out| parse!($kind, $feed, $mode, input, out, $name, $ctx),
                |(), out| {
                    // Each grammar gets its own C token layout. Keep the backing C strings
                    // alive and call the non-reentrant pull parsers only on this thread.
                    unsafe {
                        ffi::$name(
                            encoded.as_ptr().cast(),
                            encoded.len(),
                            out.as_mut_ptr(),
                            out.len(),
                            $strict,
                        )
                    }
                },
                if data.len() <= 2 { 512 } else { 1 },
                $count,
                peak,
                verify_only,
            );
        }};
    }
    macro_rules! single {
        ($name:ident,$states:ident,$inputs:ident,$kind:ident,$feed:ident,$ctx:ident,$mode:ident) => {
            for input in inputs::$inputs() {
                case!($name, $states, input, $kind, $feed, $ctx, $mode, 1, false);
            }
        };
    }
    single!(
        json,
        json_states,
        json_inputs,
        bytes,
        copy,
        JsonContext,
        single
    );
    single!(
        calc_u8,
        calc_u8_states,
        calc_u8_inputs,
        bytes,
        copy,
        ExprContext,
        single
    );
    single!(
        calc_range_loc,
        calc_range_loc_states,
        calc_range_loc_inputs,
        bytes,
        location,
        ExprContext,
        single
    );
    single!(
        token_lang,
        token_lang_states,
        token_lang_inputs,
        tokens,
        copy,
        ProgramContext,
        single
    );
    single!(
        repetition_stress,
        repetition_stress_states,
        repetition_stress_inputs,
        tokens,
        copy,
        StartContext,
        single
    );
    single!(
        ast_lang,
        ast_lang_states,
        ast_lang_inputs,
        tokens,
        owned,
        ModuleContext,
        tree
    );
    single!(
        large_dsl_sparse,
        large_dsl_sparse_states,
        large_dsl_sparse_inputs,
        tokens,
        copy,
        ScriptContext,
        single
    );
    single!(
        error_recovery,
        error_recovery_states,
        error_recovery_inputs,
        tokens,
        copy,
        ProgramContext,
        single
    );
    single!(
        deep_reduce_chain,
        deep_reduce_chain_states,
        deep_reduce_chain_inputs,
        tokens,
        copy,
        StartContext,
        single
    );
    // Keep extra boundary cases separate from the standard suite in the report.
    for input in [
        inputs::ByteInput {
            name: "edge_empty_array",
            data: b"[]".to_vec(),
        },
        inputs::ByteInput {
            name: "edge_nested_1024",
            data: [vec![b'['; 1024], vec![b']'; 1024]].concat(),
        },
        inputs::ByteInput {
            name: "edge_escapes",
            data: format!("\"{}\"", r"\u0041".repeat(1024)).into_bytes(),
        },
    ] {
        case!(
            json,
            json_states,
            input,
            bytes,
            copy,
            JsonContext,
            single,
            1,
            false
        );
    }
    for input in [
        inputs::ByteInput {
            name: "edge_empty_input",
            data: vec![],
        },
        inputs::ByteInput {
            name: "edge_missing_close",
            data: [vec![b'['; 1024], vec![b']'; 1023]].concat(),
        },
        inputs::ByteInput {
            name: "edge_truncated_escape",
            data: [vec![b'"'], vec![b'x'; 4096], br"\u00".to_vec()].concat(),
        },
    ] {
        case!(
            json,
            json_states,
            input,
            bytes,
            copy,
            JsonContext,
            reject,
            0,
            false
        );
    }
    for input in [
        inputs::TokenInput::full("edge_empty_star", vec![RepToken::TagValuelessTStar]),
        inputs::TokenInput::full("edge_empty_sep", vec![RepToken::TagSepNt]),
    ] {
        case!(
            repetition_stress,
            repetition_stress_states,
            input,
            tokens,
            copy,
            StartContext,
            single,
            1,
            false
        );
    }
    for (input, count) in inputs::ambiguous_glr_inputs() {
        case!(
            ambiguous_glr,
            ambiguous_glr_states,
            input,
            tokens,
            copy,
            StartContext,
            all,
            count,
            false
        );
    }

    let mut fixtures = inputs::c_ambig_glr_inputs();
    for (n, name) in [
        (0, "none"),
        (1, "one"),
        (2, "two"),
        (4, "four"),
        (8, "eight"),
        (0, "none_int"),
    ] {
        use CAmbigToken::*;
        let mut data = Vec::new();
        for i in 0..160 {
            if i >= 160 - n {
                data.extend([
                    Ident(format!("TypeOrVar_{i}")),
                    Star,
                    Ident(format!("target_name_{i}")),
                    Semi,
                ]);
            } else if name == "none_int" {
                data.extend([Int(i as i64), Semi]);
            } else {
                data.extend([Ident(format!("var_{i}")), Plus, Int(i as i64), Semi]);
            }
        }
        fixtures.push((inputs::TokenInput::full(name, data), false, 1usize << n));
    }
    for (input, strict, count) in fixtures {
        if strict {
            case!(
                c_ambig_glr,
                c_ambig_glr_states,
                input,
                tokens,
                owned,
                StrictContext,
                all,
                count,
                strict
            );
        } else {
            case!(
                c_ambig_glr,
                c_ambig_glr_states,
                input,
                tokens,
                owned,
                ProgramContext,
                all,
                count,
                strict
            );
        }
    }
}

#[test]
fn matching_outputs() {
    suite(true);
}

fn main() {
    if cfg!(debug_assertions) {
        panic!("Use --release");
    }
    suite(false);
}
