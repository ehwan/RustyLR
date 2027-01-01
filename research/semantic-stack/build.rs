use quote::{format_ident, quote};
use rusty_lr_parser::grammar::Grammar;
use serde_json::{Value, json};
use std::{env, fs, path::PathBuf};
use syn::{Expr, FnArg, ImplItem, ImplItemFn, Item, Pat, ReturnType, Stmt, Type, parse_quote};

fn result_type(f: &ImplItemFn) -> String {
    let ReturnType::Type(_, ty) = &f.sig.output else {
        panic!("missing accessor type")
    };
    quote!(#ty).to_string()
}

// Recognize just the tagged, unboxed, slot-reusing methods in pair.rustylr.
// Refuse new instruction shapes. The initializer of __res is opaque.
fn decode_method(method: &ImplItemFn, token: &str, pair: &str) -> Value {
    let Some(FnArg::Typed(parent)) = method.sig.inputs.last() else {
        panic!("missing parent span")
    };
    let Type::Reference(span) = &*parent.ty else {
        panic!("expected borrowed parent span")
    };
    let ty = &span.elem;
    let location = quote!(#ty).to_string();
    let [
        Stmt::Expr(Expr::Block(debug), _),
        allocator,
        prefix @ ..,
        Stmt::Local(action),
        store,
        end,
    ] = method.block.stmts.as_slice()
    else {
        panic!("unexpected reduction body");
    };
    let cfg: syn::Attribute = parse_quote!(#[cfg(debug_assertions)]);
    assert_eq!(debug.attrs, [cfg]);
    assert_eq!(
        *allocator,
        parse_quote!(let __rustylr_allocator = *__data_stack.allocator();)
    );
    assert_eq!(action.pat, parse_quote!(__res));
    assert_eq!(*end, Stmt::Expr(parse_quote!(Ok(())), None));
    let mut data = vec![];
    let mut locations = vec![];
    let mut moved = false;
    for stmt in prefix {
        if *stmt == parse_quote!(__data_stack.truncate(__data_stack.len() - 1);) {
            data.push(json!({"bind": null, "keep": false}));
            continue;
        }
        if *stmt == parse_quote!(debug_assert!(__push_data);) {
            continue;
        }
        let Stmt::Local(local) = stmt else {
            panic!("unknown stack operation: {stmt:?}")
        };
        let Pat::Ident(pat) = &local.pat else {
            panic!("expected one binding")
        };
        let name = pat.ident.to_string();
        let init = &*local.init.as_ref().unwrap().expr;
        let keep = *init == parse_quote!(Self::__take__terminals::<true>(__data_stack));
        if keep || *init == parse_quote!(Self::__take__terminals::<false>(__data_stack)) {
            data.push(json!({"bind": [name, [token, false]], "keep": keep}));
        } else {
            if *init == parse_quote!(::core::clone::Clone::clone(__rustylr_location0)) {
                moved = true;
            } else {
                let Expr::If(branch) = init else {
                    panic!("unexpected read: {init:?}")
                };
                assert_eq!(
                    *branch.cond,
                    parse_quote!(<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK)
                );
                assert_eq!(
                    *branch.else_branch.as_ref().unwrap().1,
                    parse_quote!({ __location_stack.pop().unwrap() })
                );
            }
            locations.push(json!({"bind": [name, [location, false]], "keep": false}));
        }
    }
    let (conditional, write) = match store {
        Stmt::Expr(Expr::If(branch), None) => {
            assert_eq!(*branch.cond, parse_quote!(__push_data));
            assert!(branch.else_branch.is_none());
            let [write] = &branch.then_branch.stmts[..] else {
                panic!("expected one store")
            };
            (true, write)
        }
        other => (false, other),
    };
    let result =
        if *write == parse_quote!(*__data_stack.last_mut().unwrap() = Self::__terminals(__res);) {
            token
        } else {
            assert_eq!(
                *write,
                parse_quote!(*__data_stack.last_mut().unwrap() = Self::__variant1(__res);)
            );
            pair
        };
    json!({ "data": data, "locations": locations, "moved": moved,
            "result": [result, false], "conditional": conditional })
}

// Change only the generated declarations. Compile the same methods we decode.
fn swap(pair: &ImplItemFn, prefix: &str, method: &str) -> ImplItemFn {
    let mut bad = pair.clone();
    bad.sig.ident = format_ident!("{method}");
    let left = format_ident!("{prefix}lhs");
    let right = format_ident!("{prefix}rhs");
    let mut changed = 0;
    for stmt in &mut bad.block.stmts {
        if let Stmt::Local(local) = stmt
            && let Pat::Ident(pat) = &mut local.pat
        {
            if pat.ident == left {
                pat.ident = right.clone();
            } else if pat.ident == right {
                pat.ident = left.clone();
            } else {
                continue;
            }
            changed += 1;
        }
    }
    assert_eq!(changed, 2);
    bad
}

fn remove_guard(digit: &ImplItemFn) -> ImplItemFn {
    let mut bad = digit.clone();
    bad.sig.ident = format_ident!("always_store");
    let [.., store, _] = &mut bad.block.stmts[..] else {
        panic!("missing store")
    };
    let Stmt::Expr(Expr::If(guard), _) = store else {
        panic!("expected guarded store")
    };
    *store = guard.then_branch.stmts[0].clone();
    bad
}

fn build(options: &str) -> Grammar {
    let (_, rules) = include_str!("pair.rustylr").split_once("%%").unwrap();
    let args = Grammar::parse_args(format!("{options}\n{rules}").parse().unwrap()).unwrap();
    let mut g = Grammar::from_grammar_args(args).unwrap();
    g.optimize(25);
    g.builder = g.create_builder().unwrap();
    g.build_grammar();
    g
}

fn main() {
    println!("cargo:rerun-if-changed=pair.rustylr");
    let out = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    // Obtain reference rows without emitting a second parser.
    let reference = build("%optimize none;");
    let source = reference.certificate_header()["final"].take();
    let g = build("");
    // The source occurrences must survive into the final grammar unchanged.
    // Terminal demand can change, and the LR table can bypass productions.
    let mut header = g.certificate_header();
    let mut final_snapshot = header["final"].take();
    let terminals = std::mem::replace(
        &mut final_snapshot["terminals"],
        source["terminals"].clone(),
    );
    assert_eq!(source, final_snapshot);
    assert!(!g.token_type_boxed());
    let (code, stack) = g.emit_compiletime_with_stack_plans();
    assert_eq!(stack["accumulators"], json!([]));
    let plans = stack["entries"].as_array().unwrap();
    let mut file: syn::File = syn::parse2(code).unwrap();
    let methods = file
        .items
        .iter_mut()
        .find_map(|item| {
            let Item::Impl(block) = item else { return None };
            block
                .items
                .iter()
                .any(|m| matches!(m, ImplItem::Fn(f) if f.sig.ident == "reduce_Pair_0"))
                .then_some(&mut block.items)
        })
        .unwrap();
    let find = |name: &str| {
        methods
            .iter()
            .find_map(|item| match item {
                ImplItem::Fn(f) if f.sig.ident == name => Some(f),
                _ => None,
            })
            .unwrap()
    };
    let pair = find("reduce_Pair_0");
    let digit = find("reduce_Digit_1");
    let bad_data = swap(pair, "", "swap_data");
    let bad_loc = swap(pair, "__rustylr_location_", "swap_locations");
    let bad_store = remove_guard(digit);
    let location = g.location_typename.to_string();
    assert_eq!(stack["location"], location);
    let term_type = result_type(find("__take__terminals"));
    let pair_type = result_type(find("__take__variant1"));
    // The originals come from the emitter. Decoding their generated
    // statements independently checks the lowering for this fixture.
    let decode = |f| decode_method(f, &term_type, &pair_type);
    assert_eq!(plans.len(), 2);
    assert_eq!(plans[0]["plan"], decode(pair));
    assert_eq!(plans[1]["plan"], decode(digit));
    let evidence = json!({
        "source": source, "terminals": terminals, "table": g.certificate_table_source()["states"],
        "reference": reference.certificate_table_source()["states"],
        "location": location, "plans": plans, "used": header["used"],
        "unguarded": decode(&bad_store),
        "swapped": decode(&bad_data), "misplaced": decode(&bad_loc),
    });
    methods.extend([bad_data, bad_loc, bad_store].map(ImplItem::Fn));
    fs::write(out.join("pair.rs"), quote!(#file).to_string()).unwrap();
    fs::write(out.join("pair.json"), evidence.to_string()).unwrap();
}
