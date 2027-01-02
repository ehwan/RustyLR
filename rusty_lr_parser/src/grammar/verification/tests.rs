use super::*;
use crate::grammar::tests::build_full;
use quote::quote;

#[test]
fn programmatic_grammar_requires_acknowledgement_and_cannot_replace_a_parsed_input() {
    let mut g = crate::grammar::tests::build_grammar_only(quote! {
        %tokentype char; %start S; S: 'a';
    });
    g.prepare_verification(true).unwrap();
    g.optimize(100);
    g.builder = g.create_builder().unwrap();
    g.build_grammar();
    drop(g.emit_compiletime());
    assert_eq!(
        g.verify_emission().unwrap().unwrap(),
        g.certificate_json().unwrap()
    );
    let err = g
        .verify_parsed_emission(None, Default::default())
        .unwrap_err();
    assert!(err.contains("Missing grammar input"), "{err}");

    // No bytes to write, so a broken pipe cannot mask a missing reply.
    #[cfg(unix)]
    assert!(
        run_verifier(Path::new("true"), false, "")
            .unwrap_err()
            .contains("did not confirm generation")
    );
}

// Collect the two independent lists actually sent to the verifier. Requiring
// an exact size prevents a disabled hook from satisfying a positive fixture.
fn witnesses<const N: usize>(g: &Grammar) -> ([Value; N], [Value; N]) {
    let (sites, runs) = g.ambiguities().unwrap();
    (sites.try_into().unwrap(), runs.try_into().unwrap())
}

fn replay(g: &Grammar, sites: &[Value], runs: &[Value]) -> Result<(), String> {
    check_fragments(&[g.table_fragment(), json!(["ambiguities", [sites, runs]])])
}

fn reject_replay(g: &Grammar, site: &Value, run: &Value) {
    let error = replay(g, std::slice::from_ref(site), std::slice::from_ref(run)).unwrap_err();
    assert!(error.contains("invalid ambiguity evidence"), "{error}");
}

#[test]
fn ambiguity_replays_the_held_token_before_the_fork() {
    let build = |precedence| {
        build_full(quote! {
            %optimize none; %tokentype char; %start E; #precedence
            E: E '-' E | 'n';
        })
    };
    let g = build(quote! {});
    let ([site], [run]) = witnesses(&g);
    // The atom before the second minus of n-n-n reduces on that minus.
    assert_eq!(run["history"].as_array().unwrap().last(), Some(&json!(1)));
    assert_eq!(site["b"], Value::Null);
    let corrupt = |edit: fn(&mut Value, &mut Value)| {
        let (mut p, mut w) = (site.clone(), run.clone());
        edit(&mut p, &mut w);
        reject_replay(&g, &p, &w);
    };
    corrupt(|_, w| {
        w["history"].as_array_mut().unwrap().pop();
    });
    corrupt(|p, _| p["state"] = json!(0));
    corrupt(|p, _| p["term"] = json!([2, 0]));
    corrupt(|_, w| w["start"] = json!(1));
    corrupt(|p, w| {
        w["right"] = w["left"].clone();
        p["b"] = p["a"].clone();
    });
    corrupt(|_, w| {
        for branch in ["left", "right"] {
            w[branch].as_array_mut().unwrap().pop();
        }
    });
    // A missing shift field must not decode as an explicit null.
    let mut missing = site.clone();
    missing.as_object_mut().unwrap().remove("b");
    assert!(
        replay(&g, &[missing], std::slice::from_ref(&run))
            .unwrap_err()
            .contains("missing certificate fields")
    );

    let pruned = build(quote! { %left '-'; });
    let ([], []) = witnesses(&pruned);
    reject_replay(&pruned, &site, &run);

    let _ = g.emit_compiletime();
    let records: Vec<Value> = serde_json::from_str(&g.verify_emission().unwrap().unwrap()).unwrap();
    let i = records.iter().position(|r| r[0] == "early").unwrap();
    assert_eq!(records[i + 1], json!(["ambiguities", [[site], [run]]]));
}

#[test]
fn ambiguity_checks_every_reported_pair_before_display_sampling() {
    let build = |priority| {
        build_full(quote! {
            %optimize none; %tokentype char; %start S;
            S: A 'b' | B 'b' | C 'b' | D 'b';
            A: 'p'; B: 'p' #priority; C: 'p'; D: 'p';
        })
    };
    let g = build(quote! {});
    let (sites, runs) = witnesses::<6>(&g);
    for (i, site) in sites.iter().enumerate() {
        assert!(!sites[..i].contains(site));
    }
    // A/C and B/C both accept pb. Neither can certify the other's site.
    assert_eq!(runs[1]["right"], runs[3]["right"]);
    assert_ne!(sites[1]["a"], sites[3]["a"]);
    reject_replay(&g, &sites[3], &runs[1]);
    reject_replay(&g, &sites[1], &runs[3]);
    assert!(replay(&g, &sites, &runs[..5]).is_err());
    assert!(replay(&g, &sites[..5], &runs).is_err());
    assert!(replay(&g, &[], &[]).is_err());
    let mut duplicates = (sites.clone(), runs.clone());
    duplicates.0[5] = sites[0].clone();
    duplicates.1[5] = runs[0].clone();
    assert!(replay(&g, &duplicates.0, &duplicates.1).is_err());

    let pruned = build(quote! { %dprec 1 });
    let ([], []) = witnesses(&pruned);
    reject_replay(&pruned, &sites[3], &runs[3]);
}

#[test]
fn ambiguity_shared_shift_records_one_run_pair_per_report() {
    let mut g = build_full(quote! {
        %optimize none; %tokentype char; %start S;
        S: A '+' 'x' | A '+' 'y' | 'p' '+' 'x' | 'p' '+' 'y';
        A: 'p';
    });
    let before = witnesses::<1>(&g);
    g.builder.confirmed_ambiguities = Some(Vec::new());
    g.build_grammar();
    // The second pass also probes each production behind the shift.
    assert_eq!(g.builder.confirmed_ambiguities.as_ref().unwrap().len(), 2);
    assert_eq!(witnesses::<1>(&g), before);
}

#[test]
#[should_panic(expected = "incomplete ambiguity evidence")]
fn ambiguity_missing_completion_cannot_skip_verification() {
    let mut g = build_full(quote! {
        %optimize none; %tokentype char; %start S;
        S: A | B; A: 'p'; B: 'p';
    });
    g.builder.ambiguity_evidence.as_mut().unwrap().runs.clear();
    g.verify_translation();
}

#[test]
fn ambiguity_completes_a_merge_on_one_common_suffix() {
    let g = build_full(quote! {
        %optimize none; %tokentype char; %start S;
        S: C 'x' 'y' | C 'x' 'y' 'y';
        C: A | B; A: 'p'; B: 'p';
    });
    let (sites, [run]) = witnesses::<1>(&g);
    // Only x is known at the merge. Both paths must continue to y and EOF.
    let mut longer = run.clone();
    let tokens = longer["tokens"].as_array_mut().unwrap();
    assert_eq!(tokens.len(), 3);
    tokens.push(tokens[2].clone());
    for branch in ["left", "right"] {
        let path = longer[branch].as_array_mut().unwrap();
        assert_eq!(path.split_off(path.len() - 2), [json!(0), Value::Null]);
        path.extend([Value::Null, json!(1), Value::Null]);
    }
    replay(&g, &sites, std::slice::from_ref(&longer)).unwrap();
    longer["left"] = run["left"].clone();
    reject_replay(&g, &sites[0], &longer); // pxy vs pxyy
}

#[test]
fn ambiguity_can_fork_on_eof_and_respects_suppression() {
    let build = |allow| {
        build_full(quote! {
            %tokentype char; %start Root; %start S; #allow
            Root: "other";
            S: A | B; A: 'p' 'q'; B: 'p' 'q';
        })
    };
    let g = build(quote! {});
    let ([site], [w]) = witnesses(&g);
    assert!(g.state_certificates.last().unwrap().input.len() > g.states.len());
    assert_eq!(w["start"], json!(1));
    assert_eq!(site["term"], json!([2, 0]));
    let suppressed = build(quote! { %allow reduce_reduce_conflict($); });
    let ([], []) = witnesses(&suppressed);
}

#[test]
fn rebuilding_keeps_the_first_empty_set_snapshot() {
    let mut g = crate::grammar::tests::build_grammar_only(quote! {
        %tokentype char; %start S; %optimize none;
        S: Middle+ | Middle* 'w' | 'a' Middle? | Middle Middle;
        Middle: Missing;
        Missing: [];
    });
    let _ = g.create_builder().unwrap();
    g.builder = g.create_builder().unwrap();
    g.build_grammar();
    let _ = g.emit_compiletime();
    let cert = g.verify_emission().unwrap().unwrap();
    let records: Vec<Value> = serde_json::from_str(&cert).unwrap();
    assert_eq!(records.iter().filter(|r| r[0] == "emptySets").count(), 1);
    assert_eq!(records[2][0], "emptySets");
    let rules = |source: &Value| {
        source["ir"]["nts"]
            .as_array()
            .unwrap()
            .iter()
            .find(|n| n["name"] == "S")
            .unwrap()["rules"]
            .as_array()
            .unwrap()
            .len()
    };
    assert_eq!(rules(&records[2][1]), 4);
    assert_eq!(rules(&records[3][1]["source"]), 2);
}

#[test]
fn tagged_stack_plans_require_both_plain_and_rewritten_list_consumers() {
    let g = build_full(quote! {
        %tokentype char; %location Span; %start S;
        S(usize): a='a' items='x'+ b='b' { consume(a, items, b, @a, @b) }
                | digits='z'+ { digits.len() };
    });
    let (_, report) = g.emit_compiletime_with_stack_plans();
    let entries = report["entries"].as_array().unwrap();
    assert_eq!(entries.len(), 2);
    // The element type and method resolution are checked by Rust. The
    // certified stack must use the selected projection, not assume usize.
    let count = &report["accumulators"][0][1];
    assert!(count.as_str().unwrap().contains("count :: Select"));
    assert_eq!(
        entries[1]["plan"]["data"][0]["bind"][1],
        json!([count, false])
    );
    let reject = |change: fn(&mut Value), reason: &str| {
        let mut changed = report.clone();
        change(&mut changed);
        let error = g.verify_stack_plans(&changed).unwrap_err();
        assert!(error.contains(reason), "{error}");
    };
    reject(
        |r| {
            r["entries"].as_array_mut().unwrap().remove(0);
        },
        "expected stack plan 0",
    );
    reject(
        |r| {
            r["entries"].as_array_mut().unwrap().pop();
        },
        "missing stack plan 1",
    );
    reject(
        |r| {
            r["entries"].as_array_mut().unwrap().swap(0, 1);
        },
        "expected stack plan 0",
    );
    reject(
        |r| r["entries"][0]["origins"] = json!([0, 1, 2]),
        "invalid stack plan 0",
    );
    reject(
        |r| r["entries"][0]["plan"]["data"][0]["bind"][0] = json!("a"),
        "invalid stack plan 0",
    );
    reject(
        |r| r["entries"][0]["plan"]["locations"][0]["bind"][0] = json!("__rustylr_location_a"),
        "invalid stack plan 0",
    );
    reject(
        |r| r["entries"][1]["plan"]["conditional"] = json!(true),
        "invalid stack plan 1",
    );
    reject(|r| r["accumulators"] = json!([]), "invalid stack plan 1");
    reject(
        |r| r["entries"][1]["plan"]["data"][0]["bind"][1] = json!(["usize", false]),
        "invalid stack plan 1",
    );
    reject(
        |r| r["accumulators"] = json!([[0, "usize"]]),
        "invalid accumulator",
    );
    reject(
        |r| r["accumulators"][0][1] = json!("u8"),
        "inconsistent accumulator type",
    );
    reject(
        |r| r["unexpected"] = json!(true),
        "unexpected or missing certificate fields",
    );
}

#[test]
fn counted_certificate_checks_the_region_and_emitted_cells() {
    let g = build_full(quote! {
        %tokentype u8;
        %start S;
        S(Vec<u8,$allocator>): xs=[b'0'-b'9']{2,128} b';'! {xs};
    });
    // Re-emission replaces both records, even if the caller keeps the grammar.
    let _ = g.emit_compiletime();
    let _ = g.emit_compiletime();
    let cert = g.verify_emission().unwrap().unwrap();
    let records: Vec<Value> = serde_json::from_str(&cert).unwrap();
    let i = records.len() - 2;
    assert_eq!(records[i][0], "counted");
    let verifier = find_verifier().unwrap();
    let bare = serde_json::to_string(&records[i + 1..]).unwrap();
    assert!(
        run_verifier(&verifier, true, &bare)
            .unwrap_err()
            .contains("requires a complete certificate")
    );
    let mut missing = records.clone();
    missing.remove(i);
    let text = serde_json::to_string(&missing).unwrap();
    assert!(
        run_verifier(&verifier, false, &text)
            .unwrap_err()
            .contains("missing counted")
    );
    let mut wrong = records.clone();
    wrong[i + 1][1]["packing"] = json!("shared");
    let text = serde_json::to_string(&wrong).unwrap();
    assert!(
        run_verifier(&verifier, false, &text)
            .unwrap_err()
            .contains("unexpected counted")
    );
    let corrupt = |edit: fn(&mut Value)| {
        let mut changed = records.clone();
        edit(&mut changed[i][1]);
        let text = serde_json::to_string(&changed).unwrap();
        let error = run_verifier(&verifier, false, &text).unwrap_err();
        assert!(error.contains("certificate rejected"), "{error}");
    };
    // These two altered bounds have the same number of projection rows.
    // Only the reference execution distinguishes the allowed lengths.
    corrupt(|p| p["fields"][0]["min"] = json!(3));
    corrupt(|p| p["fields"][0]["max"] = json!(127));
    corrupt(|p| p["fields"][0]["keep"] = json!(false));
    corrupt(|p| p["fields"][0]["entry"] = json!(0));
    corrupt(|p| p["fields"][0]["early"] = json!(0));
    corrupt(|p| p["fields"][0]["exit"] = json!(0));
    corrupt(|p| p["fields"][0]["failedReturns"] = json!([2]));
    corrupt(|p| p["image"][0] = Value::Null);
    corrupt(|p| p["actions"][0] = json!(42));
    corrupt(|p| p["gotos"][0] = json!(42));
    corrupt(|p| p["accepting"] = json!([]));
    corrupt(|p| p["count"] = json!(1));
}

#[test]
fn counted_certificate_replays_the_mandatory_shifts() {
    let g = build_full(quote! {
        %tokentype u8;
        %start S;
        S(Vec<u8,$allocator>): xs=[b'0'-b'9']{5,256} b';'! {xs};
    });
    let _ = g.emit_compiletime();
    let text = g.verify_emission().unwrap().unwrap();
    let mut records: Vec<Value> = serde_json::from_str(&text).unwrap();
    let i = records.len() - 2;
    let source = &records[i + 1][1]["source"]["states"];
    assert!(
        source
            .as_array()
            .unwrap()
            .iter()
            .any(|s| !s["chain"].is_null())
    );
    assert_eq!(records[i][0], "counted");
    // The altered lower bound still uses the same two projection rows.
    records[i][1]["fields"][0]["min"] = json!(4);
    let changed = serde_json::to_string(&records).unwrap();
    assert!(
        run_verifier(&find_verifier().unwrap(), false, &changed)
            .unwrap_err()
            .contains("counted field does not simulate LR execution")
    );
}

#[test]
fn counted_evidence_cannot_drop_a_failed_return() {
    let g = build_full(quote! {
        %tokentype u8;
        %start S;
        S: [b'0'-b'9']{2,128}! b':'! [b'0'-b'9']{2,128}! b';'!;
    });
    let _ = g.emit_compiletime();
    let cert = g.verify_emission().unwrap().unwrap();
    let mut records: Vec<Value> = serde_json::from_str(&cert).unwrap();
    let i = records.len() - 2;
    let failed = &mut records[i][1]["fields"][0]["failedReturns"];
    assert_eq!(failed.as_array().unwrap().len(), 1);
    *failed = json!([]);
    let text = serde_json::to_string(&records).unwrap();
    assert!(
        run_verifier(&find_verifier().unwrap(), false, &text)
            .unwrap_err()
            .contains("certificate rejected")
    );
}

fn recursive(options: proc_macro2::TokenStream) -> Grammar {
    // The two recursive contexts expose equivalent cycles. Other introduces
    // competing reductions, shift priority and a fold on a terminal shift.
    build_full(quote! {
        #options %tokentype char; %start S; %start Other;
        S : 'a' A 'x' | 'b' A 'y' | "null" | error '!';
        A : 'p' 'r' A | 'q';
        Other : B 't' | C 't' | 'd' 'k' 't' | 'f' 'e'!+? ';' | 'v'+ 'v';
        B : 'd' 'k';
        C : 'd' 'k';
    })
}

#[test]
fn each_certified_pass_shrinks_recursive_lr_tables() {
    let grammar = recursive(quote! {});
    let [prune, minimize, compress] = grammar.state_certificates.as_slice() else {
        panic!("missing optimizer certificate");
    };
    // Identity transformations are valid certificates, but each pass must
    // do real work here. Comparing just the two final sizes misses skips.
    assert!(prune.input.len() > minimize.input.len());
    assert!(minimize.input.len() > compress.input.len());
    assert!(compress.input.len() > grammar.states.len());
    syn::parse2::<syn::File>(grammar.emit_compiletime()).unwrap();
}

#[test]
fn disabled_optimizations_still_certify_reachability() {
    let mut grammar = recursive(quote! { %optimize none; });
    grammar.build_grammar();
    let [prune] = grammar.state_certificates.as_slice() else {
        panic!("expected just the current build's pruning certificate");
    };
    assert_eq!(prune.pass, StatePass::Prune);
}

#[test]
fn checked_sharing_keeps_the_one_priority_split_among_recursive_callers() {
    let contexts = ('a'..='p').map(|open| {
        let close = open.to_ascii_uppercase();
        quote!(#open r=R #close { r } |)
    });
    let body = "0123456789qrstuv".chars().enumerate().map(|(i, symbol)| {
        let value = (i + 1) as u8;
        quote!(#symbol r=R { r.wrapping_add(#value) } | #symbol {{ #value }})
    });
    let source = quote! {
        %tokentype char;
        %start S;
        S(u8): #(#contexts)*
            'a' A 'd' {{1}} | 'b' A 'e' {{2}} | 'a' B 'e' {{3}} | 'b' B 'd' {{4}};
        R(u8): #(#body)|*;
        A: 'c' %dprec 2;
        B: 'c' %dprec 1;
    };
    let eager = build_full(source.clone());
    assert_eq!(eager.states.len(), 334);
    assert!(eager.lookahead_guards.is_empty());
    assert_eq!(eager.state_certificates.len(), 3);

    // A separate conflict requires planning regardless of this quotient.
    // Only this driver can share all sixteen sets of terminal lookaheads.
    let source = quote! {
        %start Other;
        #source
        Other: X '!' | Y '!';
        X: 'w';
        Y: 'w';
    };
    let checked = build_full(source.clone());
    let [_, _, merge, compress] = checked.state_certificates.as_slice() else {
        panic!("missing checked lookahead merge");
    };
    assert_eq!(merge.pass, StatePass::Merge);
    assert_eq!(merge.input.len(), 340);
    assert_eq!(compress.input.len(), 100);
    assert_eq!(checked.states.len(), 100);
    assert_eq!(checked.lookahead_guards.len(), 256);
    let explanation = checked.explain_optimization();
    assert!(explanation.contains("340 -> 100 states after chain compression"));
    assert!(explanation.contains("256 terminal cells under existing planning"));
    // A legacy source must receive exactly the same partition and guards.
    let legacy = build_full(quote! { %lalr; #source });
    assert_eq!(legacy.states.len(), checked.states.len());
    assert_eq!(legacy.lookahead_guards, checked.lookahead_guards);
    assert_eq!(legacy.explain_optimization(), explanation);
}

#[test]
fn reject_incomplete_or_wrong_images_and_inconsistent_class_members() {
    let mut grammar = recursive(quote! {});
    let [prune, minimize, compress] = grammar.state_certificates.as_mut_slice() else {
        panic!("missing optimizer certificate");
    };
    let removed = prune.image.iter().position(Option::is_none).unwrap();
    prune.image[removed] = Some(head(1));
    prune.check(&minimize.input).unwrap_err();

    let i = (1..minimize.image.len())
        .find(|&i| minimize.image[..i].contains(&minimize.image[i]))
        .unwrap();
    // Agreeing on a representative cannot excuse changing another class member.
    minimize.input[i].reduce_map.push((Term::Error, vec![0]));
    minimize.check(&compress.input).unwrap_err();
    minimize.input[i].reduce_map.pop();
    minimize.check(&compress.input).unwrap();

    let offset = compress
        .image
        .iter()
        .position(|p| p.unwrap().offset > 0)
        .unwrap();
    for (idx, wrong) in [
        (0, Some(head(1))),
        (1, Some(head(0))),
        (1, Some(head(grammar.states.len()))),
        (1, None),
        (offset, Some(head(compress.image[offset].unwrap().state))),
    ] {
        let original = std::mem::replace(&mut compress.image[idx], wrong);
        compress.check(&grammar.states).unwrap_err();
        compress.image[idx] = original;
    }
    compress.image.pop();
    compress.check(&grammar.states).unwrap_err();
}

// Also generate a fresh witness from the corrupted output. This exercises
// the generation path even when a stale witness alone would catch the edit.
fn reject(certificate: &StateCertificate, output: &[Row], edit: impl FnOnce(&mut Vec<Row>)) {
    let mut corrupt = output.to_vec();
    edit(&mut corrupt);
    certificate.check(&corrupt).unwrap_err();
    StateCertificate {
        pass: certificate.pass,
        input: certificate.input.clone(),
        image: propose_image(&certificate.input, &corrupt),
    }
    .check(&corrupt)
    .unwrap_err();
}

#[test]
fn reject_changed_decoded_actions_and_targets() {
    let grammar = recursive(quote! {});
    let [_, minimize, compress] = grammar.state_certificates.as_slice() else {
        panic!("missing optimizer certificate");
    };
    let rows = &compress.input;
    let mut seen_conflict = false;
    let mut seen_preference = false;
    let mut seen_fold = false;
    for (i, row) in rows.iter().enumerate() {
        let mutate = |edit: &dyn Fn(&mut Row)| reject(minimize, rows, |out| edit(&mut out[i]));
        for (k, (_, edge)) in row.shift_goto_map_term.iter().enumerate() {
            mutate(&|r| r.shift_goto_map_term[k].1.push ^= true);
            mutate(&|r| r.shift_goto_map_term[k].1.state = rows.len());
            mutate(&|r| r.shift_goto_map_term[k].0 = Term::Terminal(usize::MAX));
            mutate(&|r| {
                r.shift_goto_map_term.remove(k);
            });
            if edge.fold != FoldAction::None {
                seen_fold = true;
                mutate(&|r| r.shift_goto_map_term[k].1.fold = FoldAction::None);
            }
        }
        for k in 0..row.shift_goto_map_nonterm.len() {
            mutate(&|r| r.shift_goto_map_nonterm[k].1.state = rows.len());
            mutate(&|r| r.shift_goto_map_nonterm[k].1.push ^= true);
            mutate(&|r| r.shift_goto_map_nonterm[k].0 = usize::MAX);
        }
        for (k, (_, rules)) in row.reduce_map.iter().enumerate() {
            mutate(&|r| r.reduce_map[k].1.push(rules[0]));
            if rules.len() > 1 {
                seen_conflict = true;
                mutate(&|r| r.reduce_map[k].1.swap(0, 1));
            }
        }
        if !row.shift_first_terms.is_empty() {
            seen_preference = true;
            mutate(&|r| r.shift_first_terms.clear());
        }
    }
    assert!(seen_conflict && seen_preference && seen_fold);

    reject(compress, &grammar.states, |out| out.push(out[0].clone()));
    for (j, row) in grammar.states.iter().enumerate() {
        let Some(chain) = &row.chain else { continue };
        let mutate =
            |edit: &dyn Fn(&mut Row)| reject(compress, &grammar.states, |out| edit(&mut out[j]));
        for k in 0..chain.steps.len() {
            mutate(&|r| r.chain.as_mut().unwrap().steps[k].1 ^= true);
            mutate(&|r| r.chain.as_mut().unwrap().steps[k].0 = Term::Error);
        }
        mutate(&|r| r.chain.as_mut().unwrap().target = grammar.states.len());
        mutate(&|r| r.chain.as_mut().unwrap().steps.clear());
        mutate(&|r| r.reduce_map.push((Term::Eof, vec![0])));
    }
}

#[test]
fn cyclic_chains_split_at_the_cursor_limit_and_exclude_start_targets() {
    use rusty_lr_core::parser::state::IntermediateChain;

    let row = |term, target| Row {
        shift_goto_map_term: vec![(term, IntermediateShift::new(target, false))],
        shift_goto_map_nonterm: vec![],
        reduce_map: vec![],
        shift_first_terms: vec![],
        chain: None,
        ruleset: vec![],
    };
    let term = Term::Terminal(0);
    let mut input = vec![row(Term::VirtualStart(0), 1), row(term, 2), row(term, 1)];
    let mut output = input[..2].to_vec();
    output[1].shift_goto_map_term.clear();
    output[1].chain = Some(IntermediateChain {
        steps: vec![(term, false); 2],
        target: 1,
    });
    let error = StateCertificate {
        pass: StatePass::Compress,
        input: input.clone(),
        image: propose_image(&input, &output),
    }
    .check(&output)
    .unwrap_err();
    assert!(error.contains("virtual start"), "{error}");

    // Let the cycle start after the entry state and span one more row than
    // the largest chain representable with a u16 cursor.
    let limit = usize::from(u16::MAX);
    input.pop();
    input.extend((0..limit).map(|i| row(term, i + 3)));
    input.push(row(term, 2));
    let output = Grammar::compress_linear_shift_chains(input.clone());
    assert_eq!(output[2].chain.as_ref().unwrap().steps.len(), limit);
    let certificate = StateCertificate {
        pass: StatePass::Compress,
        image: propose_image(&input, &output),
        input,
    };
    certificate.check(&output).unwrap();
}

#[test]
fn reject_consistent_omissions_from_both_action_summaries() {
    use crate::grammar::tests::build_grammar_only;

    fn check(pair: &Value) -> Result<(), String> {
        check_fragments(&[json!(["values", pair])])
    }

    let g = build_grammar_only(quote! {
        %tokentype char; %start Root;
        Root((char,char)): x='a' y='b' { (x, y) };
        Locations(_): r#word='a' 'b' { (@word, $2, @2) };
        Named(_): r#word='a' { (word, r#word) };
        Field(usize): xs='a'+ len='b' { xs.len() };
        Count(usize): xs='a'+ { let n = xs.len(); let k = n + 1; k };
        Shadow(char): x='a' { let r#x = 'b'; x };
        Qualified(Expr): Expr='a' x='b' y='c' { Expr::Add(x, y) };
        Call(char): x='a' { check(x)? };
        Local(char): x='a' { let y = crate::check(x)?; y };
        Branch(char): x='a' { if x == 'a' { return Err("bad"); } x };
        Opaque(char): x='a' { user_macro!(x) };
        Parent(()): 'a' { let _loc = @$; () };
        Marker(&'static str): 'a' { "x ? if return" };
        Special((char,)): allocator='a' { (allocator,) };
        Pair(_): 'a' 'b';
    });
    let original = values::Requirements::capture(&g).payload(&g);
    check(&original).unwrap();
    let reject = |name: &str, edit: fn(&mut Value)| {
        let mut pair = original.clone();
        let i = g.nonterminals_index[name];
        // Mutate both endpoints. A comparison of their summaries alone
        // cannot detect a missing read, position or execution requirement.
        for snapshot in pair.as_array_mut().unwrap() {
            edit(&mut snapshot["ir"]["nts"][i]["rules"][0]);
        }
        let error = check(&pair).unwrap_err();
        assert!(error.contains("inconsistent action"), "{name}: {error}");
    };
    reject("Root", |p| {
        p["inputs"] = json!([0]);
        p["reads"] = json!(["x"]);
    });
    reject("Locations", |p| {
        p["reads"] = json!(["__rustylr_data_1", "__rustylr_location_1"]);
    });
    reject("Named", |p| {
        p["inputs"] = json!([]);
        p["reads"] = json!([]);
    });
    for name in ["Count", "Local"] {
        reject(name, |p| {
            p["inputs"] = json!([]);
            p["reads"] = json!([]);
        });
    }
    reject("Field", |p| {
        p["inputs"] = json!([0, 1]);
        p["reads"] = json!(["len", "xs"]);
    });
    reject("Qualified", |p| {
        p["inputs"] = json!([1]);
        p["reads"] = json!(["x"]);
    });
    for rule in ["Call", "Local", "Branch", "Opaque", "Special"] {
        reject(rule, |p| {
            p["required"] = json!(false);
            p["action"] = json!(p["action"].as_str().unwrap().replace(", false)", ", true)"));
        });
    }
    reject("Opaque", |p| p["inputs"] = json!([]));
    reject("Opaque", |p| p["required"] = json!(false));
    reject("Pair", |p| p["inputs"] = json!([1, 0]));
    reject("Pair", |p| {
        p["inputs"] = json!([1, 0]);
        p["action"] = json!("Tuple([1, 0])");
    });
    reject("Pair", |p| {
        p["inputs"] = json!([1, 1]);
        p["action"] = json!("Tuple([1, 1])");
    });
}

#[test]
fn reject_erasing_observable_values_or_a_fallible_action() {
    use crate::grammar::tests::build_grammar_only;
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start Root; %error &'static str;
        %merge A { lhs }; %merge B { rhs };
        Root(char): Forward B! Check!;
        Forward(char): A;
        A(char): 'a';
        B(char): 'b';
        Check(char): ch='k' '!' { if ch == 'k' { return Err("rejected"); } ch };
    });
    let required = values::Requirements::capture(&g);
    g.optimize(0);
    required.check(&g).unwrap();

    for name in ["Root", "Forward", "A", "B"] {
        let id = g.nonterminals_index[name];
        let ty = g.nonterminals[id].ruletype.take();
        required.check(&g).unwrap_err();
        g.nonterminals[id].ruletype = ty;
    }
    g.merges.get_mut("A").unwrap().local_only = true;
    required.check(&g).unwrap_err();
    g.merges.get_mut("A").unwrap().local_only = false;
    for c in ['a', 'b', 'k'] {
        let class = g.terminal_class_id[g.get_terminal_index_from_char(c)];
        g.terminal_classes[class].data_used = false;
        required.check(&g).unwrap_err();
        g.terminal_classes[class].data_used = true;
    }
    let id = g.nonterminals_index["Check"];
    assert!(g.nonterminals[id].ruletype.is_none());
    g.nonterminals[id].rules[0].reduce_action = None;
    required.check(&g).unwrap_err();
}

#[test]
fn reject_losing_effects_or_reordering_inlined_steps_per_occurrence() {
    use crate::grammar::tests::build_grammar_only;
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start Root;
        Root((char, bool)) : 'k'! Item | 'd' Item! { ('!', false) };
        Item((char, bool)) : c=Record { (c, true) };
        Record(char) : ch='a' { validate(ch)?; ch };
    });
    g.optimize(10);
    let required = values::Requirements::capture(&g);
    required.check(&g).unwrap();
    let root = g.nonterminals_index["Root"];
    g.nonterminals[root].rules[0].tokens[1]
        .reduce_action_chains
        .reverse();
    required.check(&g).unwrap_err();
    g.nonterminals[root].rules[0].tokens[1]
        .reduce_action_chains
        .reverse();
    g.nonterminals[root].rules[1].tokens[1]
        .reduce_action_chains
        .clear();
    required.check(&g).unwrap_err();
}

#[test]
fn retained_pure_actions_need_their_original_inputs() {
    use crate::grammar::tests::build_grammar_only;
    use crate::nonterminal_info::ReduceAction;
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start S;
        S: Unused!;
        Unused(char): 'x' 'y'!;
    });
    let required = values::Requirements::capture(&g);
    // Keep the entire otherwise removable computation.
    for class in &mut g.terminal_classes {
        class.data_used = true;
    }
    required.check(&g).unwrap();
    let x = g.terminal_class_id[g.get_terminal_index_from_char('x')];
    g.terminal_classes[x].data_used = false;
    required.check(&g).unwrap_err();
    g.terminal_classes[x].data_used = true;
    let id = g.nonterminals_index["Unused"];
    let rule = &mut g.nonterminals[id].rules[0];
    assert!(matches!(
        rule.reduce_action,
        Some(ReduceAction::Identity(0))
    ));
    rule.reduce_action = Some(ReduceAction::Identity(1));
    required.check(&g).unwrap_err();
    g.nonterminals[id].rules[0].reduce_action = None;
    required.check(&g).unwrap_err();
}

#[test]
fn reject_swapping_same_typed_inputs_or_changing_a_merge() {
    use crate::grammar::tests::build_grammar_only;
    let mut g = build_grammar_only(quote! {
        %tokentype char; %start S;
        %merge E { lhs };
        S(i32): a=E b=E { a - b };
        E(i32): 'x' { 1 };
    });
    g.optimize(0);
    let required = values::Requirements::capture(&g);
    required.check(&g).unwrap();
    let s = g.nonterminals_index["S"];
    let swap = |g: &mut Grammar| {
        let (left, right) = g.nonterminals[s].rules[0].tokens.split_at_mut(1);
        std::mem::swap(&mut left[0].mapto, &mut right[0].mapto);
    };
    swap(&mut g);
    required.check(&g).unwrap_err();
    swap(&mut g);
    g.merges.get_mut("E").unwrap().action = quote! {rhs};
    required.check(&g).unwrap_err();
}
