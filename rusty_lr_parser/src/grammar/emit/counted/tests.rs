use crate::grammar::tests::build_full;
use quote::quote;

// Ordinary direct tables unpack serialized rows. A counted table embeds
// its compact action and goto arrays directly, without the original rows.
fn embeds_compact_rows(code: &str) -> bool {
    code.contains("const DIRECT :") && !code.contains("const __ROWS")
}

#[test]
fn a_counted_row_is_shared_across_list_iterations() {
    let g = build_full(quote! {
        %tokentype u8;
        %start S;
        S: R+!;
        R(Vec<u8,$allocator>): xs=[b'0'-b'9']{2,128} b';'! {xs};
    });
    let p = g.counted_plan().unwrap();
    assert!(p.count < g.states.len() / 2);
    let first = &p.fields[0];
    assert_eq!((first.min, first.max), (2, 128));
    assert_ne!(first.early, first.open);
    assert!(p.fields.iter().all(|f| f.open == first.open));
    let report = g.explain_optimization();
    let bytes = p.actions.len() * 4 + p.gotos.len() * 2;
    assert!(report.contains(&format!("Packed lookup bytes       {bytes} ")));
    assert!(report.contains(&format!(
        "Counted repetition        {} -> {} rows",
        g.states.len(),
        p.count
    )));
    syn::parse2::<syn::File>(g.emit_compiletime()).unwrap();
}

#[test]
fn a_user_goto_in_a_private_row_prevents_projection() {
    let mut g = build_full(quote! {
        %tokentype u8;
        %start S;
        S(Vec<u8, $allocator>): xs=[b'0'-b'9']{2,128} b';'! {xs};
    });
    // An unused goto leaves the simulated actions untouched but is still
    // observable in the list of expected nonterminals.
    let plan = g.counted_plan().unwrap();
    let user = g.nonterminals_index["S"];
    let row = g
        .states
        .iter_mut()
        .zip(&plan.image)
        .find(|(r, image)| image.is_none() && !r.shift_goto_map_nonterm.is_empty())
        .unwrap()
        .0;
    let gotos = &mut row.shift_goto_map_nonterm;
    gotos.push((user, gotos[0].1));
    gotos.sort_by_key(|e| e.0);
    assert!(g.counted_plan().is_none());
}

#[test]
fn counted_fields_keep_real_delimiters_distinct_and_respect_eof_sharing() {
    let fields = quote! {
        %tokentype char;
        %start S;
        R: 'x'{2,128}! ';' R | 'x'{2,128}! ';'
         | 'y'{2,32}! ',' R | 'y'{2,32}! ',';
    };
    // An eager driver must keep the two real delimiter sets distinct.
    let eager = build_full(quote! {
        #fields
        S: 'a' R! 'd' | 'b' R! 'e';
    });
    assert_eq!(eager.lookahead_savings, 0);
    assert!(eager.lookahead_guards.is_empty());
    assert!(
        !eager
            .emit_compiletime()
            .to_string()
            .contains("PLAN_REDUCTIONS")
    );

    // EOF already has a planner. Keep that quotient on the ordinary
    // driver until the counted projection can check both transformations.
    let g = build_full(quote! {
        #fields
        S: 'a' R! 'd' | 'b' R! 'd' | 'b' R!;
    });
    assert!(g.lookahead_savings > 0);
    assert!(g.lookahead_guards.is_empty());
    assert!(g.counted_plan().is_none());
    assert!(!embeds_compact_rows(&g.emit_compiletime().to_string()));
}

#[test]
fn only_closed_delimited_regions_change_drivers() {
    for body in [
        quote! { %optimize none; S: 'x'{2,128}! ';'; },
        quote! { %optimize size; S: 'x'{2,128}! ';'; },
        quote! { %optimize speed; S: 'x'{0,128}! ';'; },
        quote! { %optimize speed; S: $sep('x'{2,128}, ',', +)! ';'; },
        quote! { %location core::ops::Range<usize>; S: 'x'{2,128}! ';'; },
        quote! { %location rusty_lr::DefaultLocation; S: 'x'{2,128}! ';'; },
        quote! { %moduleprefix crate::runtime; S: 'x'{2,128}! ';'; },
        quote! { S: 'x'{2,128}! ';' | error ';'; },
        quote! { S: 'x'{2,128}! 'x'+!; },
        quote! { S: 'x'{2,128}?! 'x'{1,16}!; },
        quote! { S: 'x'{2,128}! ';' | 'y'+!; },
        quote! { S: 'y'+! 'x'{2,128}! ';'; },
        quote! { S: 'a' 'b' 'c' 'x'{5,256}! ';'; },
        quote! { S: 'x'{128}! ';'; },
        quote! { S: 'x'*! ';'; },
        quote! { S: $sep('x', ',', +, trailing)! ';'; },
        quote! { %start T; S: 'x'{2,128}! ';'; T: 'y'; },
        quote! { S(Vec<char,$allocator>): xs=Item{2,128} ';'! {xs};
        Item(char): t='x' { t.to_ascii_uppercase() }; },
    ] {
        let g = build_full(quote! { %tokentype char; %start S; #body });
        assert!(g.counted_plan().is_none(), "{body}");
        assert!(
            !embeds_compact_rows(&g.emit_compiletime().to_string()),
            "{body}"
        );
    }
}

#[test]
fn initial_uniform_chains_are_private_to_the_counter() {
    let g = build_full(quote! {
        %tokentype u8;
        %start S;
        S(Vec<u8,$allocator>): xs=[b'0'-b'9']{5,256} b';'! {xs};
    });
    let plan = g.counted_plan().unwrap();
    assert!(g.states.iter().any(|s| s.chain.is_some()));
    for (state, q) in g.states.iter().zip(&plan.image) {
        if state.chain.is_some() {
            assert_eq!(*q, None);
        }
    }
    assert_eq!((plan.fields[0].min, plan.fields[0].max), (5, 256));
    assert!(plan.count < g.states.len() / 2);
    let code = g.emit_compiletime();
    assert!(embeds_compact_rows(&code.to_string()));
    assert!(!code.to_string().contains("const CHAINS"));
    syn::parse2::<syn::File>(code).unwrap();
}

#[test]
fn distinct_fields_keep_distinct_bounds_and_continuations() {
    let g = build_full(quote! {
        %tokentype u8;
        %start S;
        S: (b'A'! [b'a'-b'z']{2,20}! b'.'! [b'0'-b'9']{1,16}! b';'!)+!;
    });
    let p = g.counted_plan().unwrap();
    assert!(
        p.fields
            .iter()
            .any(|f| f.min == 1 && f.max == 16 && f.early == f.open)
    );
    assert!(
        p.fields
            .iter()
            .any(|f| f.min == 2 && f.max == 20 && f.early != f.open)
    );
    syn::parse2::<syn::File>(g.emit_compiletime()).unwrap();
}
