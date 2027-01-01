// The verification script supplies the benchmark's tokenization and digest
// helpers. Run each ordering in a separate process with the same generated C
// parser. A shift/reduce preference changes no targets or reduction rules.
use ast::parser_lr_expanded as c;
use rusty_lr::parser::{table::TermAction, terminalclass::TerminalClass};

fn policy(base: &'static c::Tables) -> &'static c::Tables {
    static TABLE: std::sync::OnceLock<c::Tables> = std::sync::OnceLock::new();
    TABLE.get_or_init(|| {
        let mut table = base.clone();
        let row = &mut table.actions.terms;
        assert!(row.keys.is_empty() && row.spans.len() == table.states.len());
        // Pinned to this C grammar and table layout. Fail on stale cell IDs.
        let (start, first, len) = row.spans[149];
        let column = c::TerminalClasses::ident.to_usize();
        let offset = column.checked_sub(first as usize).unwrap();
        assert!(offset < len as usize);
        let mut values = row.values.to_vec();
        let cell = values[start as usize + offset].as_mut().unwrap();
        let TermAction::ShiftThenReduce(shift, rules) = cell else {
            panic!("Expected a shift/reduce conflict on ident")
        };
        assert_eq!(&**rules, &[196]);
        if std::env::args().nth(1).as_deref() == Some("reduce") {
            *cell = TermAction::ReduceThenShift(*shift, *rules);
        }
        // One action array lives for the duration of this verification process.
        row.values = values.leak();
        table
    })
}

fn attempts(profile: rusty_lr::profile::Profile) -> usize {
    assert!(profile.rejected.is_empty());
    for (site, work) in &profile.sites {
        assert_eq!((site.state, site.input_index), (149, 1));
        assert_eq!(work.example.map(|r| r.rule), Some(196));
    }
    profile.sites.values().map(|w| w.replayed).sum()
}

fn main() {
    for input in std::env::args().skip(2) {
        let tokens = c_tokens(&input);
        let classes = tokens
            .iter()
            .map(|t| c::TerminalClasses::from_term(t).as_str())
            .collect::<Vec<_>>();
        println!("INPUT {}", classes.join(" "));
        let (first, profile) = rusty_lr::profile::measure(|| {
            c::translation_unitContext::new()
                .parse(tokens.clone())
                .unwrap()
        });
        println!("FIRST {} {:016x}", attempts(profile), digest(&first));
        let (hashes, profile) = rusty_lr::profile::measure(|| {
            let all = c::translation_unitContext::new()
                .parse_all(tokens.clone())
                .unwrap();
            all.map(|a| digest(&a.unwrap())).collect::<Vec<_>>()
        });
        assert_eq!(hashes[0], digest(&first));
        println!(
            "ALL {} {}",
            attempts(profile),
            hashes
                .iter()
                .map(|h| format!("{h:016x}"))
                .collect::<Vec<_>>()
                .join(" ")
        );

        // Changing input boundaries must preserve the ordered results.
        for cut in 0..=tokens.len() {
            let mut ctx = c::translation_unitContext::new();
            ctx.feed_many(tokens[..cut].to_vec()).unwrap();
            let tail = tokens[cut..].to_vec();
            assert_eq!(digest(&ctx.clone().parse(tail.clone()).unwrap()), hashes[0]);
            let split: Vec<_> = ctx
                .parse_all(tail)
                .unwrap()
                .map(|a| digest(&a.unwrap()))
                .collect();
            assert_eq!(split, hashes);
        }
    }
}
