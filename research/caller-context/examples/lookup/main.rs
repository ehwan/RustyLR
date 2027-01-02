//! Replay deterministic, successful traces. Timing ends at the resolved
//! word, before dispatch or any operation on the semantic stack.
mod trace;
use caller_context::{Address, Control, Image, Source, Sparse};
use rusty_lr_bench::{inputs, parsers::*};
use rusty_lr_core::parser::{Parser, table::DirectTables};
use std::{env, fs, hint::black_box, path::Path, time::Instant};
use trace::{Probe, Record};

struct Tables {
    direct: DirectTables,
    control: Control,
    image: Image,
    sparse: Sparse,
    factored: Sparse,
}

impl Tables {
    fn load<P: Parser>(dir: &Path, name: &str) -> Self {
        let path = dir.join(format!("benchmark_grammars_{name}.json"));
        let source = Source::from_certificate(&fs::read(path).unwrap()).unwrap();
        let (control, image) = source.encode().unwrap();
        let (sparse, factored) = source.check(&control, &image);
        // The raw direct table is only an additional reference on these
        // conflict-free parsers. Its rule and fold tags differ from ours.
        assert!(!P::HAS_CONFLICTS && !P::ERROR_USED);
        let direct = P::DIRECT.unwrap();
        assert_eq!(source.width(), direct.width);
        assert_eq!(source.nonterms, direct.goto_width);
        assert_eq!(source.states() * direct.width, direct.actions.len());
        for q in 0..source.states() {
            for k in 0..direct.width {
                let word = direct.actions[q * direct.width + k];
                let pos = (q as u16, 0);
                if word == 0 {
                    assert_eq!(control.action_word(pos.0, k), 0);
                    continue;
                }
                let a = image.action(pos, k).unwrap();
                if word >> 31 == 1 {
                    assert_eq!(a.rules, &[word as u16 & 4095]);
                    assert!(a.shift.is_none());
                } else {
                    assert_eq!(a.shift, Some(((word as u16 & 32767, 0), word & 32768 != 0)));
                    let [kind, rule, extra] = a.fold.map(u32::from);
                    let tag = (word >> 16) as usize;
                    let fold = if tag == 1 { 0 } else { direct.folds[tag - 1] };
                    assert_eq!(kind << 24 | extra << 16 | rule, fold);
                }
            }
            for k in 0..direct.goto_width {
                let word = direct
                    .gotos
                    .get(q * direct.goto_width + k)
                    .copied()
                    .unwrap_or(0);
                let expected = (word != 0).then_some(((word & 32767, 0), word & 32768 != 0));
                assert_eq!(image.goto((q as u16, 0), k), expected);
            }
        }
        Self {
            direct,
            control,
            image,
            sparse,
            factored,
        }
    }
}

type Query = (u32, u16);

// In dependent replay, the previous answer recovers the next address. This
// serializes the same requests without building a second parsing engine.
fn prepare<const DEP: bool>(trace: &[Query], get: impl Fn(u32, usize) -> u32) -> Vec<Query> {
    let mut previous = 0;
    trace
        .iter()
        .map(|&(arg, k)| {
            let input = if DEP { arg ^ previous } else { arg };
            let word = get(arg, k as usize);
            previous = word ^ word.rotate_left(16);
            (input, k)
        })
        .collect()
}

#[inline(never)]
fn replay<const DEP: bool>(trace: &[Query], get: impl Fn(u32, usize) -> u32) -> u32 {
    let mut sum = 0u32;
    let mut previous = 0;
    for &(input, key) in trace {
        let arg = if DEP { input ^ previous } else { input };
        let word = get(arg, key as usize);
        previous = word ^ word.rotate_left(16);
        sum = sum.wrapping_add(word);
    }
    sum
}

fn measure<const GOTO: bool, const DEP: bool>(t: &Tables, name: &str, probes: &[Probe]) {
    let op = if GOTO { "goto" } else { "action" };
    let mode = if DEP { "dependent" } else { "independent" };
    // Optional counter mode runs one isolated replay. Subtract the counts of
    // two processes with different repeat counts to remove setup and checks.
    let counter = env::args().nth(2);
    let selected = format!("{name}/{op}/{mode}");
    if counter.as_ref().is_some_and(|case| *case != selected) {
        return;
    }
    let ids: Vec<_> = probes
        .iter()
        .filter(|p| p.goto == GOTO)
        .map(|p| (u32::from(p.state), p.key))
        .collect();
    let pairs: Vec<_> = ids
        .iter()
        .map(|&(q, key)| (u32::from(t.image.address(q as u16).unwrap().0), key))
        .collect();
    let direct = |q: u32, k: usize| {
        if GOTO {
            u32::from(
                t.direct
                    .gotos
                    .get(q as usize * t.direct.goto_width + k)
                    .copied()
                    .unwrap_or(0),
            )
        } else {
            t.direct.actions[q as usize * t.direct.width + k]
        }
    };
    let plain = |q: u32, k| {
        if GOTO {
            u32::from(t.control.goto_word(q as u16, k))
        } else {
            t.control.action_word(q as u16, k)
        }
    };
    let lookup = |addr, k| {
        if GOTO {
            u32::from(t.image.goto_word(addr, k))
        } else {
            t.image.action_word(addr, k)
        }
    };
    let mapped = |q: u32, k| {
        t.image
            .physical_word(lookup(t.image.address(q as u16).unwrap(), k))
    };
    let ready = |arg: u32, k| lookup(Address(arg as u16), k);
    let sparse = |q: u32, k: usize| t.sparse.word::<GOTO>(q as u16, k as u16);
    let factored = |addr, k: usize| t.factored.resolved::<GOTO>(&t.image, addr, k as u16);
    let sparse_mapped = |q: u32, k| {
        t.image
            .physical_word(factored(t.image.address(q as u16).unwrap(), k))
    };
    let sparse_ready = |arg: u32, k| factored(Address(arg as u16), k);
    let add = |q: u32, k: usize| q.wrapping_add(k as u32);
    let baseline = prepare::<DEP>(&ids, add);
    let raw = prepare::<DEP>(&ids, direct);
    let original = prepare::<DEP>(&ids, plain);
    let paired = prepare::<DEP>(&pairs, ready);
    let shared = pairs
        .iter()
        .filter(|(v, _)| {
            let (block, _) = t.image.parts(Address(*v as u16));
            t.image.members(block as usize).len() > 1
        })
        .count();
    let chains = pairs
        .iter()
        .filter(|(v, _)| t.image.is_chain(Address(*v as u16)))
        .count();
    for (&(q, k), &(a, _)) in ids.iter().zip(&pairs) {
        let word = ready(a, k as usize);
        assert_eq!(word, sparse_ready(a, k as usize));
        assert_eq!(t.image.physical_word(word), plain(q, k as usize));
    }
    let check = replay::<false>(&ids, plain);
    assert_eq!(check, replay::<DEP>(&original, plain));
    assert_eq!(check, replay::<DEP>(&original, mapped));
    let native = replay::<false>(&pairs, ready);
    assert_eq!(native, replay::<DEP>(&paired, ready));
    assert_eq!(check, replay::<DEP>(&original, sparse));
    assert_eq!(check, replay::<DEP>(&original, sparse_mapped));
    assert_eq!(native, replay::<DEP>(&paired, sparse_ready));
    assert_eq!(replay::<false>(&ids, add), replay::<DEP>(&baseline, add));
    assert_eq!(replay::<false>(&ids, direct), replay::<DEP>(&raw, direct));

    let run = |i: usize| {
        black_box(match i {
            0 => replay::<DEP>(black_box(&raw), direct),
            1 => replay::<DEP>(black_box(&original), plain),
            2 => replay::<DEP>(black_box(&original), mapped),
            3 => replay::<DEP>(black_box(&paired), ready),
            4 => replay::<DEP>(black_box(&original), sparse),
            5 => replay::<DEP>(black_box(&original), sparse_mapped),
            6 => replay::<DEP>(black_box(&paired), sparse_ready),
            _ => replay::<DEP>(black_box(&baseline), add),
        });
    };
    const ARMS: usize = 8;
    if counter.is_some() {
        let arm: usize = env::args().nth(3).unwrap().parse().unwrap();
        let runs: usize = env::args().nth(4).unwrap().parse().unwrap();
        assert!(arm < ARMS && runs > 0);
        for _ in 0..runs {
            run(arm);
        }
        std::process::exit(0);
    }
    let repeats = 65536usize.div_ceil(ids.len());
    let mut samples = [const { Vec::new() }; ARMS];
    // One warmup rotation, then six rotations alternating both directions.
    for round in 0..7 * ARMS {
        for slot in 0..ARMS {
            let i = (round
                + if round / ARMS % 2 == 0 {
                    slot
                } else {
                    ARMS - 1 - slot
                })
                % ARMS;
            let start = Instant::now();
            for _ in 0..repeats {
                run(i);
            }
            let elapsed = start.elapsed().as_nanos();
            if round >= ARMS {
                samples[i].push(elapsed);
            }
        }
    }
    let times = samples.map(|mut v| {
        v.sort_unstable();
        let mid = v.len() / 2;
        (v[mid - 1] + v[mid]) as f64 / (2 * repeats * ids.len()) as f64
    });
    println!(
        "{name}\t{op}\t{mode}\t{}\t{shared}\t{chains}\t{}",
        ids.len(),
        times.map(|n| format!("{n:.4}")).join("\t")
    );
}

fn main() {
    let dir = env::args_os().nth(1).expect("certificate directory");
    println!(
        "input\toperation\tmode\tprobes\tshared\tchains\tdirect\tplain\tmapped\taddress\tsparse\tsparse_mapped\tsparse_address\tadd"
    );
    macro_rules! grammar {
        ($module:ident, $start:ident, $inputs:ident) => {{
            type Original = $module::$start;
            type Logged = <Original as Record>::Context;
            let tables = Tables::load::<$module::Parser>(Path::new(&dir), stringify!($module));
            for case in inputs::$inputs() {
                let input = || case.data.iter().copied();
                let expected = Original::new().parse(input()).unwrap();
                assert_eq!(Logged::new().parse(input()).unwrap(), expected);
                let probes = trace::take();
                let all = Logged::new()
                    .parse_all(input())
                    .unwrap()
                    .map(Result::unwrap)
                    .collect::<Vec<_>>();
                assert_eq!(all, [expected]);
                assert_eq!(trace::take(), probes);
                let name = format!("{}/{}", stringify!($module), case.name);
                measure::<false, false>(&tables, &name, &probes);
                measure::<false, true>(&tables, &name, &probes);
                measure::<true, false>(&tables, &name, &probes);
                measure::<true, true>(&tables, &name, &probes);
            }
        }};
    }
    grammar!(large_dsl_sparse, ScriptDfsContext, large_dsl_sparse_inputs);
    grammar!(json, JsonDfsContext, json_inputs);
    grammar!(calc_u8, ExprDfsContext, calc_u8_inputs);
    grammar!(calc_range_loc, ExprDfsContext, calc_range_loc_inputs);
    assert!(env::args_os().nth(2).is_none(), "unknown counter case");
}
