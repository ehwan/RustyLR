//! Sample active Rust stacks at input boundaries. No instrumentation of reductions.
macro_rules! parser {
    ($name:ident) => {
        mod $name {
            include!(concat!(stringify!($name), ".rs"));
        }
    };
}

parser!(left);
parser!(right);
parser!(eof);
parser!(slope);
parser!(nested);
parser!(forks);
parser!(replay);
parser!(multiple);
parser!(chain);
parser!(fold);
parser!(field);
parser!(tree8);

fn main() {
    // The runtime leaves state zero implicit.
    let mut l = left::SContext::new();
    let mut r = right::SContext::new();
    let mut s = slope::SContext::new();
    let mut n = nested::SContext::new();
    for i in 1..=32 {
        l.feed('x').unwrap();
        r.feed('x').unwrap();
        s.feed('x').unwrap();
        n.feed('x').unwrap();
        assert_eq!(l.state_stack().count(), 1 + i.min(2));
        assert_eq!(r.state_stack().count(), 1 + i);
        assert_eq!(s.state_stack().count(), 1 + 2 * i);
        assert_eq!(n.state_stack().count(), 1 + 4 * i);
    }
    println!(
        "after 32 x tokens, left {} right {} nested {}",
        l.state_stack().count(),
        r.state_stack().count(),
        n.state_stack().count()
    );
    l.accept().unwrap();
    r.accept().unwrap();
    s.parse("z").unwrap();
    assert!(n.clone().accept().is_err());
    n.parse("z").unwrap();
    eof::SContext::new().parse("").unwrap();
    eof::SContext::new().parse("xxx").unwrap();
    tree8::SContext::new().parse("x").unwrap();

    let mut f = forks::SContext::new();
    for i in 1..=12 {
        f.feed('x').unwrap();
        assert_eq!(f.state_stack().count(), 1 + i.min(2));
        assert_eq!(f.checkpoint_count(), i - 1);
    }
    let checkpoints = f.checkpoint_count();
    let results = f.accept_all().unwrap().map(Result::unwrap).count();
    assert_eq!(results, 1 << 12);
    println!("after 12 x tokens, {checkpoints} checkpoints, {results} results at EOF");

    // One early fork remains live while R reduces on the left. Debug exposes
    // the replay length at this revision. Its text is not a stable API.
    let mut pending = replay::SContext::new();
    pending.feed('p').unwrap();
    for i in 1..=128 {
        pending.feed('d').unwrap();
        assert_eq!(pending.state_stack().count(), 2 + i.min(2));
        assert_eq!(pending.checkpoint_count(), 1);
        if matches!(i, 1 | 16 | 128) {
            let debug = format!("{pending:?}");
            assert!(debug.contains(&format!("buffered_inputs: {i},")), "{debug}");
        }
    }
    pending.clone().parse("x").unwrap();
    pending.parse("y").unwrap();

    for size in [1, 17, 128] {
        let shared = format!("3{}p{}", "a".repeat(size), "d".repeat(size));
        for last in ["x", "y"] {
            let input = format!("{shared}{last}");
            multiple::SContext::new().parse(input.as_str()).unwrap();
        }
    }
    let mut c = chain::SContext::new();
    c.feed_many("x".repeat(128).chars()).unwrap();
    assert_eq!(c.state_stack().count(), 129);
    c.parse(";").unwrap();
    fold::SContext::new().parse("x,x,x;").unwrap();
    fold::SContext::new().parse(";").unwrap();

    let mut field = field::SContext::new();
    for i in 1..=128 {
        field.feed(b'7').unwrap();
        assert_eq!(field.state_stack().count(), 2);
        assert_eq!(field.can_feed(&b';'), i >= 2);
    }
    assert_eq!(
        field.clone().feed(b'7').unwrap_err().input_index(),
        Some(128)
    );
    assert_eq!(field.parse(b";".as_slice()).unwrap(), [b'7'; 128]);
}
