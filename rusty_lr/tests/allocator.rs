#![cfg(feature = "derive")]
use rusty_lr::parser::{AllocationError, ErrorKind, Failure, Report};
use std::alloc::{AllocError, Allocator, Layout};
use std::cell::Cell;
use std::ptr::NonNull;

thread_local! {
    static COUNT:Cell<usize>=const{Cell::new(0)};
    static REFUSE:Cell<usize>=const{Cell::new(0)};
    static LIVE:Cell<usize>=const{Cell::new(0)};
}

#[derive(Debug, Clone, Copy, Eq, PartialEq)]
pub struct Budget(usize);

// SAFETY: successful allocations use System with the supplied layout.
// The per-thread counter changes only whether a request is permitted.
unsafe impl Allocator for Budget {
    fn allocate(&self, l: Layout) -> Result<NonNull<[u8]>, AllocError> {
        assert_eq!(self.0, 47);
        COUNT.set(COUNT.get() + 1);
        if REFUSE.get() == COUNT.get() {
            return Err(AllocError);
        }
        let p = Allocator::allocate(&System, l)?;
        LIVE.set(LIVE.get() + 1);
        Ok(p)
    }
    unsafe fn deallocate(&self, p: NonNull<u8>, l: Layout) {
        LIVE.set(LIVE.get() - 1);
        unsafe { Allocator::deallocate(&System, p, l) }
    }
}

mod ast {

    #[derive(Debug, Clone)]
    pub struct Ast<A: std::alloc::Allocator> {
        pub items: Vec<char, A>,
    }
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %start Counted;
        Counted(Vec<char, $allocator>): 'x'{2,4};
        S(Ast<$allocator>): items='x'+ {
            let items: Vec<_, $allocator> = items;
            let _: &$allocator = items.allocator();
            let _: $allocator = allocator;
            Ast{items}
        };
    }
}
mod ambiguous {
    rusty_lr::lr1! {
        %tokentype char;
        %allow shift_reduce_conflict('+');
        %start S;
        S(u32): Expr { Expr };
        Expr(box u32): a=Expr '+' b=Expr { a+b } | 'x' {{1}};
    }
}

fn inject(mut run: impl FnMut() -> Result<(), AllocationError>) {
    COUNT.set(0);
    REFUSE.set(0);
    run().unwrap();
    assert_eq!(LIVE.get(), 0);
    let n = COUNT.get();
    eprintln!("custom allocator requests checked: {n}");
    assert!(n > 0);
    for i in 1..=n {
        COUNT.set(0);
        REFUSE.set(i);
        let result = run();
        REFUSE.set(0);
        assert_eq!(result, Err(AllocationError), "request {i} of {n}");
        assert_eq!(LIVE.get(), 0, "request {i} of {n}");
    }
}
fn failure<E>(e: Failure<E>) -> AllocationError {
    match e {
        Failure::Allocation(e) => e,
        _ => panic!("unexpected syntax error"),
    }
}

#[cfg(feature = "witness")]
#[test]
fn witness_allocations_follow_the_search_failure_contract() {
    use rusty_lr::parser::nondeterministic::WitnessError;
    inject(|| {
        let mut ctx = ambiguous::SContext::try_new_in(Budget(47))?;
        let mut answers = ctx
            .parse_all_with_witness("x+x+x+x")
            .map_err(|err| match err {
                WitnessError::Parse(e) => failure(e),
                _ => panic!("unsupported witness"),
            })?;
        let mut paths = Vec::new();
        while let Some(answer) = answers.next() {
            if answer.is_err() {
                assert!(answers.next().is_none());
            }
            let answer = answer?;
            assert_eq!(answer.value, 4);
            assert_eq!(*answer.witness.slots.allocator(), Budget(47));
            paths.push(answer.witness.slots);
        }
        paths.sort();
        paths.dedup();
        assert_eq!(paths.len(), 5);
        Ok(())
    });
}

#[test]
fn constructor_choice_only_affects_initial_allocation() {
    // A conflict grammar reserves its node pool before allocating the stacks.
    let handle = Budget(47);
    REFUSE.set(COUNT.get() + 1);
    let failed = ambiguous::SContext::try_new_in(&handle);
    REFUSE.set(0);
    assert!(matches!(failed, Err(AllocationError)));
    assert_eq!(LIVE.get(), 0);

    for mut ctx in [
        ambiguous::SContext::new_in(&handle),
        ambiguous::SContext::try_new_in(&handle).unwrap(),
    ] {
        REFUSE.set(COUNT.get() + 1);
        let result = ctx.parse("x+x+x");
        REFUSE.set(0);
        assert!(matches!(result, Err(Failure::Allocation(AllocationError))));
        assert!(ctx.is_invalid());
        ctx.reset();
        assert_eq!(ctx.parse("x+x+x").unwrap(), 3);
    }
    assert_eq!(LIVE.get(), 0);
}

#[test]
fn generated_list_returns_its_allocator() {
    inject(|| {
        let mut ctx = ast::SContext::try_new_in(Budget(47))?;
        let ast = ctx.parse("xxxxxxxxxxxxxxxxxxxxx").map_err(failure)?;
        drop(ctx);
        assert_eq!(ast.items.len(), 21);
        assert_eq!(*ast.items.allocator(), Budget(47));
        let mut counted = ast::CountedContext::try_new_in(Budget(47))?;
        let items = counted.parse("xxxx").map_err(failure)?;
        assert_eq!(items.as_slice(), &['x'; 4]);
        assert_eq!(*items.allocator(), Budget(47));
        Ok(())
    });
}

mod pending {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S(Vec<u8, $allocator>): v=[b'0'-b'9']{5,256} b';'! {v};
    }
}

#[test]
fn copied_prefix_allocates_the_completed_list_in_its_own_context() {
    inject(|| {
        let mut original = pending::SContext::try_new_in(Budget(47))?;
        original.feed_many(b"123").map_err(failure)?;
        let mut copy = original.try_clone()?;
        let left = original.parse(b"45;").map_err(failure)?;
        let right = copy.parse(b"6789;").map_err(failure)?;
        assert_eq!(left.as_slice(), b"12345");
        assert_eq!(right.as_slice(), b"1236789");
        assert_eq!(*left.allocator(), Budget(47));
        assert_eq!(*right.allocator(), Budget(47));
        Ok(())
    });
}

mod field {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S(Vec<u8, $allocator>): v=[b'0'-b'9']{2,128} b';'! { v };
    }
}

#[test]
fn counted_field_uses_the_context_allocator() {
    // A cloned short list must retain the allocator of its context.
    inject(|| {
        let mut ctx = field::SContext::try_new_in(Budget(47))?;
        ctx.feed_many(b"3241".as_slice()).map_err(failure)?;
        let mut copy = ctx.try_clone()?;
        copy.feed(b';').map_err(failure)?;
        let value = copy.accept().map_err(failure)?;
        assert_eq!(*value.allocator(), Budget(47));
        assert_eq!(value.as_slice(), b"3241");
        Ok(())
    });
    inject(|| {
        let mut ctx = field::SContext::try_new_in(Budget(47))?;
        ctx.feed_many([b'2'; 63]).map_err(failure)?;
        let mut copy = ctx.try_clone()?;
        copy.feed_many([b'7'; 65]).map_err(failure)?;
        copy.feed(b';').map_err(failure)?;
        let value = copy.accept().map_err(failure)?;
        assert_eq!(*value.allocator(), Budget(47));
        assert_eq!(value.len(), 128);
        ctx.feed(b';').map_err(failure)?;
        assert_eq!(ctx.accept().map_err(failure)?.len(), 63);
        Ok(())
    });
}

#[test]
fn lazy_all_or_error() {
    let mut late = 0;
    inject(|| {
        let mut ctx = ambiguous::SContext::try_new_in(Budget(47))?;
        let mut results = match ctx.parse_all("x+x+x+x+x") {
            Ok(iter) => iter,
            Err(e) => {
                assert!(ctx.is_invalid());
                ctx.try_reset()?;
                assert_eq!(ctx.parse("x").unwrap(), 1);
                return Err(failure(e));
            }
        };
        drop(ctx);
        let mut n = 0;
        while let Some(value) = results.next() {
            match value {
                Ok(5) => n += 1,
                Err(e) => {
                    assert!(n > 0);
                    assert!(results.next().is_none());
                    late += 1;
                    return Err(e);
                }
                _ => panic!(),
            }
        }
        assert_eq!(n, 14);
        Ok(())
    });
    assert!(late > 0);
    eprintln!("failures observed after yielding the first result: {late}");
}

#[test]
fn report_propagates_late_allocation_failure() {
    fn collect() -> Result<(), Report<ambiguous::ParseError<Budget>>> {
        let mut ctx = ambiguous::SContext::try_new_in(Budget(47))?;
        let mut results = ctx.parse_all("x+x+x+x+x")?;
        assert_eq!(results.next().unwrap()?, 5);
        REFUSE.set(COUNT.get() + 1);
        for item in results {
            item?;
        }
        Ok(())
    }
    let report = collect().unwrap_err();
    REFUSE.set(0);
    assert_eq!(report.to_string(), "parser allocation failed");
    assert_eq!(report.0.kind(), ErrorKind::Allocation);
    assert_eq!(report.0.input_index(), None);
    assert!(report.0.location().is_none() && report.0.term().is_none());
    assert_eq!(report.0.action_errors().count(), 0);
    assert_eq!(LIVE.get(), 0);
}

use std::alloc::{GlobalAlloc, System};
struct Monitor;
#[global_allocator]
static GLOBAL: Monitor = Monitor;
thread_local! {
    static RELEASED:Cell<usize>=const{Cell::new(0)};
    static DIRECT:Cell<usize>=const{Cell::new(0)};
    static REFUSE_GLOBAL:Cell<usize>=const{Cell::new(0)};
    static TRACK:Cell<bool>=const{Cell::new(false)};
}
unsafe impl GlobalAlloc for Monitor {
    unsafe fn alloc(&self, layout: Layout) -> *mut u8 {
        if TRACK.get() {
            DIRECT.set(DIRECT.get() + 1);
            if DIRECT.get() == REFUSE_GLOBAL.get() {
                return std::ptr::null_mut();
            }
        }
        unsafe { System.alloc(layout) }
    }
    unsafe fn dealloc(&self, p: *mut u8, layout: Layout) {
        if layout.size() >= 1024 * 1024 {
            RELEASED.set(RELEASED.get() + layout.size());
        }
        unsafe { System.dealloc(p, layout) }
    }
}

mod recovery {
    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %start S;
        %merge S {let _: $allocator=allocator;lhs + rhs};
        %allow reduce_reduce_conflict('b');
        S(u32): A 'b' error ';' { A } | B 'b' error ';' { B } | B 'b' 'c' { B };
        A(u32): 'a' {{1}};
        B(u32): 'a' {{2}};
    }
}
mod columns {
    rusty_lr::lr1! {
        %optimize speed;
        %tokentype char;
        %start S;
        %left '+';
        S([usize;16]): a=S '+' b=S { [a[0]+b[0];16] }
            | '(' S ')' {S}
            | 'x' {[1;16]};
    }
}
#[test]
fn recovery_and_merge() {
    inject(|| {
        let mut ctx = recovery::SContext::try_new_in(Budget(47))?;
        let n = ctx.parse("ab!;").map_err(failure)?;
        assert_eq!(n, 3);
        Ok(())
    });
}

mod recursive_merge {
    rusty_lr::lr1! {
        %tokentype char;
        %start E;
        %merge E { lhs + rhs };
        %allow shift_reduce_conflict('+');
        E(usize): left=E '+' right=E { left * right } | 'x' {{ 1 }};
    }
}

#[test]
fn nested_merge_checkpoint_storage_is_fallible() {
    inject(|| {
        let mut ctx = recursive_merge::EContext::try_new_in(Budget(47))?;
        match ctx.parse("x+x+x+x+x") {
            Ok(count) => assert_eq!(count, 14),
            Err(err) => {
                let error = failure(err);
                assert!(ctx.is_invalid());
                ctx.try_reset()?;
                assert_eq!(ctx.parse("x").unwrap(), 1);
                return Err(error);
            }
        }
        Ok(())
    });
}

#[test]
fn expected_does_not_change_search() {
    inject(|| {
        let mut ctx = recovery::SContext::try_new_in(Budget(47))?;
        ctx.feed_many("ab").map_err(failure)?;
        ctx.try_debug_check()?;
        let (terms, nonterms) = ctx.try_expected_token()?;
        assert_eq!(*terms.allocator(), Budget(47));
        assert_eq!(*nonterms.allocator(), Budget(47));
        assert!(ctx.try_can_feed(&'c')?);
        let _ = ctx.try_can_accept()?;
        let _ = ctx.try_can_panic()?;
        assert_eq!(ctx.parse("c").map_err(failure)?, 2);
        Ok(())
    });
}
#[test]
fn typed_restore() {
    use rusty_lr::parser::semantic_value::SemanticValue;
    assert!(columns::Data::TYPED_STACK);
    let text = "x+(".repeat(40) + "x" + &")".repeat(40);
    inject(|| {
        let mut ctx = columns::SContext::try_new_in(Budget(47))?;
        for t in text.chars() {
            ctx.feed(t).map_err(failure)?;
        }
        assert_eq!(ctx.accept().map_err(failure)?[0], 41);
        ctx.try_reset()?;
        assert_eq!(ctx.parse(text.as_str()).map_err(failure)?[0], 41);
        Ok(())
    });
}

#[test]
fn probe_global() {
    TRACK.set(true);
    DIRECT.set(0);
    let direct = ast::SContext::new_in(Budget(47)).parse("xxxxxxxxxxxx");
    drop(direct.unwrap());
    let mut ctx = ambiguous::SContext::new_in(Budget(47));
    let all = ctx.parse_all("x+x+x+x+x").unwrap();
    assert_eq!(all.map(Result::unwrap).count(), 14);
    drop(ctx);
    let mut ctx = recovery::SContext::new_in(Budget(47));
    ctx.feed_many("ab").unwrap();
    ctx.debug_check();
    drop(ctx.expected_token());
    ctx.parse("!;").unwrap();
    drop(ctx);
    TRACK.set(false);
    assert_eq!(
        DIRECT.get(),
        0,
        "an allocation bypassed the context allocator"
    );
    assert_eq!(LIVE.get(), 0);
}

#[test]
fn snapshot_partial_columns() {
    inject(|| {
        let mut ctx = columns::SContext::try_new_in(Budget(47))?;
        for ch in "x+(x+".chars() {
            ctx.feed(ch).map_err(failure)?;
        }
        let mut copy = ctx.try_clone()?;
        assert_eq!(copy.parse("x)").map_err(failure)?[0], 3);
        assert_eq!(ctx.parse("x+x)").map_err(failure)?[0], 4);
        Ok(())
    });
}

mod pair {
    rusty_lr::lr1! {
        %optimize none;
        %tokentype char;
        %start S;
        %error u8;
        %allow reduce_reduce_conflict('b');
        S(u8): first=A 'b' { first } | second=B 'b' { second };
        A(u8): a=['a' 'x'] {if a=='x' { return Err(1);} 1};
        B(u8): a=['a' 'x'] {if a=='x' { return Err(2);} 2};
    }
}

#[test]
fn competing_reductions_and_explicit_discard() {
    inject(|| {
        let mut ctx = pair::SContext::try_new_in(Budget(47))?;
        ctx.feed('a').map_err(failure)?;
        ctx.feed('b').map_err(failure)?;
        ctx.try_debug_check()?;
        assert_eq!(ctx.checkpoint_count(), 1);
        let mut snapshot = ctx.try_clone()?;
        assert!(snapshot.try_discard_branch()?);
        assert_eq!(snapshot.accept().map_err(failure)?, 2);
        let mut results = ctx.accept_all().map_err(failure)?;
        assert_eq!(results.next().unwrap()?, 1);
        assert_eq!(results.next().unwrap()?, 2);
        assert!(results.next().is_none());
        Ok(())
    });
    let mut ctx = pair::SContext::new_in(Budget(47));
    let err = ctx.parse("xb").unwrap_err().into_syntax().unwrap();
    let errors: Vec<_> = err
        .branch_errors
        .iter()
        .map(|e| *e.reduce_action_error().unwrap())
        .collect();
    assert_eq!(errors, [1, 2]);
}

mod global {
    rusty_lr::lr1! {
        %tokentype char;
        %allow shift_reduce_conflict('+');
        %start S;
        S(u32): Expr { Expr };
        Expr(box u32): a=Expr '+' b=Expr { a+b } | 'x' {{1}};
    }
}

// Exercise the actual default Global implementation. An infallible
// allocation inside the tested operation would abort this test binary.
#[test]
fn global_refusal_reaches_existing_result() {
    fn run() -> Result<(), AllocationError> {
        let mut ctx = global::SContext::try_new()?;
        let mut count = 0;
        for result in ctx.parse_all("x+x+x+x+x").map_err(failure)? {
            assert_eq!(result?, 5);
            count += 1;
        }
        assert_eq!(count, 14);
        Ok(())
    }
    let track = |i| {
        DIRECT.set(0);
        REFUSE_GLOBAL.set(i);
        TRACK.set(true);
        let result = run();
        TRACK.set(false);
        REFUSE_GLOBAL.set(0);
        result
    };
    track(0).unwrap();
    let total = DIRECT.get();
    eprintln!("Global requests checked: {total}");
    assert!(total > 0);
    for i in 1..=total {
        assert_eq!(
            track(i),
            Err(AllocationError),
            "global request {i} of {total}"
        );
    }
}

mod custom {
    use super::{AllocationError, Allocator};
    use rusty_lr::parser::allocation::{TryBranchClone, copy_list};

    #[derive(Debug)]
    pub struct Value<A: Allocator>(pub Vec<char, A>);
    impl<A: Allocator> Clone for Value<A> {
        fn clone(&self) -> Self {
            panic!("unexpected infallible copy")
        }
    }
    impl<A: Allocator + Copy> TryBranchClone for Value<A> {
        fn try_branch_clone(&self) -> Result<Self, AllocationError> {
            Ok(Self(copy_list(&self.0, |v| Ok(*v))?))
        }
    }
    rusty_lr::lr1! {
        %tokentype box char;
        %start S;
        %optimize none;
        S(usize): v=Values '!' { v.0.len() };
        Values(box Value<$allocator>): vs='x'+ { Value(vs) };
    }
}
#[test]
fn boxed_token_and_custom_snapshot() {
    inject(|| {
        let mut ctx = custom::SContext::try_new_in(Budget(47))?;
        ctx.feed_many("xxxx!").map_err(failure)?;
        let mut copy = ctx.try_clone()?;
        assert_eq!(copy.accept().map_err(failure)?, 4);
        assert_eq!(ctx.accept().map_err(failure)?, 4);
        Ok(())
    });
}
mod right {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %error u8;
        S(usize): c=['x' '!'] tail=S {
            if c=='!' { return Err(99);}
            tail+1
        } | 'x' {{1}};
    }
}

#[test]
fn repeated_eof_reports_original_rejection_and_resets() {
    let input = "x".repeat(1000);
    let mut ctx = right::SContext::new_in(Budget(47));
    let err = ctx
        .parse(format!("{}!{}", "x".repeat(765), "x".repeat(234)).as_str())
        .unwrap_err()
        .into_syntax()
        .unwrap();
    assert_eq!(err.input_index, 1000);
    assert_eq!(err.branch_errors[0].reduce_action_error(), Some(&99));
    ctx.reset();
    assert_eq!(ctx.parse(input.as_str()).unwrap(), 1000);
}

#[cfg(feature = "tree")]
#[test]
fn deeply_nested_trees_need_no_drop_allocation() {
    let input = "x".repeat(10_000);
    let mut ctx = right::SContext::new_in(Budget(47));
    ctx.feed_many(input.as_str()).unwrap();
    let value = ctx.accept().unwrap();
    assert_eq!(value, 10_000);
    drop(ctx);
    assert_eq!(LIVE.get(), 0);
}

#[test]
fn failed_query_and_snapshot_preserve_the_search() {
    let mut ctx = recovery::SContext::new_in(Budget(47));
    ctx.feed_many("ab").unwrap();
    let checkpoints = ctx.checkpoint_count();
    REFUSE.set(COUNT.get() + 1);
    assert!(matches!(ctx.try_expected_token(), Err(AllocationError)));
    REFUSE.set(COUNT.get() + 1);
    assert!(matches!(ctx.try_clone(), Err(AllocationError)));
    REFUSE.set(0);
    assert_eq!(ctx.checkpoint_count(), checkpoints);
    ctx.debug_check();
    assert!(ctx.can_feed(&'c'));
    assert_eq!(ctx.parse("c").unwrap(), 2);
}

#[test]
fn diagnostic_allocation_failure_stops_the_parse() {
    inject(|| {
        let mut ctx = ast::SContext::try_new_in(Budget(47))?;
        match ctx.parse("!") {
            Err(Failure::Syntax(error)) => {
                assert_eq!(error.input_index, 0);
                assert_eq!(*error.branch_errors.allocator(), Budget(47));
                let terms = error.expected.unwrap();
                assert_eq!(*terms.allocator(), Budget(47));
                assert_eq!(terms.len(), 1);
                Ok(())
            }
            Err(Failure::Allocation(error)) => {
                assert!(ctx.is_invalid());
                ctx.try_reset()?;
                ctx.try_debug_check()?;
                assert_eq!(ctx.parse("x").unwrap().items.as_slice(), &['x']);
                Err(error)
            }
            Ok(_) => panic!("expected rejection"),
        }
    });
}

#[test]
fn failed_recovery_and_eof_diagnostics_are_fallible() {
    for eof in [false, true] {
        inject(|| {
            let mut ctx = recovery::SContext::try_new_in(Budget(47))?;
            ctx.feed('a').map_err(failure)?;
            // Neither branch can unwind before the required 'b'.
            let result = if eof {
                ctx.accept().map(drop)
            } else {
                ctx.feed('!')
            };
            assert!(ctx.is_invalid());
            match result.unwrap_err() {
                Failure::Syntax(err) => {
                    assert_eq!(err.input_index, 1);
                    assert!(err.expected_token_str().unwrap().eq(["'b'"]));
                    assert_eq!(*err.expected.unwrap().allocator(), Budget(47));
                    Ok(())
                }
                Failure::Allocation(error) => {
                    ctx.try_reset()?;
                    ctx.try_debug_check()?;
                    assert_eq!(ctx.parse("abc").unwrap(), 2);
                    Err(error)
                }
            }
        });
    }
}

#[test]
fn expected_tokens_allocate_only_for_diagnostics() {
    mod shift {
        rusty_lr::lr1! {
            %tokentype char;
            %start S;
            S: 'x' 'y';
        }
    }
    // No semantic list or AST allocations on the successful shift.
    let mut ctx = shift::SContext::with_stack_capacity_in(16, Budget(47));
    COUNT.set(0);
    ctx.feed('x').unwrap();
    assert_eq!(COUNT.get(), 0);
    ctx.reset();
    COUNT.set(0);
    let err = ctx.feed('!').unwrap_err().into_syntax().unwrap();
    // A shift-only row needs one vector each for branches and terminals.
    assert_eq!(COUNT.get(), 2);
    assert_eq!(err.expected_tokens().unwrap().len(), 1);
    assert_eq!(err.expected_token_str().unwrap().count(), 1);
    assert_eq!(COUNT.get(), 2);
}

#[test]
fn identical_grammar_with_different_handles() {
    let mut ordinary: ast::SContext = ast::SContext::new();
    let default: ast::Ast<std::alloc::Global> = ordinary.parse("xxx").unwrap();
    let _: &Vec<char> = &default.items;
    let handle = Budget(47);
    let mut local = ast::SContext::new_in(&handle);
    let borrowed: ast::Ast<&Budget> = local.parse("xxx").unwrap();
    drop(local);
    assert!(std::ptr::eq(*borrowed.items.allocator(), &handle));
    let mut system = ast::SContext::with_stack_capacity_in(16, System);
    let result: ast::Ast<System> = system.parse("xxx").unwrap();
    assert_eq!(default.items, borrowed.items);
    assert_eq!(default.items, result.items);
    let erased: &dyn Allocator = &handle;
    let mut generic = ast::SContext::new_in(erased);
    assert_eq!(generic.parse("xxx").unwrap().items, default.items);
}

#[test]
fn typed_column_storage_for_global_and_borrowed() {
    use rusty_lr::parser::semantic_value::SemanticValue;
    assert!(columns::Data::TYPED_STACK);
    assert!(columns::__Data::<&Budget>::TYPED_STACK);
    let handle = Budget(47);
    let mut standard = columns::SContext::new();
    let mut borrowed = columns::SContext::new_in(&handle);
    for token in "x+(x+".chars() {
        standard.feed(token).unwrap();
        borrowed.feed(token).unwrap();
    }
    let mut snapshot = borrowed.try_clone().unwrap();
    assert_eq!(standard.parse("x)").unwrap(), borrowed.parse("x)").unwrap());
    assert_eq!(snapshot.parse("x+x)").unwrap()[0], 4);
}

#[test]
fn borrowed_handle_survives_reset_and_detached_iteration() {
    let handle = Budget(47);
    inject(|| {
        let mut ctx: ambiguous::SContext<&Budget> = ambiguous::SContext::try_new_in(&handle)?;
        let mut iter = ctx.parse_all("x+x+x+x+x").map_err(failure)?;
        assert_eq!(iter.next().unwrap()?, 5);
        ctx.try_reset()?;
        assert!(std::ptr::eq(ctx.allocator(), &handle));
        ctx.feed('x').map_err(failure)?;
        assert_eq!(ctx.accept().map_err(failure)?, 1);
        drop(ctx);
        let mut count = 1;
        for result in iter {
            assert_eq!(result?, 5);
            count += 1;
        }
        assert_eq!(count, 14);
        Ok(())
    });
}
mod borrowed_box {
    #[derive(Clone)]
    pub struct Both<A: std::alloc::Allocator> {
        pub letters: Vec<char, A>,
        pub other: Box<u8, A>,
    }
    rusty_lr::lr1! {
        %tokentype char;
        %start Root;
        Root(Both<$allocator>): letters='x'+ {
            let other=Box::new_in(7,allocator);
            Both{letters,other}
        };
    }
}
#[test]
fn explicit_box_and_generated_list_share_the_handle() {
    let handle = Budget(47);
    let mut ctx = borrowed_box::RootContext::new_in(&handle);
    let both = ctx.parse("xx").unwrap();
    drop(ctx);
    assert!(std::ptr::eq(*both.letters.allocator(), &handle));
    assert!(std::ptr::eq(*Box::allocator(&both.other), &handle));
    assert_eq!(*both.other, 7);
    drop(both);
    assert_eq!(LIVE.get(), 0);
}

mod state {
    rusty_lr::lr1! {
        %tokentype char;
        %start Root;
        Root(Vec<char,$allocator>): letters='x'+ { letters };
    }
}
#[test]
fn returned_repetition_keeps_its_allocator() {
    let handle = Budget(47);
    let mut ctx = state::RootContext::new_in(&handle);
    let chars = ctx.parse("xxx").unwrap();
    drop(ctx);
    assert_eq!(chars, ['x'; 3]);
    assert!(std::ptr::eq(*chars.allocator(), &handle));
    drop(chars);
    assert_eq!(LIVE.get(), 0);
}

#[test]
fn fallible_global_constructors_report_refused_reservations() {
    // This conflict grammar always allocates a fresh node pool.
    for build in [global::SContext::try_new, || {
        global::SContext::try_with_stack_capacity(64)
    }] {
        DIRECT.set(0);
        REFUSE_GLOBAL.set(1);
        TRACK.set(true);
        let result = build();
        TRACK.set(false);
        REFUSE_GLOBAL.set(0);
        assert!(matches!(result, Err(AllocationError)));
    }
}

#[test]
fn explicit_global_bypasses_the_implicit_stack_cache() {
    let mut warm: ast::SContext = ast::SContext::with_stack_capacity(32);
    assert_eq!(warm.parse("x").unwrap().items, ['x']);
    drop(warm);

    // Even if the previous context left a spare, an explicit handle must
    // allocate its own stack and report a refused reservation.
    DIRECT.set(0);
    REFUSE_GLOBAL.set(1);
    TRACK.set(true);
    let result = ast::SContext::try_with_stack_capacity_in(32, std::alloc::Global);
    TRACK.set(false);
    REFUSE_GLOBAL.set(0);
    assert!(matches!(result, Err(AllocationError)));

    let mut next: ast::SContext = ast::SContext::new();
    assert_eq!(next.parse("xx").unwrap().items, ['x', 'x']);
}

#[test]
#[should_panic(expected = "capacity overflow")]
fn stack_capacity_overflow_panics() {
    let _ = ast::SContext::with_stack_capacity(usize::MAX);
}

#[test]
#[should_panic(expected = "capacity overflow")]
fn stack_capacity_overflow_panics_with_explicit_allocator() {
    let _: ast::SContext<System> = ast::SContext::with_stack_capacity_in(usize::MAX, System);
}

#[test]
fn capacity_overflow_returns_the_same_error_with_both_allocators() {
    assert!(matches!(
        ast::SContext::try_with_stack_capacity(usize::MAX),
        Err(AllocationError)
    ));
    let handle = Budget(47);
    assert!(matches!(
        ast::SContext::try_with_stack_capacity_in(usize::MAX, &handle),
        Err(AllocationError)
    ));
    assert_eq!(LIVE.get(), 0);
}
#[test]
fn both_allocators_share_the_parse_error_contract() {
    fn classify<A: Allocator + Copy>(e: ast::ParseError<A>) -> Result<usize, AllocationError> {
        match e {
            Failure::Syntax(syntax) => Ok(syntax.input_index),
            Failure::Allocation(cause) => Err(cause),
        }
    }
    let mut ordinary = ast::SContext::new();
    let handle = Budget(47);
    let mut borrowed = ast::SContext::new_in(&handle);
    assert_eq!(classify(ordinary.parse("!").unwrap_err()), Ok(0));
    assert_eq!(classify(borrowed.parse("!").unwrap_err()), Ok(0));
    drop(borrowed);
    assert_eq!(LIVE.get(), 0);
}

#[test]
fn list_first_item_uses_its_allocator_and_drops_once() {
    use rusty_lr::parser::allocation::start_list;
    #[repr(align(128))]
    struct Item<'a>(&'a Cell<usize>);
    impl Drop for Item<'_> {
        fn drop(&mut self) {
            self.0.set(self.0.get() + 1);
        }
    }
    let drops = Cell::new(0);
    COUNT.set(0);
    REFUSE.set(1);
    assert!(matches!(
        start_list(Item(&drops), Budget(47)),
        Err(AllocationError)
    ));
    assert_eq!(drops.get(), 1);
    assert_eq!(LIVE.get(), 0);
    REFUSE.set(0);
    {
        let mut v = start_list(Item(&drops), Budget(47)).unwrap();
        assert_eq!(v.as_ptr().align_offset(128), 0);
        assert_eq!(v.capacity(), 4);
        assert_eq!(LIVE.get(), 1);
        for _ in 1..9 {
            v.push(Item(&drops));
        }
        assert_eq!(drops.get(), 1);
        assert_eq!(LIVE.get(), 1);
    }
    assert_eq!(drops.get(), 10);
    assert_eq!(LIVE.get(), 0);
    let large = start_list([7u8; 1025], Budget(47)).unwrap();
    assert_eq!(large.capacity(), 1);
    assert_eq!(large[0], [7; 1025]);
    drop(large);
    let byte = start_list(42u8, Budget(47)).unwrap();
    assert_eq!(byte.capacity(), 8);
    assert_eq!(byte[0], 42);
    drop(byte);
    assert_eq!(LIVE.get(), 0);
    thread_local! {static ZST_DROPS:Cell<usize>=const{Cell::new(0)};}
    struct Empty;
    impl Drop for Empty {
        fn drop(&mut self) {
            ZST_DROPS.set(ZST_DROPS.get() + 1);
        }
    }
    COUNT.set(0);
    let z = start_list(Empty, Budget(47)).unwrap();
    assert_eq!(z.len(), 1);
    assert_eq!(COUNT.get(), 0);
    assert_eq!(ZST_DROPS.get(), 0);
    drop(z);
    assert_eq!(ZST_DROPS.get(), 1);
}

mod literal {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        S(usize): b"abcdefghijklmnop" {{16}} | b"q" {{1}};
    }
}

#[test]
fn matched_literal_grows_both_stacks_fallibly() {
    #[cfg(not(feature = "tree"))]
    use rusty_lr::parser::semantic_value::SemanticValue;
    #[cfg(not(feature = "tree"))]
    assert!(literal::Data::COMPILED_BATCH);
    inject(|| {
        let mut ctx = literal::SContext::try_with_stack_capacity_in(1, Budget(47))?;
        let parsed = ctx.parse(&b"abcdefghijklmnop"[..]);
        if matches!(parsed, Err(Failure::Allocation(_))) {
            assert!(ctx.is_invalid());
            ctx.try_reset()?;
            assert_eq!(ctx.parse(&b"q"[..]).unwrap(), 1);
        }
        assert_eq!(parsed.map_err(failure)?, 16);
        Ok(())
    });
}

mod consuming_queries {
    // Method lookup tries a by-value receiver before borrowing for the
    // inherent Vec methods. Both queries need the actual characters.
    trait ByValue {
        fn len(self) -> usize;
        fn is_empty(self) -> bool;
    }
    impl<A: std::alloc::Allocator> ByValue for Vec<char, A> {
        fn len(self) -> usize {
            self.iter()
                .enumerate()
                .map(|(i, &c)| (i + 1) * c as usize)
                .sum()
        }
        fn is_empty(self) -> bool {
            self.first() == Some(&'x')
        }
    }

    rusty_lr::lr1! {
        %tokentype char;
        %start Score;
        %start Flag;
        %start Optional;
        Score(usize): xs=['a'-'z']+ '!' { xs.len() };
        Flag(bool): xs=['a'-'z']* '?' { xs.is_empty() };
        Optional(usize): xs=('('! ['a'-'z']+ ')'!)? ';' { xs.map_or(9usize, |v| v.len()) };
    }

    mod local {
        rusty_lr::lr1! {
            %tokentype char;
            %start Local;
            Local(usize): xs=('('! 'a'+ ')'!)? ';' {
                use super::ByValue;
                let n = xs.map_or(9usize, |v| v.len());
                n
            };
        }

        #[test]
        fn local_import_also_affects_the_optional_closure() {
            assert_eq!(
                LocalContext::new().parse("(aa);").unwrap(),
                3 * 'a' as usize
            );
        }
    }

    mod contextual {
        // A standalone call to either method has no answer for R. An
        // assumed usize would also violate the bound on the first method.
        trait Contextual {
            fn len<R: From<String>>(self) -> Option<R>;
            fn is_empty<R: Default>(self) -> R;
        }

        impl<A: std::alloc::Allocator> Contextual for Vec<char, A> {
            fn len<R: From<String>>(self) -> Option<R> {
                Some(R::from(self.into_iter().collect::<String>()))
            }
            fn is_empty<R: Default>(self) -> R {
                R::default()
            }
        }

        rusty_lr::lr1! {
            %tokentype char;
            %start Indirect;
            %start ContextualResult;
            %start Mapped;
            Indirect(usize): xs='w'+ { size(xs.len()) };
            ContextualResult((Option<String>, bool)): xs='a'+ ys='b'* {
                (xs.len(), ys.is_empty())
            };
            Mapped(u32): xs=('('! 'z'+ ')'!)? ';' {
                xs.map_or(9, |v| v.is_empty())
            };
        }

        fn size(word: Option<String>) -> usize {
            word.unwrap().len()
        }

        #[test]
        fn probes_preserve_generic_method_result_context() {
            assert_eq!(IndirectContext::new().parse("www").unwrap(), 3);
            let actual = ContextualResultContext::new().parse("aaa").unwrap();
            assert_eq!(actual, (Some(String::from("aaa")), false));
            assert_eq!(MappedContext::new().parse(";").unwrap(), 9);
            assert_eq!(MappedContext::new().parse("(zzz);").unwrap(), 0);
        }
    }
}

#[test]
fn consuming_queries_keep_vector_contents_and_fallible_copies() {
    let input = "abcdefghijklmnopqrstuvwxyz!";
    let score = |s: &str| {
        s.char_indices()
            .map(|(i, c)| (i + 1) * c as usize)
            .sum::<usize>()
    };
    inject(|| {
        let mut ctx = consuming_queries::ScoreContext::try_new_in(Budget(47))?;
        ctx.feed_many(&input[..12]).map_err(failure)?;
        let mut copy = ctx.try_clone()?;
        assert_eq!(copy.parse("!").map_err(failure)?, score(&input[..12]));
        assert_eq!(
            ctx.parse(&input[12..]).map_err(failure)?,
            score(&input[..26])
        );
        Ok(())
    });
    for (s, expected) in [("?", false), ("x?", true), ("other?", false)] {
        assert_eq!(
            consuming_queries::FlagContext::new().parse(s).unwrap(),
            expected
        );
    }
    for (s, expected) in [(";", 9), ("(abc);", score("abc"))] {
        assert_eq!(
            consuming_queries::OptionalContext::new().parse(s).unwrap(),
            expected
        );
    }
}

mod count_run {
    // Different actions consume the same token class. Escapes end the
    // plain suffix and may still produce a single logical element.
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S(usize): '"' seq=Unit* '"' { seq.len() };
        Unit(char): c=([^'"' '\\']) { c } | '\\' escaped='n' {escaped};
    }
}
#[test]
fn counted_run_preserves_boundaries_and_locations() {
    let mut ctx = count_run::SContext::new_in(Budget(47));
    for body in [
        "",
        "x",
        "ab",
        "abc",
        "αβ가🦀",
        "abcd\\n한글어Rust한",
        "\\n\\n",
        "abcdefghijk\\nxyz",
    ] {
        let input = format!("\"{body}\"");
        let expected = body.chars().count() - body.matches("\\n").count();
        ctx.reset();
        assert_eq!(ctx.parse(input.as_str()).unwrap(), expected);
        ctx.reset();
        assert_eq!(ctx.parse(input.chars()).unwrap(), expected);
        for (i, _) in input.char_indices() {
            ctx.reset();
            ctx.feed_many(&input[..i]).unwrap();
            ctx.feed_many(&input[i..]).unwrap();
            assert_eq!(ctx.accept().unwrap(), expected);
        }
    }
    for input in ["\"abcdef가\\x\"", "\"abcdefg", "\"abc\\n한글\"x"] {
        ctx.reset();
        let e = ctx.parse(input).unwrap_err().into_syntax().unwrap();
        ctx.reset();
        let r = ctx.parse(input.chars()).unwrap_err().into_syntax().unwrap();
        assert_eq!(e.input_index, r.input_index);
    }
}

#[test]
fn split_list_growth_failure_invalidates_the_context() {
    mod digits {
        rusty_lr::lr1! {
            %optimize speed;
            %tokentype u8;
            %start S;
            S(Vec<u8,$allocator>): ds=Digit+ { ds };
            Digit(u8): d=[b'0'-b'9'] { d-b'0' };
        }
    }
    inject(|| {
        let mut ctx = digits::SContext::try_new_in(Budget(47))?;
        for &digit in b"12345678901234567890" {
            if let Err(error) = ctx.feed(digit) {
                assert!(ctx.is_invalid());
                ctx.reset();
                assert_eq!(ctx.parse(&b"1"[..]).unwrap().as_slice(), &[1]);
                return Err(failure(error));
            }
        }
        assert_eq!(ctx.accept().map_err(failure)?.len(), 20);
        Ok(())
    });
}

#[test]
fn compiled_feed_root_reset_and_invalid_context() {
    let mut ctx = literal::SContext::new_in(Budget(47));
    ctx.feed(b'q').unwrap();
    assert_eq!(ctx.accept().unwrap(), 1);
    assert!(ctx.is_invalid());
    #[cfg(not(debug_assertions))]
    {
        let err = ctx.feed(b'q').unwrap_err().into_syntax().unwrap();
        assert!(err.is_invalid_context());
    }
    ctx.reset();
    ctx.feed(b'a').unwrap();
    ctx.feed_many(&b"bcde"[..]).unwrap();
    let mut copied = ctx.try_clone().unwrap();
    for byte in b"fghijklmnop" {
        ctx.feed(*byte).unwrap();
    }
    assert_eq!(ctx.accept().unwrap(), 16);
    copied.feed_many(&b"fghijklmnop"[..]).unwrap();
    assert_eq!(copied.accept_all().unwrap().next().unwrap().unwrap(), 16);
}

mod discarded {
    #[derive(Clone, Copy, Debug)]
    pub enum Tok {
        Item,
        Done,
    }
    rusty_lr::lr1! {
        %tokentype Tok;
        %start S;
        %token item Tok::Item;
        %token done Tok::Done;
        S(usize): item+! done! {{1}};
    }
}

#[test]
fn discarded_token_loop_preserves_cursor_and_split_points() {
    use discarded::Tok::{Done, Item};
    #[cfg(not(feature = "tree"))]
    use rusty_lr::parser::semantic_value::SemanticValue;
    #[cfg(not(feature = "tree"))]
    assert!(discarded::Data::COMPILED_BATCH);
    let items = [Item; 17];
    let mut ctx = discarded::SContext::new_in(Budget(47));
    for split in 0..=items.len() {
        ctx.reset();
        for &t in &items[..split] {
            ctx.feed(t).unwrap();
        }
        let mut copy = ctx.try_clone().unwrap();
        ctx.feed_many(items[split..].iter().copied().chain([Done]))
            .unwrap();
        assert_eq!(ctx.accept().unwrap(), 1);
        copy.feed_many(items[split..].iter().copied()).unwrap();
        copy.feed(Done).unwrap();
        let mut all = copy.accept_all().unwrap();
        assert_eq!(all.next().unwrap().unwrap(), 1);
        assert!(all.next().is_none());
        ctx.reset();
        ctx.feed_many(items[..split].iter().copied()).unwrap();
        for &t in &items[split..] {
            ctx.feed(t).unwrap();
        }
        assert_eq!(
            ctx.accept().unwrap_err().into_syntax().unwrap().input_index,
            items.len()
        );
    }
    drop(ctx);
    inject(|| {
        let mut ctx = discarded::SContext::try_with_stack_capacity_in(1, Budget(47))?;
        let result = ctx
            .parse(items.into_iter().chain([Done]))
            .map_err(failure)?;
        assert_eq!(result, 1);
        Ok(())
    });
}

#[test]
fn default_parse_reports_allocation_failure_and_can_restart() {
    let mut ctx = ast::SContext::new();

    // The generated list must allocate even when the root stack was cached.
    // Restrict the refusal to parsing on this thread, outside test assertions.
    DIRECT.set(0);
    REFUSE_GLOBAL.set(1);
    TRACK.set(true);
    let result = ctx.parse("xxx");
    TRACK.set(false);
    REFUSE_GLOBAL.set(0);

    assert!(matches!(result, Err(Failure::Allocation(AllocationError))));
    assert!(ctx.is_invalid());
    assert_eq!(ctx.checkpoint_count(), 0);
    ctx.reset();
    assert_eq!(ctx.parse("xx").unwrap().items, ['x', 'x']);
    ctx.reset();
    let error = ctx.parse("!").unwrap_err();
    assert_eq!(error.as_syntax().unwrap().input_index, 0);
}

#[test]
fn refused_branch_replay_requires_a_reset() {
    let mut failed_replay = false;
    inject(|| {
        let mut ctx = ambiguous::SContext::try_new_in(Budget(47))?;
        ctx.feed_many("x+x+x").map_err(failure)?;
        assert!(ctx.checkpoint_count() > 0);
        match ctx.try_discard_branch() {
            Ok(value) => assert!(value),
            Err(error) => {
                failed_replay = true;
                assert!(ctx.is_invalid());
                assert_eq!(ctx.checkpoint_count(), 0);
                ctx.try_reset()?;
                assert_eq!(ctx.parse("x").unwrap(), 1);
                return Err(error);
            }
        }
        Ok(())
    });
    assert!(failed_replay);
}

#[test]
fn reset_failure_does_not_poison_detached_results() {
    // The iterator owns the old pool. Refuse each reservation for the
    // replacement root, including the pushes of the virtual start symbol.
    let attempt = |refuse| {
        let handle = Budget(47);
        let mut ctx = ambiguous::SContext::new_in(&handle);
        let mut results = ctx.parse_all("x+x+x").unwrap();
        assert_eq!(results.next().unwrap().unwrap(), 3);
        COUNT.set(0);
        REFUSE.set(refuse);
        let failed = ctx.try_reset();
        let requests = COUNT.get();
        REFUSE.set(0);
        if failed.is_err() {
            assert!(ctx.is_invalid());
            ctx.reset();
        }
        assert_eq!(ctx.parse("x").unwrap(), 1);
        drop(ctx);
        assert_eq!(results.next().unwrap().unwrap(), 3);
        assert!(results.next().is_none());
        drop(results);
        assert_eq!(LIVE.get(), 0);
        (failed, requests)
    };
    let (result, n) = attempt(0);
    result.unwrap();
    assert!(n > 0);
    for i in 1..=n {
        assert_eq!(attempt(i).0, Err(AllocationError));
    }
}

#[test]
fn query_variants_agree_and_fail_before_returning_iterators() {
    let mut ctx = recovery::SContext::new_in(Budget(47));
    ctx.feed_many("ab").unwrap();
    assert_eq!(ctx.can_feed(&'c'), ctx.try_can_feed(&'c').unwrap());
    assert_eq!(ctx.can_accept(), ctx.try_can_accept().unwrap());
    assert_eq!(ctx.can_panic(), ctx.try_can_panic().unwrap());
    let (terms, nonterms) = ctx.expected_token_str();
    let (checked_terms, checked_nonterms) = ctx.try_expected_token_str().unwrap();
    assert!(terms.eq(checked_terms));
    assert!(nonterms.eq(checked_nonterms));

    REFUSE.set(COUNT.get() + 1);
    let failure = ctx.try_expected_token_str();
    REFUSE.set(0);
    assert!(matches!(failure, Err(AllocationError)));
    ctx.debug_check();
    assert_eq!(ctx.parse("c").unwrap(), 2);
}

#[cfg(feature = "tree")]
#[test]
fn tree_copy_failure_preserves_the_active_branch() {
    let mut ctx = recovery::SContext::new_in(Budget(47));
    ctx.feed('a').unwrap();
    REFUSE.set(COUNT.get() + 1);
    let result = ctx.try_to_tree_list();
    REFUSE.set(0);
    assert!(matches!(result, Err(AllocationError)));
    drop(ctx.to_tree_list());
    assert_eq!(ctx.parse("bc").unwrap(), 2);
}

#[test]
fn writing_a_syntax_error_needs_no_temporary_global_vector() {
    use std::fmt::Write;
    let mut ctx = ast::SContext::new_in(Budget(47));
    let err = ctx.parse("!").unwrap_err();
    let diagnostic = err.as_syntax().unwrap();
    assert!(diagnostic.states().next().is_some());
    let mut text = String::with_capacity(512);
    DIRECT.set(0);
    TRACK.set(true);
    let requests = COUNT.get();
    let result = write!(text, "{err} {err:#} {err:?} {0} {0:#}", Report(&err));
    #[cfg(feature = "source")]
    let result = result.and_then(|_| {
        let problem = rusty_lr::parser::SpannedError::new(3..4, Report(&err));
        write!(text, "{}", problem.with_source("file", "가!"))
    });
    TRACK.set(false);
    result.unwrap();
    assert_eq!(DIRECT.get(), 0);
    assert_eq!(COUNT.get(), requests);
    assert!(text.contains("syntax error, expected 'x'"));
    assert!(text.contains(&format!(
        "state {}: syntax error",
        diagnostic.states().next().unwrap()
    )));
}

mod query_forks {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        %allow reduce_reduce_conflict($);
        S(usize): 'x' tail=S { tail + 1 } | 'x' tail=S { tail + 2 } | 'x' {{ 1 }};
    }
}

#[test]
fn equivalent_reduction_paths_preserve_query_and_result_semantics() {
    // A query has just one distinct stack per depth despite 2^63 derivations.
    let mut ctx = query_forks::SContext::new_in(Budget(47));
    ctx.feed_many(['x'; 64]).unwrap();
    let (terms, _) = ctx.expected_token_str();
    assert_eq!(terms.collect::<Vec<_>>(), ["'x'", "eof"]);
    assert!(ctx.can_accept());
    ctx.reset();
    assert_eq!(ctx.parse_all("xxx").unwrap().map(Result::unwrap).count(), 4);
}

#[test]
fn shared_plan_allocation_failure_stops_search_and_allows_reset() {
    inject(|| {
        let mut ctx = query_forks::SContext::try_new_in(Budget(47))?;
        let mut results = match ctx.parse_all("xxxxxx") {
            Ok(results) => results,
            Err(e) => {
                assert!(ctx.is_invalid());
                ctx.try_reset()?;
                assert_eq!(ctx.parse("xxx").unwrap(), 3);
                return Err(failure(e));
            }
        };
        let mut count = 0;
        while let Some(item) = results.next() {
            if let Err(e) = item {
                assert!(count > 0);
                assert!(results.next().is_none());
                return Err(e);
            }
            count += 1;
        }
        assert_eq!(count, 32);
        Ok(())
    });
}

#[test]
fn every_failed_query_reservation_leaves_forks_usable() {
    inject(|| {
        let mut ctx = query_forks::SContext::try_new_in(Budget(47))?;
        ctx.feed_many("xxx").map_err(failure)?;
        let result = ctx.try_expected_token();
        if result.is_err() {
            // The failed request was the only refusal. Verify the original
            // context can still enumerate every result in the same order.
            ctx.debug_check();
            let values = ctx
                .accept_all()
                .unwrap()
                .map(|r| r.unwrap())
                .collect::<Vec<_>>();
            assert_eq!(values, [3, 4, 4, 5]);
        }
        result?;
        Ok(())
    });
}

#[test]
fn borrowed_byte_vector_can_use_an_independent_allocator() {
    let mut input = Vec::new_in(&System);
    input.extend_from_slice(b"abcdefghijklmnop");
    let mut ctx = literal::SContext::new();
    assert_eq!(ctx.parse(&input).unwrap(), input.len());
}

mod allocator_binding {
    rusty_lr::lr1! {
        %tokentype char;
        %start S;
        S(box char): allocator='x' { allocator }
            | allocator='y' Value { assert_eq!(Value, 'v'); allocator.to_ascii_uppercase() }
            | Named '!' { Named };
        Value(char): 'v' { let _: $allocator = allocator; 'v' };
        Named(char): allocator='z' { allocator.to_ascii_uppercase() };
    }
}

#[test]
fn symbol_named_allocator_only_shadows_the_action_handle() {
    for (input, expected) in [("x", 'x'), ("yv", 'Y'), ("z!", 'Z')] {
        let mut ctx = allocator_binding::SContext::new_in(&System);
        assert_eq!(ctx.parse(input).unwrap(), expected);
    }
}

mod reset_storage {
    use super::*;

    rusty_lr::lr1! {
        %tokentype u8;
        %location std::ops::Range<usize>;
        %start S;
        S: b'(' S b')' | b'x';
    }

    // Grow a 16-byte location stack past one MiB. Reset the unfinished
    // prefix directly, so even tree builds have no deep tree to drop.
    fn grow(ctx: &mut SContext) {
        for _ in 0..65536 {
            ctx.feed(b'(').unwrap();
        }
        ctx.reset();
    }

    fn short(ctx: &mut SContext, count: usize) {
        for _ in 0..count {
            ctx.parse(&b"x"[..]).unwrap();
            ctx.try_reset().unwrap();
        }
    }

    #[test]
    fn trim_after_short_inputs_and_reuse_after_regrowth() {
        let mut ctx = SContext::new();
        grow(&mut ctx);
        RELEASED.set(0);
        short(&mut ctx, 1);
        assert_eq!(RELEASED.get(), 0);
        short(&mut ctx, 15);
        assert!(RELEASED.get() >= 1024 * 1024);

        grow(&mut ctx);
        RELEASED.set(0);
        short(&mut ctx, 16);
        assert_eq!(RELEASED.get(), 0);
        short(&mut ctx, 1024);
        assert!(RELEASED.get() >= 1024 * 1024);
    }

    #[test]
    fn keep_reserved_stacks_and_explicit_allocators() {
        for mut ctx in [
            SContext::with_stack_capacity(65538),
            SContext::new_in(std::alloc::Global),
        ] {
            grow(&mut ctx);
            RELEASED.set(0);
            short(&mut ctx, 2048);
            assert_eq!(RELEASED.get(), 0);
        }
    }

    #[test]
    fn failure_to_trim_leaves_root_usable() {
        let mut ctx = SContext::try_new().unwrap();
        grow(&mut ctx);
        short(&mut ctx, 7);
        ctx.parse(&b"x"[..]).unwrap();
        DIRECT.set(0);
        REFUSE_GLOBAL.set(1);
        RELEASED.set(0);
        TRACK.set(true);
        let result = ctx.try_reset();
        TRACK.set(false);
        REFUSE_GLOBAL.set(0);
        assert!(DIRECT.get() > 0);
        assert_eq!(RELEASED.get(), 0);
        result.unwrap();
        ctx.parse(&b"(x)"[..]).unwrap();
    }
}

#[test]
#[cfg(not(feature = "tree"))]
fn release_large_replay_buffer_after_short_inputs() {
    rusty_lr::lr1! {
        %tokentype u8;
        %start S;
        %allow shift_reduce_conflict(b'x');
        S: b'x'+! b'x' Body;
        Body: Body b'y' | b'y';
    }
    let mut ctx = SContext::new();
    // Keep a checkpoint alive throughout the long suffix.
    for token in b"xxxx"
        .iter()
        .copied()
        .chain(std::iter::repeat_n(b'y', 131072))
    {
        ctx.feed(token).unwrap();
    }
    assert!(ctx.checkpoint_count() > 0);
    ctx.accept().unwrap();
    RELEASED.set(0);
    for _ in 0..16 {
        ctx.reset();
        ctx.parse(&b"xxy"[..]).unwrap();
    }
    assert!(RELEASED.get() >= 1024 * 1024);
}
