//! Count symbol table copies while enumerating ambiguous patterns.
//! Run with `cargo run -p rusty_lr --features derive --example shared_userdata`.
use std::cell::Cell;
use std::rc::Rc;

#[derive(Clone, Copy, Debug)]
pub struct Name(u16);

#[derive(Clone, Copy, Debug, PartialEq)]
#[repr(u8)]
enum Entry {
    Vacant,
    Constant,
    Binding,
}

#[derive(Debug)]
struct Symbols {
    entries: Vec<Entry>,
    // The counter deliberately observes copies across all branches.
    copies: Rc<Cell<usize>>,
}

// Count deep copies inside Shared, leaving handle clones out of the count.
impl Clone for Symbols {
    fn clone(&self) -> Self {
        self.copies.set(self.copies.get() + 1);
        Self {
            entries: self.entries.clone(),
            copies: self.copies.clone(),
        }
    }
}

#[derive(Clone, Debug)]
pub struct State {
    // For an eager baseline, change this type to Symbols and rerun the example.
    symbols: rusty_lr::parser::semantic_value::Shared<Symbols>,
    bindings: usize,
}

const X: Name = Name(1);
const Y: Name = Name(2);

fn context(copies: &Rc<Cell<usize>>) -> PatternContext {
    // One byte for each interned name ID.
    let mut entries = vec![Entry::Vacant; 1 << 16];
    for name in [X, Y] {
        entries[name.0 as usize] = Entry::Constant;
    }
    PatternContext::new(State {
        symbols: Symbols {
            entries,
            copies: copies.clone(),
        }
        .into(),
        bindings: 0,
    })
}

// A name in a pattern can match a constant or introduce a local binding
// that shadows it. Binding a name twice in one pattern is an error.
rusty_lr::lr1! {
    %tokentype Name;
    %token name Name(_);
    %userdata State;
    %error &'static str;
    %start Pattern;
    %allow reduce_reduce_conflict(name);
    %allow reduce_reduce_conflict($);

    Pattern(usize): Item+! { data.bindings };
    Item
        : id=name {
            if data.symbols.entries[id.0 as usize] != Entry::Constant {
                return Err("expected a constant");
            }
        }
        | id=name {
            let index = id.0 as usize;
            if data.symbols.entries[index] == Entry::Binding {
                return Err("duplicate binding");
            }
            // Only borrow the table mutably after the check succeeds.
            data.symbols.entries[index] = Entry::Binding;
            data.bindings += 1;
        }
        ;
}

fn main() -> Result<(), ParseError> {
    let copies = Rc::default();
    let input = [X, Y];
    let (first, _) = context(&copies).parse(input)?;
    println!("parse() returned {first}, copies = {}", copies.take());

    // Discard the state before requesting the next result.
    let mut counts = Vec::new();
    for result in context(&copies).parse_all(input)? {
        let (count, _) = result?;
        counts.push(count);
    }
    println!("Keep values {counts:?}, copies = {}", copies.take());

    // Retain every state until enumeration finishes.
    let results = context(&copies).parse_all(input)?;
    let pairs = results.collect::<Result<Vec<_>, _>>()?;
    let counts: Vec<_> = pairs.iter().map(|(count, _)| *count).collect();
    println!("Keep pairs  {counts:?}, copies = {}", copies.get());
    Ok(())
}

#[test]
fn retained_results_keep_their_own_tables() {
    use Entry::{Binding, Constant};

    let copies = Rc::default();
    let input = [X, Y];
    assert_eq!(context(&copies).parse(input).unwrap().0, 0);
    assert_eq!(copies.take(), 0);

    let results = context(&copies).parse_all(input).unwrap();
    let counts: Vec<_> = results.map(|r| r.unwrap().0).collect();
    assert_eq!(counts, [0, 1, 1, 2]);
    assert_eq!(copies.take(), 1);

    let results = context(&copies).parse_all(input).unwrap();
    let pairs: Vec<_> = results.map(Result::unwrap).collect();
    assert_eq!(copies.get(), 3);
    let states = pairs.iter().map(|(count, state)| {
        let entries = &state.symbols.entries;
        (*count, entries[X.0 as usize], entries[Y.0 as usize])
    });
    assert_eq!(
        states.collect::<Vec<_>>(),
        [
            (0, Constant, Constant),
            (1, Constant, Binding),
            (1, Binding, Constant),
            (2, Binding, Binding),
        ]
    );
}

#[test]
fn rejected_alternatives_report_their_own_bindings() {
    use Entry::{Binding, Constant};

    // Z has no constant to match, so its second occurrence must fail.
    let z = Name(3);
    let error = context(&Rc::default()).parse([X, z, z]).unwrap_err();
    let error = error.into_syntax().unwrap();
    assert_eq!(error.input_index, 3);
    let failures = error.branch_errors.iter().map(|branch| {
        let entries = &branch.userdata().symbols.entries;
        assert_eq!(entries[z.0 as usize], Binding);
        (
            *branch.reduce_action_error().unwrap(),
            entries[X.0 as usize],
        )
    });
    assert_eq!(
        failures.collect::<Vec<_>>(),
        [
            ("expected a constant", Constant),
            ("duplicate binding", Constant),
            ("expected a constant", Binding),
            ("duplicate binding", Binding),
        ]
    );
}
