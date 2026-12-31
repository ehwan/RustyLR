//! Carry a symbol table through a left-recursive prefix. Each result owns
//! its bindings, and pending alternatives can share the unmodified table.
use rusty_lr::parser::semantic_value::Shared;

#[derive(Clone, Copy, Debug)]
pub struct Name(u16);

const X: Name = Name(1);
const Y: Name = Name(2);

#[derive(Clone, Copy, Debug, PartialEq)]
#[repr(u8)]
enum Entry {
    Vacant,
    Constant,
    Binding,
}

#[derive(Clone)]
pub struct PatternState {
    symbols: Shared<Vec<Entry>>,
    bindings: usize,
}

impl PatternState {
    fn initial() -> Self {
        // One byte for each interned name ID.
        let mut entries = vec![Entry::Vacant; 1 << 16];
        for name in [X, Y] {
            entries[name.0 as usize] = Entry::Constant;
        }
        Self {
            symbols: entries.into(),
            bindings: 0,
        }
    }

    fn apply(mut self, item: Item) -> Result<Self, &'static str> {
        match item {
            Item::Match(id) => {
                if self.symbols[id.0 as usize] != Entry::Constant {
                    return Err("expected a constant");
                }
            }
            Item::Bind(id) => {
                let index = id.0 as usize;
                if self.symbols[index] == Entry::Binding {
                    return Err("duplicate binding");
                }
                // Mutably borrow the shared table only after the check succeeds.
                self.symbols[index] = Entry::Binding;
                self.bindings += 1;
            }
        }
        Ok(self)
    }
}

#[derive(Clone)]
pub enum Item {
    Match(Name),
    Bind(Name),
}

rusty_lr::lr1! {
    %tokentype Name;
    %token name Name(_);
    %error &'static str;
    %start Pattern;
    %allow reduce_reduce_conflict(name);
    %allow reduce_reduce_conflict($);

    Pattern(PatternState)
        : Item { PatternState::initial().apply(Item)? }
        | prefix=Pattern Item { prefix.apply(Item)? }
        ;
    // A name can match a constant or shadow it with a new binding.
    Item(Item)
        : id=name { Item::Match(id) }
        | id=name { Item::Bind(id) }
        ;
}

fn main() -> Result<(), ParseError> {
    let mut context = PatternContext::default();
    for result in context.parse_all([X, Y])? {
        let pattern = result?;
        println!(
            "X = {:?}, Y = {:?}, bindings = {}",
            pattern.symbols[X.0 as usize], pattern.symbols[Y.0 as usize], pattern.bindings
        );
    }
    Ok(())
}

#[test]
fn retained_results_keep_their_own_tables() {
    use Entry::{Binding, Constant};
    let input = [X, Y];
    let mut ctx = PatternContext::default();
    let states: Vec<_> = ctx.parse_all(input).unwrap().map(Result::unwrap).collect();
    let mut observed: Vec<_> = states
        .iter()
        .map(|state| {
            (
                state.bindings,
                state.symbols[X.0 as usize],
                state.symbols[Y.0 as usize],
            )
        })
        .collect();
    observed.sort_by_key(|(_, x, y)| (*x as u8, *y as u8));
    assert_eq!(
        observed,
        [
            (0, Constant, Constant),
            (1, Constant, Binding),
            (1, Binding, Constant),
            (2, Binding, Binding),
        ]
    );
}

#[test]
fn only_a_constant_can_be_matched_before_binding() {
    let mut ctx = PatternContext::default();
    let results: Vec<_> = ctx
        .parse_all([X, X])
        .unwrap()
        .map(|r| r.unwrap().bindings)
        .collect();
    assert_eq!(results.len(), 2);
    assert!(results.contains(&0) && results.contains(&1));

    // Z has no constant to match, so its second occurrence must fail.
    let z = Name(3);
    let mut ctx = PatternContext::default();
    let error = ctx.parse([X, z, z]).err().unwrap().into_syntax().unwrap();
    assert_eq!(error.input_index, 3);
    let messages: Vec<_> = error
        .branch_errors
        .iter()
        .filter_map(|b| b.reduce_action_error().copied())
        .collect();
    assert!(messages.contains(&"duplicate binding"));
    assert!(messages.contains(&"expected a constant"));
}
