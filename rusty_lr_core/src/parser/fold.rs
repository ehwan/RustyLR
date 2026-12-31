use crate::parser::allocation::{AllocResult, CheckedVec};
use alloc::vec::Vec;

use super::Parser;
use super::semantic_value::SemanticValue;
#[cfg(feature = "tree")]
use super::table::ParserTables;
use super::table::{FoldAction, Index, ShiftTarget};

/// Commit a pure reduction after the incoming value, location and tree have
/// been pushed. The incoming state has not been pushed yet.
#[inline]
pub(super) fn apply<P, Data>(
    states: &mut Vec<P::StateIndex, Data::Allocator>,
    data: &mut Vec<Data, Data::Allocator>,
    locations: &mut Vec<Data::Location, Data::Allocator>,
    empty: &mut Vec<usize, Data::Allocator>,
    tables: &P::Tables,
    #[cfg(feature = "tree")] trees: &mut Vec<
        crate::tree::Tree<Data::Term, Data::NonTerm, Data::Allocator>,
        Data::Allocator,
    >,
    target: ShiftTarget<P::StateIndex>,
    fold: FoldAction,
) -> AllocResult<()>
where
    P: Parser<Term = Data::Term, NonTerm = Data::NonTerm>,
    Data: SemanticValue,
{
    #[cfg(not(feature = "tree"))]
    let _ = tables;
    let width = match fold {
        FoldAction::Init { rule } | FoldAction::InitEmpty { rule } => {
            states.push_checked(target.state)?;
            if matches!(fold, FoldAction::Init { .. }) {
                Data::fold_init(data, rule as usize)?;
            }
            1
        }
        FoldAction::AppendLoop { rule, pop_extra }
        | FoldAction::AppendEmptyLoop { rule, pop_extra } => {
            let extra = pop_extra as usize;
            states.truncate(states.len() - extra);
            debug_assert_eq!(
                states.last().map(|s| s.into_usize()).unwrap_or(0),
                target.state.into_usize()
            );
            if matches!(fold, FoldAction::AppendLoop { .. }) {
                Data::fold_append(data, rule as usize, extra)?;
            } else {
                data.truncate(data.len() - 1 - extra);
            }
            2 + extra
        }
        FoldAction::None => unreachable!(),
    };
    if width > 1 && !Data::ELIDE_NOOP_LOCATION_STACK {
        let merged = crate::location::reduced(locations, empty, width);
        locations.truncate(locations.len() - (width - 1));
        *locations.last_mut().unwrap() = merged;
    }
    #[cfg(feature = "tree")]
    {
        let mut children = Vec::new_in(*trees.allocator());
        let at = trees.len() - width;
        super::nondeterministic::storage::move_suffix(trees, &mut children, at)?;
        let rule = fold.rule().unwrap();
        trees.push_checked(crate::tree::Tree::new_nonterminal(
            tables.rule(rule as usize).lhs,
            children,
        ))?;
    }
    Ok(())
}
