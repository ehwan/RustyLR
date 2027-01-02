use crate::parser::allocation::{AllocResult, CheckedVec};
use alloc::vec::Vec;

use super::semantic_value::SemanticValue;
use super::table::{FoldAction, Index, ShiftTarget};

/// Commit a pure reduction after pushing the incoming value and any
/// stored location, before pushing the incoming state.
#[inline]
pub(super) fn apply<I: Index, Data: SemanticValue>(
    states: &mut Vec<I, Data::Allocator>,
    data: &mut Vec<Data, Data::Allocator>,
    locations: &mut Vec<Data::Location, Data::Allocator>,
    empty: &mut Vec<usize, Data::Allocator>,
    target: ShiftTarget<I>,
    fold: FoldAction,
) -> AllocResult<()> {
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
    Ok(())
}
