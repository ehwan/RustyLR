use lsp_types::{Position, Range};

use super::position::Source;

#[cfg(test)]
pub(super) fn find_definition(content: &str, target_pos: Position) -> Option<Range> {
    find_definition_in(&Source::new(content), target_pos)
}

/// Locates the definition of the symbol under the cursor.
pub(super) fn find_definition_in(source: &Source, target_pos: Position) -> Option<Range> {
    let range = source.symbols().definition(source.offset(target_pos))?;
    Some(source.range(range))
}
