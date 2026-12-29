use lsp_types::{Position, Range};

use super::position::Source;

#[cfg(test)]
pub(super) fn find_references(content: &str, target_pos: Position) -> Option<Vec<Range>> {
    find_references_in(&Source::new(content), target_pos)
}

/// Finds all references of the symbol under the cursor, including declarations.
pub(super) fn find_references_in(source: &Source, target_pos: Position) -> Option<Vec<Range>> {
    let (_, references) = source.symbols().references(source.offset(target_pos))?;
    Some(references.map(|range| source.range(range)).collect())
}
