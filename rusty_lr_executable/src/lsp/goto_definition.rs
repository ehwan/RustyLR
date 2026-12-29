use lsp_types::{Position, Range};

use super::grammar::{
    IdentifierScope, collect_identifiers, identifier_at_offset, parse_args, symbol_definition,
};
use super::position::{LineIndex, Source};

/// Locates the definition of the symbol under the cursor.
pub fn find_definition(content: &str, target_pos: Position) -> Option<Range> {
    find_definition_in(LineIndex::default().source(content), target_pos)
}

pub(super) fn find_definition_in(source: Source<'_>, target_pos: Position) -> Option<Range> {
    let content = source.text;
    let args = parse_args(content).ok()?;
    let identifiers = collect_identifiers(&args, IdentifierScope::DefinitionLookup);
    let clicked = identifier_at_offset(&args, &identifiers, source.offset(target_pos))?;
    let definition = symbol_definition(&args, clicked.value())?;
    let range = args.span_manager.get_byterange(&definition.location())?;
    Some(source.range(range))
}
