use lsp_types::{Position, Range};

use super::grammar::{
    IdentifierScope, collect_identifiers, identifier_at_offset, parse_args, symbol_definition,
};
use super::position::{position_to_offset, range_to_lsp_range};

/// Locates the definition of the symbol under the cursor.
pub fn find_definition(content: &str, target_pos: Position) -> Option<Range> {
    let args = parse_args(content).ok()?;
    let identifiers = collect_identifiers(&args, IdentifierScope::DefinitionLookup);
    let clicked =
        identifier_at_offset(&args, &identifiers, position_to_offset(content, target_pos))?;
    let definition = symbol_definition(&args, clicked.value())?;
    let range = args.span_manager.get_byterange(&definition.location())?;
    Some(range_to_lsp_range(content, range))
}
