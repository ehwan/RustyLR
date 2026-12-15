use lsp_types::{Position, Range};

use super::grammar::{
    IdentifierScope, collect_identifiers, identifier_at_offset, parse_args, symbol_definition,
};
use super::position::{position_to_offset, range_to_lsp_range};

/// Finds all references of the symbol under the cursor, including declarations.
pub fn find_references(content: &str, target_pos: Position) -> Option<Vec<Range>> {
    let args = parse_args(content).ok()?;
    let identifiers = collect_identifiers(&args, IdentifierScope::SymbolReferences);
    let clicked =
        identifier_at_offset(&args, &identifiers, position_to_offset(content, target_pos))?;
    let name = clicked.value();

    // The recovery symbol is implicit and has no declaration in the grammar.
    if name != "error" && symbol_definition(&args, name).is_none() {
        return None;
    }

    Some(
        identifiers
            .iter()
            .filter(|ident| ident.value() == name)
            .filter_map(|ident| args.span_manager.get_byterange(&ident.location()))
            .map(|range| range_to_lsp_range(content, range))
            .collect(),
    )
}
