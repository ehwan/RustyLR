use lsp_types::{Position, Range};

use super::grammar::{
    IdentifierScope, collect_identifiers, identifier_at_offset, parse_args, symbol_definition,
};
use super::position::{LineIndex, Source};

/// Finds all references of the symbol under the cursor, including declarations.
pub fn find_references(content: &str, target_pos: Position) -> Option<Vec<Range>> {
    find_references_in(LineIndex::default().source(content), target_pos)
}

pub(super) fn find_references_in(source: Source<'_>, target_pos: Position) -> Option<Vec<Range>> {
    let content = source.text;
    let args = parse_args(content).ok()?;
    let identifiers = collect_identifiers(&args, IdentifierScope::SymbolReferences);
    let clicked = identifier_at_offset(&args, &identifiers, source.offset(target_pos))?;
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
            .map(|range| source.range(range))
            .collect(),
    )
}
