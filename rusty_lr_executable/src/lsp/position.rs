use lsp_types::{Position, Range};

/// Converts a 0-indexed byte offset in `content` into an LSP `Position` (line, character).
/// The LSP character index represents the UTF-16 code unit offset on that line.
pub fn offset_to_position(content: &str, offset: usize) -> Position {
    let mut line = 0;
    let mut character = 0;
    let mut current_offset = 0;

    for c in content.chars() {
        if current_offset >= offset {
            break;
        }
        let char_len = c.len_utf8();
        if current_offset + char_len > offset {
            break;
        }
        current_offset += char_len;

        if c == '\n' {
            line += 1;
            character = 0;
        } else {
            character += c.len_utf16() as u32;
        }
    }
    Position::new(line, character)
}

/// Converts an LSP `Position` (line, character) back into a 0-indexed byte offset in `content`.
pub fn position_to_offset(content: &str, pos: Position) -> usize {
    let mut line = 0;
    let mut character = 0;
    let mut byte_offset = 0;

    for c in content.chars() {
        if line == pos.line && character >= pos.character {
            break;
        }
        byte_offset += c.len_utf8();

        if c == '\n' {
            line += 1;
            character = 0;
        } else {
            character += c.len_utf16() as u32;
        }
    }
    byte_offset
}

/// Converts a `std::ops::Range<usize>` byte range into an LSP `Range`.
pub fn range_to_lsp_range(content: &str, range: std::ops::Range<usize>) -> Range {
    Range::new(
        offset_to_position(content, range.start),
        offset_to_position(content, range.end),
    )
}
