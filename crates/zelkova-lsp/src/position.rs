//! Byte offsets of the compiler as positions of the protocol.

use lsp_types::{Position, PositionEncodingKind};

/// What a position's `character` counts within its line.
///
/// The protocol's default is UTF-16 code units, which every client reads. A client may also
/// offer UTF-8, where the count is of bytes, as the compiler's own offsets are.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum Encoding {
    Utf8,
    Utf16,
}

impl Encoding {
    /// UTF-8 when the client offers it, and UTF-16 otherwise.
    pub(crate) fn negotiate(offered: &[PositionEncodingKind]) -> Encoding {
        if offered.contains(&PositionEncodingKind::UTF8) {
            Encoding::Utf8
        } else {
            Encoding::Utf16
        }
    }

    pub(crate) fn kind(self) -> PositionEncodingKind {
        match self {
            Encoding::Utf8 => PositionEncodingKind::UTF8,
            Encoding::Utf16 => PositionEncodingKind::UTF16,
        }
    }

    fn width(self, text: &str) -> usize {
        match self {
            Encoding::Utf8 => text.len(),
            Encoding::Utf16 => text.encode_utf16().count(),
        }
    }
}

/// The range of `text` that the bytes `range` cover.
///
/// A range that starts or ends inside a character is widened to hold the whole of it, and one
/// past the end of the text is cut there: both occur, since a caret under one place is one
/// byte wide, and an unexpected end of file is reported past the last byte.
pub(crate) fn range(
    text: &str,
    range: std::ops::Range<usize>,
    encoding: Encoding,
) -> lsp_types::Range {
    lsp_types::Range {
        start: position(text, text.floor_char_boundary(range.start), encoding),
        end: position(text, text.ceil_char_boundary(range.end), encoding),
    }
}

/// Where the byte `offset`, a character boundary of `text`, is.
///
/// A line ends at `\n`, at `\r\n` or at a `\r` alone, as the protocol counts them, so the
/// numbers mean the same line to the client. An offset between the two bytes of a `\r\n` is
/// the end of the line they close.
fn position(text: &str, offset: usize, encoding: Encoding) -> Position {
    let bytes = text.as_bytes();
    let mut line = 0;
    let mut line_start = 0;
    for (index, byte) in bytes[..offset].iter().enumerate() {
        let ends_line = match byte {
            b'\n' => true,
            b'\r' => bytes.get(index + 1) != Some(&b'\n'),
            _ => false,
        };
        if ends_line {
            line += 1;
            line_start = index + 1;
        }
    }

    let before = text[line_start..offset].trim_end_matches('\r');
    Position {
        line,
        character: encoding.width(before) as u32,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// `𝒙` is outside the basic plane: four bytes of UTF-8, two units of UTF-16.
    #[test]
    fn a_character_is_as_wide_as_the_encoding_says() {
        let text = "a\né𝒙 b";
        let offset = text.find('b').unwrap();

        assert_eq!(position(text, offset, Encoding::Utf8), Position::new(1, 7));
        assert_eq!(position(text, offset, Encoding::Utf16), Position::new(1, 4));
    }

    #[test]
    fn a_range_holds_whole_characters_and_stays_in_the_text() {
        let text = "é𝒙";

        let inside = range(text, 3..4, Encoding::Utf16);
        assert_eq!(inside.start, Position::new(0, 1));
        assert_eq!(inside.end, Position::new(0, 3));

        let past = range(text, 6..90, Encoding::Utf16);
        assert_eq!(past.start, Position::new(0, 3));
        assert_eq!(past.end, Position::new(0, 3));
    }

    #[test]
    fn every_line_ending_of_the_protocol_ends_a_line() {
        let text = "a\r\nb\rc\nd";
        let at = |c| position(text, text.find(c).unwrap(), Encoding::Utf16);

        assert_eq!(at('b'), Position::new(1, 0));
        assert_eq!(at('c'), Position::new(2, 0));
        assert_eq!(at('d'), Position::new(3, 0));
        // Between the `\r` and the `\n`.
        assert_eq!(position(text, 2, Encoding::Utf16), Position::new(0, 1));
    }
}
