//! Byte offsets and LSP positions.

use lsp_types::{Position, Range, TextDocumentContentChangeEvent};

/// A byte range in one file.
pub type Bytes = (usize, usize);

/// A file's text with the start of each line. LSP columns count UTF-16 units.
#[derive(Debug, Clone)]
pub struct Text {
    pub content: String,
    line_starts: Vec<usize>,
}

impl Text {
    pub fn new(content: String) -> Self {
        let bytes = content.as_bytes();
        let ends_line = |at: usize| match bytes[at] {
            b'\n' => true,
            b'\r' => bytes.get(at + 1) != Some(&b'\n'),
            _ => false,
        };
        let line_starts = std::iter::once(0)
            .chain((0..bytes.len()).filter(|at| ends_line(*at)).map(|at| at + 1))
            .collect();
        Self { content, line_starts }
    }

    /// The line ending the file uses.
    pub fn newline(&self) -> &'static str {
        if self.content.contains("\r\n") { "\r\n" } else { "\n" }
    }

    pub fn position(&self, offset: usize) -> Position {
        let mut offset = offset.min(self.content.len());
        while !self.content.is_char_boundary(offset) {
            offset -= 1;
        }
        let line = self.line_starts.partition_point(|start| *start <= offset) - 1;
        let column = self.content[self.line_starts[line]..offset].encode_utf16().count();
        Position::new(line as u32, column as u32)
    }

    /// The offset of `position`, clamped to the end of its line. `None` for a
    /// line that does not exist or the middle of a surrogate pair.
    pub fn offset(&self, position: Position) -> Option<usize> {
        let line = position.line as usize;
        let start = *self.line_starts.get(line)?;
        let line = self.content[start..].split(['\n', '\r']).next().unwrap_or("");
        let mut units = position.character as usize;
        for (at, character) in line.char_indices() {
            if units == 0 {
                return Some(start + at);
            }
            units = units.checked_sub(character.len_utf16())?;
        }
        Some(start + line.len())
    }

    pub fn range(&self, (start, end): Bytes) -> Range {
        Range::new(self.position(start), self.position(end))
    }

    pub fn bytes(&self, range: Range) -> Option<Bytes> {
        let (start, end) = (self.offset(range.start)?, self.offset(range.end)?);
        (start <= end).then_some((start, end))
    }

    pub fn slice(&self, (start, end): Bytes) -> &str {
        self.content.get(start..end).unwrap_or("")
    }

    /// The identifier that contains or ends at `offset`.
    pub fn word_at(&self, offset: usize) -> Option<Bytes> {
        let is_word = |character: char| character.is_alphanumeric() || character == '_';
        let before = &self.content[..offset];
        let start = offset
            - before
                .chars()
                .rev()
                .take_while(|character| is_word(*character))
                .map(char::len_utf8)
                .sum::<usize>();
        let end = offset
            + self.content[offset..]
                .chars()
                .take_while(|character| is_word(*character))
                .map(char::len_utf8)
                .sum::<usize>();
        (start < end).then_some((start, end))
    }

    /// Applies `changes` in order. `None` when one of them is invalid.
    pub fn apply(&self, changes: Vec<TextDocumentContentChangeEvent>) -> Option<Self> {
        changes.into_iter().try_fold(self.clone(), |text, change| match change.range {
            None => Some(Self::new(change.text)),
            Some(range) => {
                let (start, end) = text.bytes(range)?;
                let mut content = text.content;
                content.replace_range(start..end, &change.text);
                Some(Self::new(content))
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn columns_count_utf16_units() {
        let text = Text::new("a😀b\r\nc".to_string());
        assert_eq!(text.position(5), Position::new(0, 3));
        let offset = |line, column| text.offset(Position::new(line, column));
        assert_eq!(offset(0, 3), Some(5));
        assert_eq!(offset(0, 2), None);
        assert_eq!(offset(0, 99), Some(6));
        assert_eq!(offset(1, 0), Some(8));
        assert_eq!(offset(9, 0), None);
    }

    #[test]
    fn edits_apply_in_order_or_not_at_all() {
        let edit = |line, from, to, text: &str| TextDocumentContentChangeEvent {
            range: Some(Range::new(Position::new(line, from), Position::new(line, to))),
            range_length: None,
            text: text.to_string(),
        };
        let text = Text::new("one two".to_string());
        let edited = text.apply(vec![edit(0, 0, 3, "1\n"), edit(1, 1, 4, "2")]);
        assert_eq!(edited.map(|text| text.content).as_deref(), Some("1\n 2"));
        assert!(text.apply(vec![edit(0, 0, 3, "1"), edit(4, 0, 0, "2")]).is_none());
    }
}
