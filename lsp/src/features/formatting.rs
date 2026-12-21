use super::*;

impl CalibreLanguageServer {
    pub(super) fn parses_cleanly(text: &str) -> bool {
        let mut parser = Parser::default();
        let _ = parser.produce_ast(text);
        parser.errors.is_empty()
    }

    pub(super) fn apply_range_replacement(
        contents: &str,
        range: Range,
        replacement: &str,
    ) -> Option<String> {
        let start = Self::position_to_offset(contents, range.start);
        let end = Self::position_to_offset(contents, range.end);

        Self::replace_range(contents, start, end, replacement)
    }
}
