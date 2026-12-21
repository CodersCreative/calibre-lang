#[derive(Debug)]
pub struct SourceText {
    line_starts: Vec<usize>,
}

impl SourceText {
    pub fn new(text: &str) -> Self {
        let mut line_starts = vec![0];

        for (idx, ch) in text.char_indices() {
            if ch == '\n' {
                line_starts.push(idx + 1);
            }
        }

        Self { line_starts }
    }

    pub fn line_of(&self, offset: usize) -> Option<usize> {
        let idx = self.line_starts.partition_point(|start| *start <= offset);
        (idx > 0).then_some(idx)
    }

    pub fn offset_of_line(&self, line: usize) -> Option<usize> {
        line.checked_sub(1)
            .and_then(|idx| self.line_starts.get(idx))
            .copied()
    }
}
