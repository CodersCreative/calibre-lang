use async_lsp::lsp_types::{FormattingOptions, TextDocumentContentChangeEvent};

use super::*;

impl CalibreLanguageServer {
    pub(super) fn new(client: ClientSocket) -> Self {
        Self {
            client,
            documents: HashMap::new(),
            next_diagnostics_job: 0,
        }
    }

    pub(super) fn path_from_url(uri: &Url) -> Option<PathBuf> {
        uri.to_file_path().ok()
    }

    pub(super) fn document_snapshot(&self) -> HashMap<Url, String> {
        self.documents
            .iter()
            .map(|(uri, doc)| (uri.clone(), doc.text.clone()))
            .collect()
    }

    pub(super) fn document_text_or_disk(&self, uri: &Url) -> Option<String> {
        if let Some(doc) = self.documents.get(uri) {
            return Some(doc.text.clone());
        }

        Self::path_from_url(uri).and_then(|path| std::fs::read_to_string(path).ok())
    }

    #[inline]
    fn latest_diagnostics_job_for(&self, uri: &Url) -> u64 {
        self.documents
            .get(uri)
            .map(|doc| doc.latest_diagnostics_job)
            .unwrap_or(0)
    }

    #[inline]
    pub fn insert_document_state(&mut self, uri: Url, version: i32, text: String) {
        let latest_diagnostics_job = self.latest_diagnostics_job_for(&uri);

        self.documents.insert(
            uri,
            DocumentState {
                version,
                text,
                latest_diagnostics_job,
            },
        );
    }

    pub(super) fn formatter_from_options(options: &FormattingOptions) -> Formatter {
        if options.insert_spaces {
            Formatter {
                tab: Tab::new(' ', options.tab_size as usize),
                ..Default::default()
            }
        } else {
            Formatter::default()
        }
    }

    pub(super) fn offset_to_position(text: &str, offset: usize) -> Position {
        let mut line = 0u32;
        let mut character = 0u32;

        for (idx, ch) in text.char_indices() {
            if idx >= offset {
                break;
            }

            if ch == '\n' {
                line += 1;
                character = 0;
            } else {
                character += 1;
            }
        }

        Position { line, character }
    }

    pub(super) fn span_to_range(span: CalSpan, text: &str) -> Range {
        Range {
            start: Self::offset_to_position(text, span.from),
            end: Self::offset_to_position(text, span.to),
        }
    }

    pub(super) fn range_to_span(range: Range, text: &str) -> CalSpan {
        CalSpan {
            from: Self::position_to_offset(text, range.start),
            to: Self::position_to_offset(text, range.end),
        }
    }

    pub(super) fn is_position_within_range(pos: Position, range: Range) -> bool {
        if pos.line < range.start.line || pos.line > range.end.line {
            return false;
        }

        if pos.character < range.start.character || pos.character > range.end.character {
            return false;
        }

        true
    }

    pub(super) fn clamp_to_line_len(line: &str, character: u32) -> usize {
        let char_count = line.chars().count();
        usize::min(character as usize, char_count)
    }

    pub(super) fn char_to_byte_idx(line: &str, character: u32) -> usize {
        let target = Self::clamp_to_line_len(line, character);

        if target == 0 {
            return 0;
        }

        line.char_indices()
            .nth(target)
            .map(|(idx, _)| idx)
            .unwrap_or(line.len())
    }

    pub(super) fn position_to_offset(text: &str, position: Position) -> usize {
        let mut offset = 0usize;
        let mut lines = text.split('\n');

        for current_line in 0..position.line {
            let Some(line) = lines.next() else {
                return text.len();
            };

            offset = offset.saturating_add(line.len());

            if current_line < position.line {
                offset = offset.saturating_add(1);
            }
        }

        let Some(line) = lines.next() else {
            return text.len();
        };

        offset.saturating_add(Self::char_to_byte_idx(line, position.character))
    }

    pub(super) fn replace_range(
        text: &str,
        start: usize,
        end: usize,
        replacement: &str,
    ) -> Option<String> {
        if start > end || end > text.len() {
            return None;
        }

        let mut out = String::with_capacity(
            text.len()
                .saturating_sub(end.saturating_sub(start))
                .saturating_add(replacement.len()),
        );

        out.push_str(&text[..start]);
        out.push_str(replacement);
        out.push_str(&text[end..]);

        Some(out)
    }

    pub(super) fn apply_incremental_change(
        original_text: &str,
        change: &TextDocumentContentChangeEvent,
    ) -> String {
        let Some(range) = change.range else {
            return change.text.clone();
        };

        let start = Self::position_to_offset(original_text, range.start);
        let end = Self::position_to_offset(original_text, range.end);

        Self::replace_range(original_text, start, end, &change.text)
            .unwrap_or_else(|| original_text.to_string())
    }

    pub(super) fn upsert_document(
        &mut self,
        uri: Url,
        version: i32,
        content_changes: &[TextDocumentContentChangeEvent],
    ) {
        let current_text = self
            .documents
            .get(&uri)
            .map(|doc| doc.text.clone())
            .unwrap_or_default();

        let text = content_changes.iter().fold(current_text, |acc, change| {
            Self::apply_incremental_change(&acc, change)
        });

        self.insert_document_state(uri, version, text);

        if self.documents.len() > MAX_OPEN_DOCUMENTS {
            self.documents.clear();
        }
    }

    pub(super) fn hover_for(&self, uri: &Url, position: Position) -> Option<Hover> {
        let doc = self.documents.get(uri)?;
        let line = doc.text.lines().nth(position.line as usize)?;

        Some(Hover {
            contents: HoverContents::Scalar(MarkedString::String(format!(
                "calibre document loaded (v{}), line length {} chars",
                doc.version,
                line.chars().count()
            ))),
            range: None,
        })
    }

    pub(crate) fn new_router(client: ClientSocket) -> Router<Self> {
        let mut router = Router::from_language_server(Self::new(client));

        router.event(Self::on_diagnostics_debounce_elapsed);
        router.event(Self::on_diagnostics_ready);

        router.unhandled_notification(|_, notif| {
            tracing::debug!(method = %notif.method, "ignoring unhandled notification");
            ControlFlow::Continue(())
        });

        router
    }
}
