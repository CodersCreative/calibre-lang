use super::*;
use async_lsp::lsp_types::{CodeLens, Command};
use serde_json::json;

const CMD_RUN: &str = "calibre TODO";
const CMD_RUN_TEST: &str = "calibre TODO";
const CMD_RUN_BENCH: &str = "calibre TODO";

fn lens(uri: &Url, line: u32, line_len: u32, title: &str, command: &str) -> CodeLens {
    CodeLens {
        range: Range {
            start: Position {
                line,
                character: 0,
            },
            end: Position {
                line,
                character: line_len,
            },
        },
        command: Some(Command {
            title: title.to_string(),
            command: command.to_string(),
            arguments: Some(vec![json!(uri.as_str()), json!(line + 1)]),
        }),
        data: None,
    }
}

fn is_test(line: &str) -> bool {
    line.starts_with("test ")
        || line.starts_with("test\"")
}

fn is_main(line: &str) -> bool {
    line.starts_with("const main")
        || line.starts_with("let main")
}

impl CalibreLanguageServer {
    pub(super) fn code_lenses_for_text(uri: &Url, text: &str) -> Vec<CodeLens> {
        let mut lenses = Vec::new();
        let mut bench_pending = false;

        for (i, raw) in text.lines().enumerate() {
            let i = i as u32;
            let trimmed = raw.trim();
            let line_len = raw.chars().count() as u32;

            if trimmed.starts_with("//") || trimmed.is_empty() {
                if trimmed.is_empty() {
                    bench_pending = false;
                }
                continue;
            }

            if trimmed.starts_with("@bench") {
                bench_pending = true;
                continue;
            }

            if trimmed.starts_with("@init") {
                lenses.push(lens(uri, i, line_len, "Run", CMD_RUN));
                continue;
            }

            if trimmed.starts_with("@fin") {
                lenses.push(lens(uri, i, line_len, "Run", CMD_RUN));
                continue;
            }

            if is_test(trimmed) {
                if bench_pending {
                    lenses.push(lens(uri, i, line_len, "Run Benchmark", CMD_RUN_BENCH));
                } else {
                    lenses.push(lens(uri, i, line_len, "Run Test", CMD_RUN_TEST));
                }

                bench_pending = false;
                continue;
            }

            bench_pending = false;

            if is_main(trimmed) {
                lenses.push(lens(uri, i, line_len, "Run", CMD_RUN));
            }
        }

        lenses
    }
}
