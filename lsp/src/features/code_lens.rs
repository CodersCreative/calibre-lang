use super::commands::{CMD_RUN, CMD_RUN_BENCH, CMD_RUN_TEST};
use super::*;
use async_lsp::lsp_types::{
    CodeAction, CodeActionKind, CodeActionOrCommand, CodeActionResponse, CodeLens, Command,
};
use calibre_parser::ast::nodes::{AstNode, AstNodeType};
use serde_json::{Value, json};
use std::cmp::Ordering;

fn lens(line: u32, line_len: u32, title: &str, command: &str, arguments: Vec<Value>) -> CodeLens {
    CodeLens {
        range: Range {
            start: Position { line, character: 0 },
            end: Position {
                line,
                character: line_len,
            },
        },
        command: Some(Command {
            title: title.to_string(),
            command: command.to_string(),
            arguments: Some(arguments),
        }),
        data: None,
    }
}

fn run_arguments(uri: &Url) -> Vec<Value> {
    vec![json!(uri.as_str())]
}

fn test_arguments(uri: &Url, name: &str) -> Vec<Value> {
    vec![json!(uri.as_str()), json!(name)]
}

fn compare_positions(a: &Position, b: &Position) -> Ordering {
    a.line
        .cmp(&b.line)
        .then_with(|| a.character.cmp(&b.character))
}

fn ranges_overlap(a: &Range, b: &Range) -> bool {
    compare_positions(&a.end, &b.start) != Ordering::Less
        && compare_positions(&b.end, &a.start) != Ordering::Less
}

fn code_action_kind(command: &str) -> CodeActionKind {
    match command {
        CMD_RUN_TEST => CodeActionKind::new(CMD_RUN_TEST),
        CMD_RUN_BENCH => CodeActionKind::new(CMD_RUN_BENCH),
        _ => CodeActionKind::new(CMD_RUN),
    }
}

fn lens_for_offset(
    text: &str,
    offset: usize,
    title: &str,
    command: &str,
    arguments: Vec<Value>,
) -> CodeLens {
    let offset = offset.min(text.len());

    let line = text
        .get(..offset)
        .unwrap_or(text)
        .bytes()
        .filter(|byte| *byte == b'\n')
        .count() as u32;

    lens(
        line,
        text.lines()
            .nth(line as usize)
            .map(|line| line.chars().count() as u32)
            .unwrap_or(0),
        title,
        command,
        arguments,
    )
}

impl CalibreLanguageServer {
    pub fn get_code_lenses(uri: &Url, text: &str) -> Vec<CodeLens> {
        let mut parser = Parser::default();
        if let Some(path) = Self::path_from_url(uri) {
            parser.set_source_path(Some(path));
        }

        let ast = parser.produce_ast(text);

        let AstNodeType::ScopeDeclaration(scope) = &ast.node_type else {
            return Vec::new();
        };

        let mut lenses = Vec::new();

        for node in &scope.body {
            let mut tags = Vec::new();
            let mut current: &AstNode = node;

            while let AstNodeType::Tag(tag) = &current.node_type {
                tags.push(tag);

                if tag.nodes.len() != 1 {
                    break;
                }

                current = &tag.nodes[0];
            }

            for tag in &tags {
                let (title, command) = match tag.tag.text.as_str() {
                    "init" => ("Run @init", CMD_RUN),
                    "fin" => ("Run @fin", CMD_RUN),
                    _ => continue,
                };

                lenses.push(lens_for_offset(
                    text,
                    tag.tag.span.from,
                    title,
                    command,
                    run_arguments(uri),
                ));
            }

            match &current.node_type {
                AstNodeType::TestDeclaration(test) => {
                    let is_bench = tags.iter().any(|tag| tag.tag.text == "bench");
                    let (title, command) = if is_bench {
                        ("Run Benchmark", CMD_RUN_BENCH)
                    } else {
                        ("Run Test", CMD_RUN_TEST)
                    };

                    lenses.push(lens_for_offset(
                        text,
                        current.span.from,
                        title,
                        command,
                        test_arguments(uri, &test.identifier.text),
                    ));
                }
                AstNodeType::VariableDeclaration(declaration)
                    if declaration.identifier.text().as_str() == "main"
                        && matches!(
                            &declaration.value.node_type,
                            AstNodeType::FunctionDeclaration(_)
                        ) =>
                {
                    lenses.push(lens_for_offset(
                        text,
                        current.span.from,
                        "Run",
                        CMD_RUN,
                        run_arguments(uri),
                    ));
                }
                _ => {}
            }
        }

        lenses
    }

    pub fn get_code_actions(uri: &Url, text: &str, range: Range) -> CodeActionResponse {
        Self::get_code_lenses(uri, text)
            .into_iter()
            .filter(|lens| ranges_overlap(&lens.range, &range))
            .filter_map(|lens| {
                let command = lens.command?;

                Some(CodeActionOrCommand::CodeAction(CodeAction {
                    title: command.title.clone(),
                    kind: Some(code_action_kind(&command.command)),
                    command: Some(command),
                    ..CodeAction::default()
                }))
            })
            .collect()
    }
}
