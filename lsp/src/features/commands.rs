use super::*;
use async_lsp::lsp_types::{ExecuteCommandParams, LogMessageParams};
use serde_json::Value;
use std::{path::PathBuf, process::Command};

pub(super) const CMD_RUN: &str = "calibre.run";
pub(super) const CMD_RUN_TEST: &str = "calibre.runTest";
pub(super) const CMD_RUN_BENCH: &str = "calibre.runBenchmark";
pub(super) const COMMANDS: &[&str] = &[CMD_RUN, CMD_RUN_TEST, CMD_RUN_BENCH];

fn invalid_params(message: impl Into<String>) -> ResponseError {
    ResponseError::new(ErrorCode::INVALID_PARAMS, message.into())
}

fn argument_string<'a>(value: Option<&'a Value>, key: &str) -> Option<&'a str> {
    match value? {
        Value::String(text) => Some(text),
        Value::Object(map) => map.get(key).and_then(Value::as_str),
        _ => None,
    }
}

fn command_path(arguments: &[Value]) -> Result<PathBuf, ResponseError> {
    let uri = argument_string(arguments.first(), "uri")
        .ok_or_else(|| invalid_params("missing document URI argument"))?;

    let url = Url::parse(uri)
        .map_err(|error| invalid_params(format!("invalid document URI `{uri}`: {error}")))?;

    url.to_file_path()
        .map_err(|_| invalid_params(format!("calibre commands only support file:// URIs: {uri}")))
}

fn command_name(arguments: &[Value]) -> Option<String> {
    argument_string(arguments.get(1), "name").map(str::to_string)
}

async fn run_calibre_command(
    client: &ClientSocket,
    label: &str,
    args: Vec<String>,
    cwd: Option<PathBuf>,
) -> Result<Option<Value>, ResponseError> {
    let display = format!("calibre {}", args.join(" "));

    let _ = client.notify::<notification::LogMessage>(LogMessageParams {
        typ: MessageType::INFO,
        message: format!("Running `{display}` for {label}..."),
    });

    let output = smol::unblock(move || {
        let mut command = Command::new("calibre");
        command.args(args);

        if let Some(cwd) = cwd {
            command.current_dir(cwd);
        }

        command.output()
    })
    .await
    .map_err(|error| {
        ResponseError::new(
            ErrorCode::INTERNAL_ERROR,
            format!("failed to execute `{display}`: {error}"),
        )
    })?;

    let stdout = String::from_utf8_lossy(&output.stdout);
    let stderr = String::from_utf8_lossy(&output.stderr);

    let mut message = format!("`{display}` finished with {}\n", output.status);
    let mut has_output = false;

    if !stdout.trim().is_empty() {
        has_output = true;
        message.push_str("stdout:\n");
        message.push_str(stdout.trim_end());
        message.push('\n');
    }

    if !stderr.trim().is_empty() {
        has_output = true;
        message.push_str("stderr:\n");
        message.push_str(stderr.trim_end());
        message.push('\n');
    }

    if !has_output {
        message.push_str("(no output)\n");
    }

    let _ = client.notify::<notification::LogMessage>(LogMessageParams {
        typ: if output.status.success() {
            MessageType::INFO
        } else {
            MessageType::ERROR
        },
        message: message.clone(),
    });

    let value = serde_json::json!({
        "exitCode": output.status.code(),
        "stdout": stdout.as_ref(),
        "stderr": stderr.as_ref(),
    });

    if output.status.success() {
        Ok(Some(value))
    } else {
        Err(ResponseError::new(
            ErrorCode::INTERNAL_ERROR,
            message.trim_end().to_string(),
        ))
    }
}

impl CalibreLanguageServer {
    pub(super) fn execute_calibre_command(
        &self,
        params: ExecuteCommandParams,
    ) -> BoxFuture<'static, Result<Option<Value>, ResponseError>> {
        let client = self.client.clone();

        Box::pin(async move { Self::execute_calibre_command_inner(client, params).await })
    }

    async fn execute_calibre_command_inner(
        client: ClientSocket,
        params: ExecuteCommandParams,
    ) -> Result<Option<Value>, ResponseError> {
        let path = command_path(&params.arguments)?;
        let cwd = path.parent().map(|parent| parent.to_path_buf());
        let path_arg = path.to_string_lossy().to_string();
        let label = path.display().to_string();

        match params.command.as_str() {
            CMD_RUN => {
                let args = vec!["run".to_string(), path_arg];
                run_calibre_command(&client, &label, args, cwd).await
            }
            CMD_RUN_TEST => {
                let mut args = vec!["test".to_string(), path_arg, "--verbose".to_string()];

                if let Some(name) = command_name(&params.arguments) {
                    args.push("--tests".to_string());
                    args.push(name);
                }

                run_calibre_command(&client, &label, args, cwd).await
            }
            CMD_RUN_BENCH => {
                let mut args = vec!["bench".to_string(), path_arg];

                if let Some(name) = command_name(&params.arguments) {
                    args.push("--benchmarks".to_string());
                    args.push(name);
                }

                run_calibre_command(&client, &label, args, cwd).await
            }
            _ => Err(invalid_params(format!(
                "unsupported calibre command `{}`",
                params.command
            ))),
        }
    }
}
