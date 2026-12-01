use crate::{
    VM,
    error::RuntimeError,
    native::NativeFunction,
    value::{GcMap, RuntimeValue, ValueSlot},
};
use calibre_parser::ast::{ObjectMap, types::ParserInnerType};
use std::io::Write;
use std::process::{Command, Stdio};
use std::sync::Arc;
use ustr::Ustr;

#[derive(Debug, Clone)]
struct RawExecOptions {
    command: Ustr,
    args: Vec<Ustr>,
    cwd: Option<Ustr>,
    shell: bool,
    stdin: Option<Ustr>,
    check: bool,
}

fn to_str_list(env: &VM, value: RuntimeValue) -> Result<Vec<Ustr>, RuntimeError> {
    let RuntimeValue::List(values) = value else {
        return Err(RuntimeError::InvalidFunctionCall);
    };

    let mut out = Vec::with_capacity(values.0.len());
    for value in values.0.iter() {
        let value = env
            .resolve_value_ref(&value.get())
            .map(RuntimeValue::from)?;

        match value {
            RuntimeValue::Str(v) => out.push(v),
            other => {
                return Err(RuntimeError::UnexpectedTypeInConversion {
                    value: Box::new(other),
                    target_type: ParserInnerType::Str,
                });
            }
        }
    }

    Ok(out)
}

fn field(map: &Arc<GcMap>, key: &str) -> Option<RuntimeValue> {
    map.as_ref()
        .0
        .get(key)
        .map(|value| RuntimeValue::from(value.clone()))
}

#[inline]
fn resolve_field(
    env: &VM,
    map: &Arc<GcMap>,
    key: &str,
) -> Result<Option<RuntimeValue>, RuntimeError> {
    field(map, key)
        .map(|value| {
            env.resolve_value_ref(&value)
                .map(RuntimeValue::from)
                .map(Some)
        })
        .unwrap_or(Ok(None))
}

#[inline]
fn string_field(env: &VM, map: &Arc<GcMap>, key: &str) -> Result<Ustr, RuntimeError> {
    let Some(value) = resolve_field(env, map, key)? else {
        return Err(RuntimeError::InvalidFunctionCall);
    };
    match value {
        RuntimeValue::Str(v) => Ok(v),
        other => Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(other),
            target_type: ParserInnerType::Str,
        }),
    }
}

fn parse_optional_string(value: RuntimeValue) -> Result<Option<Ustr>, RuntimeError> {
    match value {
        RuntimeValue::Option(None) => Ok(None),
        RuntimeValue::Option(Some(v)) => match &*v.get() {
            RuntimeValue::Str(v) => Ok(Some(*v)),
            other => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(other.clone()),
                target_type: ParserInnerType::Str,
            }),
        },
        RuntimeValue::Str(v) => Ok(Some(v)),
        other => Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(other),
            target_type: ParserInnerType::Str,
        }),
    }
}

fn parse_options(env: &VM, options: RuntimeValue) -> Result<RawExecOptions, RuntimeError> {
    let RuntimeValue::Aggregate(_, map) = options else {
        return Err(RuntimeError::InvalidFunctionCall);
    };

    let command = string_field(env, &map, "command")?;

    let args = match resolve_field(env, &map, "args")? {
        Some(value) => to_str_list(env, value)?,
        None => Vec::new(),
    };

    let cwd = match resolve_field(env, &map, "cwd")? {
        Some(value) => parse_optional_string(value)?,
        None => None,
    };

    let shell = match resolve_field(env, &map, "shell")? {
        Some(RuntimeValue::Bool(v)) => v,
        Some(other) => {
            return Err(RuntimeError::ExpectedBoolFound {
                found: Box::new(other),
            });
        }
        None => false,
    };

    let stdin = match resolve_field(env, &map, "stdin")? {
        Some(value) => parse_optional_string(value)?,
        None => None,
    };

    let check = match resolve_field(env, &map, "check")? {
        Some(RuntimeValue::Bool(v)) => v,
        Some(other) => {
            return Err(RuntimeError::ExpectedBoolFound {
                found: Box::new(other),
            });
        }
        None => false,
    };

    Ok(RawExecOptions {
        command,
        args,
        cwd,
        shell,
        stdin,
        check,
    })
}

fn format_command_line(command: &Ustr, args: &[Ustr]) -> String {
    if args.is_empty() {
        command.to_string()
    } else {
        format!(
            "{command} {}",
            args.iter()
                .map(|x| x.to_string())
                .collect::<Vec<_>>()
                .join(" ")
        )
    }
}

// TODO Create macros for this honestly...
fn process_result(command: Ustr, status: isize, stdout: Ustr, stderr: Ustr) -> RuntimeValue {
    RuntimeValue::Aggregate(
        // Some(Ustr::from("ProcessResult")),
        None,
        Arc::new(GcMap::new(ObjectMap::from(vec![
            (String::from("command"), RuntimeValue::Str(command)),
            (String::from("status"), RuntimeValue::Int(status)),
            (String::from("success"), RuntimeValue::Bool(status == 0)),
            (String::from("stdout"), RuntimeValue::Str(stdout)),
            (String::from("stderr"), RuntimeValue::Str(stderr)),
        ]))),
    )
}

fn execute_raw(options: RawExecOptions) -> Result<RuntimeValue, String> {
    let mut command = if options.shell {
        #[cfg(target_os = "windows")]
        {
            let mut cmd = Command::new("cmd");
            cmd.arg("/C")
                .arg(format_command_line(&options.command, &options.args));
            cmd
        }

        #[cfg(not(target_os = "windows"))]
        {
            let mut cmd = Command::new("sh");
            cmd.arg("-lc")
                .arg(format_command_line(&options.command, &options.args));
            cmd
        }
    } else {
        let mut cmd = Command::new(options.command);
        cmd.args(options.args.iter());
        cmd
    };

    if let Some(cwd) = options.cwd.as_deref()
        && !cwd.is_empty()
    {
        command.current_dir(cwd);
    }

    if options.stdin.is_some() {
        command.stdin(Stdio::piped());
    }

    let line = format_command_line(&options.command, &options.args);
    
    let mut child = command
        .spawn()
        .map_err(|e| format!("failed to spawn `{line}`: {e}"))?;

    if let Some(input) = options.stdin
        && let Some(mut stdin) = child.stdin.take()
    {
        stdin
            .write_all(input.as_bytes())
            .map_err(|e| format!("failed to write stdin: {e}"))?;
    }

    let output = child
        .wait_with_output()
        .map_err(|e| format!("failed to wait for `{line}`: {e}"))?;

    let status = output.status.code().map_or(-1, |x| x as isize);
    let stdout = String::from_utf8_lossy(&output.stdout).to_string();
    let stderr = String::from_utf8_lossy(&output.stderr).to_string();

    if options.check && status != 0 {
        let summary = if stderr.is_empty() {
            format!("command failed with status {status}: {line}")
        } else {
            format!("command failed with status {status}: {line}; stderr: {stderr}")
        };
        return Err(summary);
    }

    Ok(process_result(
        Ustr::from(&line),
        status,
        Ustr::from(&stdout),
        Ustr::from(&stderr),
    ))
}

pub struct ProcessRawExec;

impl NativeFunction for ProcessRawExec {
    fn name(&self) -> String {
        String::from("process.raw_exec")
    }

    fn run(&self, env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        let mut parsed = None;
        for arg in args {
            let value = env.resolve_value_ref(&arg).map(RuntimeValue::from)?;
            if let RuntimeValue::Aggregate(_, map) = &value
                && map.as_ref().0.get("command").is_some()
            {
                parsed = Some(parse_options(env, value)?);
                break;
            }
        }

        let Some(options) = parsed else {
            return Err(RuntimeError::InvalidFunctionCall);
        };

        let result = match execute_raw(options) {
            Ok(value) => RuntimeValue::Result(Ok(ValueSlot::new(value))),
            Err(err) => {
                RuntimeValue::Result(Err(ValueSlot::new(RuntimeValue::Str(Ustr::from(&err)))))
            }
        };

        Ok(result)
    }
}
