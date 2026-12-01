use crate::{
    values::{Value, aggregate::GcAggregate},
};
use std::io::Write;
use std::process::{Command, Stdio};

fn format_command_line(command: &str, args: &[String]) -> String {
    if args.is_empty() {
        command.to_string()
    } else {
        format!("{command} {}", args.join(" "))
    }
}

fn process_result(
    command: &str,
    status: isize,
    stdout: &str,
    stderr: &str,
) -> *mut GcAggregate {
    Value::Struct(
        GcAggregate::new(vec![
            Value::string(command.to_string()),
            Value::Int(status as i64),
            Value::Bool(status == 0),
            Value::string(stdout.to_string()),
            Value::string(stderr.to_string()),
        ])
        .alloc(),
    )
    .ok()
}

fn execute_raw(options: *mut GcAggregate) -> Result<*mut GcAggregate, String> {
    let command = GcAggregate::string_field(options, "command", 0)
        .ok_or_else(|| "missing or invalid `command` field".to_string())?;
    let args = GcAggregate::string_list_field(options, "args", 1);
    let cwd = GcAggregate::option_string_field(options, "cwd", 2);
    let shell = GcAggregate::bool_field(options, "shell", 3);
    let stdin = GcAggregate::option_string_field(options, "stdin", 4);
    let check = GcAggregate::bool_field(options, "check", 5);

    let mut cmd = if shell {
        #[cfg(target_os = "windows")]
        {
            let mut cmd = Command::new("cmd");
            cmd.arg("/C").arg(format_command_line(&command, &args));
            cmd
        }

        #[cfg(not(target_os = "windows"))]
        {
            let mut cmd = Command::new("sh");
            cmd.arg("-lc").arg(format_command_line(&command, &args));
            cmd
        }
    } else {
        let mut cmd = Command::new(&command);
        cmd.args(&args);
        cmd
    };

    if let Some(cwd) = cwd.as_deref()
        && !cwd.is_empty()
    {
        cmd.current_dir(cwd);
    }

    if stdin.is_some() {
        cmd.stdin(Stdio::piped());
    }

    let line = format_command_line(&command, &args);
    let mut child = cmd
        .spawn()
        .map_err(|e| format!("failed to spawn `{line}`: {e}"))?;

    if let Some(input) = stdin
        && let Some(mut stdin_pipe) = child.stdin.take()
    {
        stdin_pipe
            .write_all(input.as_bytes())
            .map_err(|e| format!("failed to write stdin: {e}"))?;
    }

    let output = child
        .wait_with_output()
        .map_err(|e| format!("failed to wait for `{line}`: {e}"))?;

    let status = output.status.code().map_or(-1, |x| x as isize);
    let stdout = String::from_utf8_lossy(&output.stdout).to_string();
    let stderr = String::from_utf8_lossy(&output.stderr).to_string();

    if check && status != 0 {
        let summary = if stderr.is_empty() {
            format!("command failed with status {status}: {line}")
        } else {
            format!("command failed with status {status}: {line}; stderr: {stderr}")
        };
        return Err(summary);
    }

    Ok(process_result(&line, status, &stdout, &stderr))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_process_raw_exec(options: *mut GcAggregate) -> *mut GcAggregate {
    match execute_raw(options) {
        Ok(result) => result,
        Err(e) => Value::string(e).err(),
    }
}
