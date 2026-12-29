use crate::cli::Lto;
use calibre_bytecode::VMRegistry;
use calibre_frontend::config::ProjectContext;
use calibre_lir::VariableKey;
use calibre_mir::tags::context::PackageMetadata;
use calibre_vm::config::VMConfig;
use std::{
    error::Error,
    ffi::OsString,
    fs,
    path::{Path, PathBuf},
    process::Command,
    time::Duration,
};
use tracing::instrument;
use ustr::Ustr;

pub fn aot_output_name(path: &Path, package_metadata: Option<&PackageMetadata>) -> String {
    if let Some(metadata) = package_metadata {
        let name = metadata.name.to_string();
        if !name.is_empty() {
            return name;
        }
    }

    path.file_stem()
        .and_then(|stem| stem.to_str())
        .filter(|stem| !stem.is_empty())
        .unwrap_or("main")
        .to_string()
}

pub fn executable_name(name: &str) -> String {
    if cfg!(windows) && !name.to_ascii_lowercase().ends_with(".exe") {
        format!("{name}.exe")
    } else {
        name.to_string()
    }
}

pub fn install_binary_name(out: Option<&str>, fallback: &str) -> String {
    let candidate = out
        .and_then(|out| Path::new(out).file_stem())
        .and_then(|stem| stem.to_str())
        .filter(|stem| !stem.is_empty())
        .unwrap_or(fallback);

    Path::new(candidate)
        .file_name()
        .and_then(|name| name.to_str())
        .filter(|name| !name.is_empty())
        .unwrap_or("calibre")
        .to_string()
}

fn env_path(name: &str) -> Option<PathBuf> {
    std::env::var_os(name)
        .filter(|value| !value.is_empty())
        .map(PathBuf::from)
}

pub fn calibre_home_dir() -> Result<PathBuf, Box<dyn Error>> {
    if let Some(root) = env_path("CALIBRE_HOME") {
        return Ok(root);
    }

    let home_var = if cfg!(windows) { "USERPROFILE" } else { "HOME" };
    let home = env_path(home_var)
        .ok_or_else(|| format!("CALIBRE_HOME is not set and {home_var} could not be found"))?;

    Ok(home.join(".calibre"))
}

pub fn calibre_bin_dir() -> Result<PathBuf, Box<dyn Error>> {
    let bin = calibre_home_dir()?.join("bin");

    if bin.is_absolute() {
        Ok(bin)
    } else {
        Ok(std::env::current_dir()?.join(bin))
    }
}

pub fn lto_linker_args(lto: Lto) -> Vec<String> {
    match lto {
        Lto::Off => Vec::new(),
        Lto::Thin if cfg!(windows) => vec!["/LTCG:INCREMENTAL".to_string()],
        Lto::Thin if cfg!(target_os = "macos") => vec!["-flto=thin".to_string()],
        Lto::Thin => vec!["-flto".to_string()],
        Lto::Max if cfg!(windows) => vec!["/LTCG".to_string()],
        Lto::Max if cfg!(target_os = "macos") => vec!["-flto=full".to_string()],
        Lto::Max => vec!["-flto=auto".to_string()],
    }
}

pub fn aot_link_command_with_native(
    obj_path: &Path,
    bin_path: &Path,
    runtime_lib_path: &Path,
    lto: Lto,
    native_artifacts: &[PathBuf],
) -> Result<Command, Box<dyn Error>> {
    if cfg!(windows) {
        let mut command = Command::new("cl.exe");
        command.arg("/nologo").arg(obj_path);

        let mut output = OsString::from("/Fe:");
        output.push(bin_path);

        command
            .arg(output)
            .arg(runtime_lib_path)
            .args(native_artifacts);

        let lto_args = lto_linker_args(lto);
        if !lto_args.is_empty() {
            command.arg("/link").args(lto_args);
        }

        Ok(command)
    } else {
        let linker = if cfg!(target_os = "linux") || cfg!(target_os = "freebsd") {
            "cc"
        } else if cfg!(target_os = "macos") {
            "clang"
        } else {
            return Err(String::from("Unsupported platform for AOT linking").into());
        };

        let mut command = Command::new(linker);
        command
            .arg(obj_path)
            .arg("-o")
            .arg(bin_path)
            .arg(runtime_lib_path)
            .args(native_artifacts)
            .arg("-lm")
            .args(lto_linker_args(lto));

        Ok(command)
    }
}

pub fn package_metadata_from_project(project: Option<&ProjectContext>) -> Option<PackageMetadata> {
    project.map(|project| PackageMetadata {
        name: Ustr::from(&project.config.package.name),
        version: Ustr::from(&project.config.package.version),
        description: Ustr::from(&project.config.package.description),
        license: Ustr::from(&project.config.package.license),
        repository: Ustr::from(&project.config.package.repository),
        homepage: Ustr::from(&project.config.package.homepage),
        src: Ustr::from(&project.config.package.src),
        root: Ustr::from(&project.root.to_string_lossy()),
    })
}

#[instrument]
pub fn run_external_subcommand(cmd: &[String]) -> Result<(), Box<dyn Error>> {
    if cmd.is_empty() {
        return Ok(());
    }

    let names = [format!("calibre-{}", cmd[0]), format!("calibre_{}", cmd[0])];
    let forward = &cmd[1..];

    let mut candidates = Vec::new();
    for name in names.iter() {
        candidates.push(PathBuf::from(name));
        if let Ok(exe) = std::env::current_exe()
            && let Some(dir) = exe.parent()
        {
            candidates.push(dir.join(name));
        }
    }

    for candidate in candidates {
        match Command::new(&candidate).args(forward).status() {
            Ok(status) => {
                if status.success() {
                    return Ok(());
                }
                return Err(format!(
                    "subcommand `{}` exited with status {status}",
                    candidate.display()
                )
                .into());
            }
            Err(err) if err.kind() == std::io::ErrorKind::NotFound => continue,
            Err(err) => {
                return Err(format!("unable to run `{}`: {err}", candidate.display()).into());
            }
        }
    }

    Err(format!("unable to find `{names:?}` in PATH or next to calibre binary").into())
}

pub fn is_repl_file(contents: &str) -> bool {
    contents.trim_start().starts_with("// REPL")
}

pub fn is_persistent_decl(line: &str) -> bool {
    let trimmed = line.trim_start();
    [
        "const ", "let ", "type ", "import ", "trait ", "impl ", "extern ",
    ]
    .into_iter()
    .any(|k| trimmed.starts_with(k))
}

pub fn runtime_error_message(err: &calibre_vm::error::RuntimeError) -> String {
    match err {
        calibre_vm::error::RuntimeError::Panic(Some(msg)) => msg.clone(),
        calibre_vm::error::RuntimeError::Panic(None) => "panic".to_string(),
        other => other.to_string(),
    }
}

pub fn run_named_function_once(
    vm_config: &VMConfig,
    registry: VMRegistry,
    mappings: Vec<VariableKey>,
    key: &VariableKey,
    suppress_output: bool,
) -> Result<(Duration, Vec<String>), (String, Vec<String>)> {
    let mut vm = calibre_vm::VM::new(registry, mappings, vm_config.clone());
    vm.suppress_output = suppress_output;
    let Some(func) = vm.registry.functions.get(key).cloned() else {
        return Err(("missing function".to_string(), Vec::new()));
    };
    let start = std::time::Instant::now();
    let result = vm.run(func.as_ref(), Vec::new());

    if result.is_ok()
        && vm_config.profiling
        && let Some(folded_stacks) = vm.export_folded_stacks()
        && let Some(ref output_path) = vm_config.profiling_output
    {
        let _ = fs::write(output_path, folded_stacks);
    }

    match result {
        Ok(_) => Ok((start.elapsed(), vm.take_captured_output())),
        Err(e) => {
            let mut msg = runtime_error_message(e.innermost().2);
            if vm_config.backtrace {
                msg.push('\n');
                msg.push_str(&vm.format_backtrace());
            }
            Err((msg, vm.take_captured_output()))
        }
    }
}

pub fn fmt_ms(d: Duration) -> String {
    fmt_ms_f64(d.as_secs_f64() * 1000.0)
}

pub fn fmt_ms_f64(ms: f64) -> String {
    format!("{ms:.3}")
}

pub fn stddev_ms(samples: &[Duration], mean_ms: f64) -> f64 {
    if samples.len() <= 1 {
        return 0.0;
    }
    let var = samples
        .iter()
        .map(|d| {
            let x = d.as_secs_f64() * 1000.0;
            let diff = x - mean_ms;
            diff * diff
        })
        .sum::<f64>()
        / samples.len() as f64;
    var.sqrt()
}
