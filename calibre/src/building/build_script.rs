use super::standalone::CalibreStandalone;
use crate::{CalibreEngine, CalibreError};
use calibre_frontend::config::ProjectContext;
use serde_json::Value as JsonValue;
use std::{collections::HashMap, fs, path::PathBuf, process::Command};

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
pub enum NativeArtifactKind {
    Dynamic,
    Static,
}

impl NativeArtifactKind {
    fn field_name(self) -> &'static str {
        match self {
            Self::Dynamic => "dynamic",
            Self::Static => "static",
        }
    }
}

#[derive(Default)]
pub struct BuildScriptManager {
    outputs: HashMap<PathBuf, Vec<JsonValue>>,
    prepared: HashMap<(PathBuf, NativeArtifactKind), Vec<JsonValue>>,
}

impl BuildScriptManager {
    pub fn run_for_project(
        &mut self,
        project: Option<&ProjectContext>,
    ) -> Result<Vec<JsonValue>, CalibreError> {
        let Some(project) = project else {
            return Ok(Vec::new());
        };

        if let Some(output) = self.outputs.get(&project.root) {
            return Ok(output.clone());
        }

        let output = run_project_build_script(project)?;
        self.outputs.insert(project.root.clone(), output.clone());
        Ok(output)
    }

    pub fn prepare_for_project(
        &mut self,
        project: Option<&ProjectContext>,
        kind: NativeArtifactKind,
    ) -> Result<Vec<JsonValue>, CalibreError> {
        let Some(project) = project else {
            return Ok(Vec::new());
        };

        let key = (project.root.clone(), kind);
        if let Some(bindings) = self.prepared.get(&key) {
            return Ok(bindings.clone());
        }

        let bindings = self.run_for_project(Some(project))?;
        prepare_native_bindings(project, &bindings, kind)?;
        self.prepared.insert(key, bindings.clone());
        Ok(bindings)
    }
}

fn prepare_native_bindings(
    project: &ProjectContext,
    bindings: &[JsonValue],
    kind: NativeArtifactKind,
) -> Result<(), CalibreError> {
    for binding in bindings {
        let binding_name = required_string(binding, "name", "unknown")?.to_owned();

        let selected_target = binding
            .get("selected_target")
            .and_then(JsonValue::as_object)
            .ok_or_else(|| CalibreError::build_data(&binding_name, "missing selected_target"))?;

        let Some(recipe) = selected_target
            .get(kind.field_name())
            .filter(|recipe| recipe.is_object())
        else {
            continue;
        };

        let artifact = required_string(recipe, "artifact", &binding_name)?;
        let artifact = project.root.join(artifact);

        let commands = recipe
            .get("commands")
            .and_then(JsonValue::as_array)
            .ok_or_else(|| CalibreError::build_data(&binding_name, "missing command list"))?
            .clone();

        if !commands.is_empty() {
            let parent = artifact.parent().unwrap_or(&project.root);
            fs::create_dir_all(parent)?;
        }

        for command in commands {
            let program = required_string(&command, "program", &binding_name)?;

            let args = command
                .get("args")
                .and_then(JsonValue::as_array)
                .ok_or_else(|| {
                    CalibreError::build_data(&binding_name, "missing command arguments")
                })?;

            let args = args
                .iter()
                .map(|arg| {
                    let arg = arg.as_str().ok_or_else(|| {
                        CalibreError::build_data(&binding_name, "command arguments must be strings")
                    })?;

                    Ok(arg.to_string())
                })
                .collect::<Result<Vec<_>, CalibreError>>()?;

            execute_native_command(project, &binding_name, program, &args)?;
        }
    }

    Ok(())
}

fn execute_native_command(
    project: &ProjectContext,
    binding: &str,
    program: &str,
    args: &[String],
) -> Result<(), CalibreError> {
    let status = Command::new(program)
        .args(args)
        .current_dir(&project.root)
        .status()
        .map_err(|source| CalibreError::NativeBuildSpawn {
            binding: binding.to_owned(),
            program: program.to_owned(),
            source,
        })?;

    if !status.success() {
        return Err(CalibreError::NativeBuildCommandFailed {
            binding: binding.to_owned(),
            program: program.to_owned(),
            status: status.to_string(),
        });
    }

    Ok(())
}

fn required_string<'a>(
    value: &'a JsonValue,
    key: &str,
    binding: &str,
) -> Result<&'a str, CalibreError> {
    value
        .get(key)
        .and_then(JsonValue::as_str)
        .ok_or_else(|| CalibreError::build_data(binding, &format!("missing string field `{key}`")))
}

pub fn run_project_build_script(project: &ProjectContext) -> Result<Vec<JsonValue>, CalibreError> {
    let Some(path) = project.resolve_build_script_path() else {
        return Ok(Vec::new());
    };

    let source = fs::read_to_string(&path)?;

    let engine = CalibreEngine::default()
        .with_entry_name("main")
        .with_build_script_mode()
        .with_source_path(path.clone())
        .with_cache_enabled(false);

    let result = engine.run_source(source.clone(), false)?;

    let output =
        result
            .return_value
            .to_json(&result.vm)
            .map_err(|error| CalibreError::Runtime {
                path,
                contents: source,
                error: Box::new(error),
            })?;

    output
        .get("native_bindings")
        .and_then(JsonValue::as_array)
        .cloned()
        .ok_or_else(|| {
            CalibreError::Io(std::io::Error::new(
                std::io::ErrorKind::InvalidData,
                "build.cal main must return std::build::BuildContext",
            ))
        })
}
