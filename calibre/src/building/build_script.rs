use super::standalone::CalibreStandalone;
use crate::{CalibreEngine, CalibreError};
use calibre_frontend::config::ProjectContext;
use rustc_hash::FxHashMap;
use serde_json::Value as JsonValue;
use std::{
    collections::hash_map::DefaultHasher,
    fs,
    hash::{Hash, Hasher},
    path::{Path, PathBuf},
    process::Command,
};

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
pub enum NativeArtifactKind {
    Dynamic,
    Static,
}

impl NativeArtifactKind {
    pub(crate) fn field_name(self) -> &'static str {
        match self {
            Self::Dynamic => "dynamic",
            Self::Static => "static",
        }
    }
}

#[derive(Default)]
pub struct BuildScriptManager {
    outputs: FxHashMap<PathBuf, Vec<JsonValue>>,
    prepared: FxHashMap<(PathBuf, NativeArtifactKind), Vec<JsonValue>>,
    prepared_aot: FxHashMap<PathBuf, Vec<JsonValue>>,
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

    pub fn prepare_for_aot(
        &mut self,
        project: Option<&ProjectContext>,
    ) -> Result<Vec<JsonValue>, CalibreError> {
        let Some(project) = project else {
            return Ok(Vec::new());
        };

        if let Some(bindings) = self.prepared_aot.get(&project.root) {
            return Ok(bindings.clone());
        }

        let bindings = self.run_for_project(Some(project))?;

        let prepared = bindings
            .into_iter()
            .map(|mut binding| {
                let name = required_string(&binding, "name", "unknown")?.to_owned();
                let (kind, recipe) = select_aot_recipe(&binding, &name)?.ok_or_else(|| {
                    CalibreError::invalid_build_data(
                        &name,
                        "no artifact recipe is available for AOT",
                    )
                })?;

                prepare_native_bindings(project, std::slice::from_ref(&binding), kind)?;
                let artifact = required_string(recipe, "artifact", &name)?.to_owned();

                let object = binding.as_object_mut().ok_or_else(|| {
                    CalibreError::invalid_build_data(&name, "binding must be an object")
                })?;

                object.insert(
                    "aot_artifact".to_owned(),
                    JsonValue::String(project.root.join(artifact).to_string_lossy().into_owned()),
                );

                object.insert(
                    "aot_kind".to_owned(),
                    JsonValue::String(kind.field_name().to_owned()),
                );

                Ok(binding)
            })
            .collect::<Result<Vec<_>, CalibreError>>()?;

        self.prepared_aot
            .insert(project.root.clone(), prepared.clone());

        Ok(prepared)
    }
}

pub(crate) fn select_aot_recipe<'a>(
    binding: &'a JsonValue,
    binding_name: &str,
) -> Result<Option<(NativeArtifactKind, &'a JsonValue)>, CalibreError> {
    let target = binding
        .get("selected_target")
        .and_then(JsonValue::as_object)
        .ok_or_else(|| CalibreError::invalid_build_data(binding_name, "missing selected_target"))?;

    let static_recipe = target.get("static").filter(|recipe| recipe.is_object());
    let dynamic_recipe = target.get("dynamic").filter(|recipe| recipe.is_object());

    let policy = binding
        .get("aot_policy")
        .and_then(JsonValue::as_object)
        .and_then(|policy| policy.keys().next().map(String::as_str))
        .or_else(|| binding.get("aot_policy").and_then(JsonValue::as_str))
        .ok_or_else(|| CalibreError::invalid_build_data(binding_name, "missing aot_policy"))?;

    let selected = match policy {
        "PreferStatic" => static_recipe
            .map(|recipe| (NativeArtifactKind::Static, recipe))
            .or_else(|| dynamic_recipe.map(|recipe| (NativeArtifactKind::Dynamic, recipe))),
        "PreferDynamic" => dynamic_recipe
            .map(|recipe| (NativeArtifactKind::Dynamic, recipe))
            .or_else(|| static_recipe.map(|recipe| (NativeArtifactKind::Static, recipe))),
        "StaticOnly" => static_recipe.map(|recipe| (NativeArtifactKind::Static, recipe)),
        "DynamicOnly" => dynamic_recipe.map(|recipe| (NativeArtifactKind::Dynamic, recipe)),
        _ => {
            return Err(CalibreError::invalid_build_data(
                binding_name,
                "unknown aot_policy",
            ));
        }
    };

    Ok(selected)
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
            .ok_or_else(|| {
                CalibreError::invalid_build_data(&binding_name, "missing selected_target")
            })?;

        let Some(recipe) = selected_target
            .get(kind.field_name())
            .filter(|recipe| recipe.is_object())
        else {
            continue;
        };

        let artifact = required_string(recipe, "artifact", &binding_name)?;
        let artifact = project.root.join(artifact);
        let freshness_path = freshness_manifest_path(&artifact);

        let commands = recipe
            .get("commands")
            .and_then(JsonValue::as_array)
            .ok_or_else(|| CalibreError::invalid_build_data(&binding_name, "missing command list"))?
            .clone();

        if commands.is_empty() {
            if !artifact.is_file() {
                return Err(CalibreError::invalid_build_data(
                    &binding_name,
                    &format!(
                        "selected {} artifact is missing: {}",
                        kind.field_name(),
                        artifact.display()
                    ),
                ));
            }
            continue;
        }

        let fresh_key = native_freshness_key(project, binding, &artifact, kind, recipe);
        let manifest_key = read_freshness_key(&freshness_path)?;
        let artifact_exists = artifact.is_file();

        if artifact_exists {
            if manifest_key.is_some_and(|x| x == fresh_key) {
                continue;
            }

            if manifest_key.is_none() {
                continue;
            }
        }

        let parent = artifact.parent().unwrap_or(&project.root);
        fs::create_dir_all(parent)?;

        for command in commands {
            let program = required_string(&command, "program", &binding_name)?;

            let args = command
                .get("args")
                .and_then(JsonValue::as_array)
                .ok_or_else(|| {
                    CalibreError::invalid_build_data(&binding_name, "missing command arguments")
                })?;

            let args = args
                .iter()
                .map(|arg| {
                    let arg = arg.as_str().ok_or_else(|| {
                        CalibreError::invalid_build_data(
                            &binding_name,
                            "command arguments must be strings",
                        )
                    })?;

                    Ok(arg.to_string())
                })
                .collect::<Result<Vec<_>, CalibreError>>()?;

            execute_native_command(project, &binding_name, program, &args)?;
        }

        if !artifact.is_file() {
            return Err(CalibreError::invalid_build_data(
                &binding_name,
                &format!(
                    "selected {} artifact is missing after source build: {}; {}",
                    kind.field_name(),
                    artifact.display(),
                    if artifact_exists {
                        "the stale artifact was removed or not replaced"
                    } else {
                        "the artifact was not produced"
                    }
                ),
            ));
        }

        write_freshness_key(&freshness_path, fresh_key)?;
    }

    Ok(())
}

fn freshness_manifest_path(artifact: &Path) -> PathBuf {
    let mut name = artifact.as_os_str().to_os_string();
    name.push(".calibre-freshness.json");
    PathBuf::from(name)
}

fn read_freshness_key(path: &Path) -> Result<Option<u64>, CalibreError> {
    match fs::read_to_string(path) {
        Ok(contents) => Ok(contents.parse::<u64>().ok()),
        Err(error) if error.kind() == std::io::ErrorKind::NotFound => Ok(None),
        Err(error) => Err(error.into()),
    }
}

fn write_freshness_key(path: &Path, key: impl ToString) -> Result<(), CalibreError> {
    if let Some(parent) = path.parent() {
        fs::create_dir_all(parent)?;
    }

    fs::write(path, key.to_string())?;

    Ok(())
}

fn native_freshness_key(
    project: &ProjectContext,
    binding: &JsonValue,
    artifact: &Path,
    kind: NativeArtifactKind,
    recipe: &JsonValue,
) -> u64 {
    let mut hasher = DefaultHasher::new();

    binding
        .get("name")
        .and_then(JsonValue::as_str)
        .unwrap_or_default()
        .hash(&mut hasher);

    kind.hash(&mut hasher);
    artifact.to_string_lossy().hash(&mut hasher);
    recipe.to_string().hash(&mut hasher);

    if let Some(path) = project.resolve_build_script_path() {
        hash_path_state(&mut hasher, &path);
    }

    if let Some(source) = binding.get("source").and_then(JsonValue::as_str) {
        hash_path_state(&mut hasher, &project.root.join(source));
    } else {
        for name in ["src", "vendor", "include", "lib"] {
            hash_path_state(&mut hasher, &project.root.join(name));
        }
    }

    hasher.finish()
}

fn hash_path_state(hasher: &mut DefaultHasher, path: &Path) {
    path.to_string_lossy().hash(hasher);

    let Ok(metadata) = fs::metadata(path) else {
        return;
    };

    metadata.len().hash(hasher);

    if let Ok(modified) = metadata.modified() {
        modified
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap_or_default()
            .as_nanos()
            .hash(hasher);
    }

    if metadata.is_dir()
        && let Ok(entries) = fs::read_dir(path)
    {
        let mut children = entries
            .filter_map(Result::ok)
            .map(|entry| entry.path())
            .collect::<Vec<_>>();

        children.sort();

        for child in children {
            hash_path_state(hasher, &child);
        }
    }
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
    value.get(key).and_then(JsonValue::as_str).ok_or_else(|| {
        CalibreError::invalid_build_data(binding, &format!("missing string field `{key}`"))
    })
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
