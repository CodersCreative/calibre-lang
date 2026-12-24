use super::standalone::CalibreStandalone;
use crate::{CalibreEngine, CalibreError};
use calibre_frontend::config::ProjectContext;
use serde_json::Value as JsonValue;
use std::{collections::HashMap, fs, path::PathBuf};

#[derive(Default)]
pub struct BuildScriptManager {
    outputs: HashMap<PathBuf, Vec<JsonValue>>,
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
