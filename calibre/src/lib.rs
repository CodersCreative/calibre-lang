use crate::building::standalone::CalibreStandalone;
use building::embedded::NativeBinding;
use calibre_frontend::config::ProjectContext;
use calibre_lir::{VariableKey, environment::LirRegistry};
use calibre_mir::{
    MirBackend, ast::MiddleNode, errors::MiddleErr, manifest::Manifest,
    tags::context::PackageMetadata, testing::Testing,
};
use calibre_parser::{ParserError, ast::nodes::AstNode};
use calibre_vm::{VM, config::VMConfig, error::RuntimeError, value::RuntimeValue};
use rustc_hash::{FxHashMap, FxHashSet};
use serde::{Deserialize, Serialize};
use serde_json::Value as JsonValue;
use std::{
    error::Error,
    fmt::Debug,
    path::{Path, PathBuf},
    time::Duration,
};
use thiserror::Error;

pub mod building;

#[cfg(target_family = "wasm")]
pub mod wasm;

#[cfg(feature = "ffi")]
pub mod ffi;

#[cfg(feature = "python")]
pub mod python;

#[derive(Debug, Error)]
pub enum CalibreError {
    #[error("{0}")]
    Io(#[from] std::io::Error),
    #[error(
        "native build command `{program}` for binding `{binding}` could not be started: {source}"
    )]
    NativeBuildSpawn {
        binding: String,
        program: String,
        #[source]
        source: std::io::Error,
    },
    #[error("native build command `{program}` for binding `{binding}` failed with {status}")]
    NativeBuildCommandFailed {
        binding: String,
        program: String,
        status: String,
    },
    #[error("parse failed ({})", errors.len())]
    Parse {
        path: PathBuf,
        contents: String,
        errors: Vec<ParserError>,
    },
    #[error("compile failed : {error}")]
    Middle {
        path: PathBuf,
        ast_artifacts: Option<Box<AstNode>>,
        contents: String,
        error: Box<MiddleErr>,
    },
    #[error("runtime failed : {error}")]
    Runtime {
        path: PathBuf,
        contents: String,
        error: Box<RuntimeError>,
    },
    #[error("missing entry point : {0}")]
    MissingEntryPoint(String),
    #[error("missing package root")]
    MissingPackageRoot,
}

impl CalibreError {
    pub fn invalid_data<E: Into<Box<dyn Error + Send + Sync>>>(error: E) -> CalibreError {
        CalibreError::Io(std::io::Error::new(std::io::ErrorKind::InvalidData, error))
    }

    pub fn invalid_build_data(binding: &str, message: &str) -> CalibreError {
        CalibreError::invalid_data(format!(
            "invalid native build data for `{binding}`: {message}"
        ))
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct PackagedProgramBlob {
    pub manifest: Manifest,
    pub program: LirRegistry,
    #[serde(skip)]
    pub native_bindings: Vec<JsonValue>,
}

impl PackagedProgramBlob {
    #[cfg(not(all(feature = "cli", not(target_arch = "wasm32"))))]
    pub fn load(_project: Option<&ProjectContext>) -> Vec<PackagedProgramBlob> {
        Vec::new()
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    pub fn load(project: Option<&ProjectContext>) -> Vec<PackagedProgramBlob> {
        let Some(project) = project else {
            return Vec::new();
        };

        use crate::building::packaging::CalibrePackaging;
        let include_paths = project.resolve_include_paths();
        let mut included = Vec::new();

        for path in include_paths {
            if path.extension().and_then(|extension| extension.to_str()) != Some("calpkg") {
                continue;
            }

            match CalibreEngine::default().try_load_packaged_program(&path) {
                Ok(Some(package)) => included.push(package),
                Ok(None) => {}
                Err(error) => {
                    tracing::warn!(
                        path = %path.display(),
                        %error,
                        "failed to load package archive"
                    );
                }
            }
        }

        included
    }
}

#[derive(Clone, Debug)]
pub struct Timed<T: Clone + Debug> {
    pub data: T,
    pub elapsed: Duration,
}

impl<T: Clone + Debug> From<T> for Timed<T> {
    fn from(value: T) -> Self {
        Self {
            data: value,
            elapsed: Duration::from_secs(0),
        }
    }
}

#[derive(Clone, Debug)]
pub struct CalibreArtifacts {
    pub cache_elapsed: Option<Duration>,
    pub ast: Option<Timed<AstNode>>,
    pub mir: Option<Timed<MiddleNode>>,
    pub lir: Timed<LirRegistry>,
    pub mappings: Vec<VariableKey>,
    pub entry_name: VariableKey,
    pub init_functions: Vec<(i32, VariableKey)>,
    pub fin_functions: Vec<(i32, VariableKey)>,
    pub testing: Testing,
    pub deps: Vec<PathBuf>,
}

impl CalibreArtifacts {
    pub fn compile_and_output_errors(
        engine: &CalibreEngine,
        path: impl AsRef<Path>,
        show_ast: bool,
        cache: bool,
        source: impl Into<String> + Clone,
        readable: bool,
        include_tests: bool,
    ) -> Result<Self, Box<dyn Error>> {
        match if cache {
            engine.compile_cached_program_source(source.clone(), include_tests, readable)
        } else {
            engine.compile_source(source.clone(), include_tests)
        } {
            Ok(artifacts) => Ok(artifacts),
            Err(CalibreError::Parse {
                errors, contents, ..
            }) => {
                calibre_frontend::diagnostics::emit_calibre_errors(
                    path.as_ref(),
                    &contents,
                    &errors,
                );
                Err("parse failed".into())
            }
            Err(CalibreError::Middle {
                error,
                ast_artifacts,
                contents,
                ..
            }) => {
                if show_ast && let Some(ast) = ast_artifacts {
                    println!("{}", ast);
                }

                calibre_frontend::diagnostics::emit_mir_error(path.as_ref(), &contents, &error);
                Err("compile failed".into())
            }
            Err(CalibreError::MissingEntryPoint(name)) => {
                calibre_frontend::diagnostics::emit_error(
                    path.as_ref(),
                    &source.into(),
                    format!("Missing entry point: {name}"),
                    None,
                );
                Err("runtime error".into())
            }
            Err(other) => Err(other.to_string().into()),
        }
    }
}

pub struct RunResult {
    pub artifacts: CalibreArtifacts,
    pub return_value: RuntimeValue,
    pub vm: VM,
}

impl RunResult {
    pub fn vm(&self) -> &VM {
        &self.vm
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum CompileMode {
    Run,
    Test,
    Bench,
}

#[derive(Clone)]
pub struct CalibreEngine {
    vm_config: VMConfig,
    entry_name: String,
    source_path: Option<PathBuf>,
    package_metadata: Option<PackageMetadata>,
    prelude: Vec<String>,
    bindings: Vec<NativeBinding>,
    cache_enabled: bool,
    cache_dir: Option<PathBuf>,
    no_std: bool,
    suppress_output: bool,
    input_buffer: Vec<String>,
    type_check: bool,
    backend: MirBackend,
    included: Vec<PackagedProgramBlob>,
    build_script_bindings: Vec<JsonValue>,
    build_script_mode: bool,
}

impl Default for CalibreEngine {
    fn default() -> Self {
        Self {
            vm_config: VMConfig::default(),
            entry_name: "main".to_string(),
            source_path: None,
            package_metadata: None,
            prelude: Vec::new(),
            bindings: Vec::new(),
            cache_enabled: true,
            cache_dir: None,
            no_std: false,
            suppress_output: false,
            input_buffer: Vec::new(),
            type_check: true,
            backend: MirBackend::Interpreter,
            included: Vec::new(),
            build_script_bindings: Vec::new(),
            build_script_mode: false,
        }
    }
}

impl CalibreEngine {
    pub fn with_vm_config(mut self, config: VMConfig) -> Self {
        self.vm_config = config;
        self
    }

    pub fn with_no_std(mut self, no_std: bool) -> Self {
        self.no_std = no_std;
        self
    }

    pub fn with_entry_name(mut self, name: impl Into<String>) -> Self {
        self.entry_name = name.into();
        self
    }

    pub(crate) fn with_build_script_mode(mut self) -> Self {
        self.build_script_mode = true;
        self
    }

    pub fn with_source_path(mut self, path: impl Into<PathBuf>) -> Self {
        self.source_path = Some(path.into());
        self
    }

    pub fn with_package_metadata(mut self, metadata: PackageMetadata) -> Self {
        self.package_metadata = Some(metadata);
        self
    }

    pub fn with_cache_enabled(mut self, enabled: bool) -> Self {
        self.cache_enabled = enabled;
        self
    }

    pub fn with_cache_dir(mut self, path: impl Into<PathBuf>) -> Self {
        self.cache_dir = Some(path.into());
        self
    }

    pub fn with_suppress_output(mut self, suppress: bool) -> Self {
        self.suppress_output = suppress;
        self
    }

    pub fn with_input_buffer(mut self, input: Vec<String>) -> Self {
        self.input_buffer = input;
        self
    }

    pub fn with_type_check(mut self, type_check: bool) -> Self {
        self.type_check = type_check;
        self
    }

    pub fn with_backend(mut self, backend: MirBackend) -> Self {
        self.backend = backend;
        self
    }

    pub fn with_included(mut self, included: Vec<PackagedProgramBlob>) -> Self {
        self.included = included;
        self
    }

    pub fn with_build_script_bindings(mut self, bindings: Vec<JsonValue>) -> Self {
        self.build_script_bindings = bindings;
        self
    }

    pub fn build_script_bindings(&self) -> &[JsonValue] {
        &self.build_script_bindings
    }

    pub(crate) fn merged_native_bindings(&self) -> Result<Vec<JsonValue>, CalibreError> {
        let bindings = self
            .included
            .iter()
            .flat_map(|package| package.native_bindings.iter().cloned())
            .chain(self.build_script_bindings.iter().cloned())
            .collect::<Vec<_>>();

        let mut names = FxHashSet::default();
        let mut target_triple: Option<&str> = None;

        for binding in &bindings {
            let name = binding
                .get("name")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| {
                    CalibreError::invalid_build_data("unknown", "missing string field `name`")
                })?;

            if !names.insert(name) {
                return Err(CalibreError::invalid_build_data(
                    name,
                    "duplicate native binding name across project and packages",
                ));
            }

            let target = binding
                .get("selected_target")
                .and_then(JsonValue::as_object)
                .ok_or_else(|| CalibreError::invalid_build_data(name, "missing selected_target"))?;

            let triple = target
                .get("triple")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| CalibreError::invalid_build_data(name, "missing target triple"))?;

            if target_triple.is_some_and(|selected| selected != triple) {
                return Err(CalibreError::invalid_build_data(
                    name,
                    "native bindings use incompatible target triples",
                ));
            }

            target_triple = Some(triple);
        }

        Ok(bindings)
    }

    pub fn configured_native_libraries(
        &self,
        source_path: &Path,
    ) -> Result<FxHashMap<String, Option<String>>, CalibreError> {
        let bindings = self.merged_native_bindings()?;
        if bindings.is_empty() {
            return Ok(FxHashMap::default());
        }

        let project_root = if self.build_script_bindings.is_empty() {
            None
        } else {
            Some(
                ProjectContext::load(source_path)
                    .map_err(CalibreError::invalid_data)?
                    .ok_or(CalibreError::MissingPackageRoot)?
                    .root,
            )
        };
        let mut libraries = FxHashMap::default();

        for binding in &bindings {
            let name = binding
                .get("name")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| {
                    CalibreError::invalid_build_data("unknown", "missing string field `name`")
                })?;

            let target = binding
                .get("selected_target")
                .and_then(JsonValue::as_object)
                .ok_or_else(|| CalibreError::invalid_build_data(name, "missing selected_target"))?;

            let artifact = target
                .get("dynamic")
                .filter(|value| !value.is_null())
                .map(|recipe| {
                    let artifact = recipe
                        .get("artifact")
                        .and_then(JsonValue::as_str)
                        .ok_or_else(|| {
                            CalibreError::invalid_build_data(name, "missing dynamic artifact")
                        })?;
                    let artifact = PathBuf::from(artifact);
                    let artifact = if artifact.is_absolute() {
                        artifact
                    } else {
                        project_root
                            .as_ref()
                            .ok_or(CalibreError::MissingPackageRoot)?
                            .join(artifact)
                    };
                    Ok::<String, CalibreError>(artifact.to_string_lossy().into_owned())
                })
                .transpose()?;

            libraries.insert(name.to_owned(), artifact);
        }

        Ok(libraries)
    }

    #[allow(clippy::type_complexity)]
    pub fn configured_aot_native_libraries(
        &self,
    ) -> Result<(FxHashMap<String, Option<String>>, Vec<PathBuf>), CalibreError> {
        let native_bindings = self.merged_native_bindings()?;
        let mut bindings = FxHashMap::default();
        let mut static_artifacts = Vec::new();

        for binding in &native_bindings {
            let name = binding
                .get("name")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| {
                    CalibreError::invalid_build_data("unknown", "missing string field `name`")
                })?;

            let kind = binding
                .get("aot_kind")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| CalibreError::invalid_build_data(name, "missing aot_kind"))?;

            let artifact = binding
                .get("aot_artifact")
                .and_then(JsonValue::as_str)
                .ok_or_else(|| CalibreError::invalid_build_data(name, "missing aot_artifact"))?;

            let artifact = PathBuf::from(artifact);

            let library = match kind {
                "static" => {
                    if !static_artifacts.contains(&artifact) {
                        static_artifacts.push(artifact);
                    }
                    None
                }
                "dynamic" => Some(artifact.to_string_lossy().into_owned()),
                _ => return Err(CalibreError::invalid_build_data(name, "invalid aot_kind")),
            };

            bindings.insert(name.to_owned(), library);
        }

        Ok((bindings, static_artifacts))
    }

    pub fn package_metadata(&self) -> Option<&PackageMetadata> {
        self.package_metadata.as_ref()
    }

    pub fn add_input(&mut self, input: String) {
        self.input_buffer.push(input);
    }

    pub fn set_no_std(&mut self, no_std: bool) {
        self.no_std = no_std;
    }

    pub fn set_entry_name(&mut self, name: impl Into<String>) {
        self.entry_name = name.into();
    }

    pub fn add_prelude(&mut self, source: impl Into<String>) {
        self.prelude.push(source.into());
    }

    pub fn set_cache_enabled(&mut self, enabled: bool) {
        self.cache_enabled = enabled;
    }

    pub fn set_cache_dir(&mut self, path: impl Into<PathBuf>) {
        self.cache_dir = Some(path.into());
    }
}

impl CalibreEngine {
    pub(crate) fn install_bindings(&self, vm: &mut VM) {
        for binding in &self.bindings {
            if let Some(resolved) = resolve_binding_name(vm, &binding.name) {
                vm.variables.insert(resolved.clone(), binding.value.clone());
            }
        }
    }

    pub(crate) fn compose_source(&self, source: &str) -> String {
        if self.prelude.is_empty() {
            return source.to_string();
        }
        let mut out = String::new();
        for chunk in &self.prelude {
            out.push_str(chunk);
            if !chunk.ends_with('\n') {
                out.push('\n');
            }
        }
        out.push_str(source);
        out
    }
}

fn resolve_binding_name<'a>(vm: &'a VM, short_name: &str) -> Option<&'a VariableKey> {
    let candidates: Vec<&VariableKey> = vm
        .mappings
        .iter()
        .filter(|full| full.name() == short_name)
        .collect();

    if !candidates.is_empty() {
        return Some(candidates[0]);
    }

    None
}
