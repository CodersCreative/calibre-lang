use crate::{CalibreArtifacts, CalibreEngine, CalibreError, RunResult, Timed};
use calibre_bytecode::VMRegistry;
use calibre_lir::VariableKey;
use calibre_lir::environment::{LirEnvironment, LirRegistry};
use calibre_mir::symbols::resolve::ResolutionOptions;
use calibre_mir::{environment::MiddleEnvironment, errors::MiddleErr, testing::Testing};
use calibre_parser::Parser;
#[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
use calibre_std::STD_DIR;
use calibre_vm::VM;
#[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
use include_dir;
use serde::{Deserialize, Serialize};
use std::path::{Path, PathBuf};
use tracing::{debug, instrument};
use ustr::Ustr;

#[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
use std::fs::{self, File};

const CACHE_FORMAT_VERSION: &str = "0.1.3";

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct CachedProgramBlob {
    entry_name: VariableKey,
    mappings: Vec<VariableKey>,
    lir_registry: LirRegistry,
    registry: VMRegistry,
    init_functions: Option<Vec<(i32, VariableKey)>>,
    fin_functions: Option<Vec<(i32, VariableKey)>>,
    testing: Option<Testing>,
    dep_hashes: Option<Vec<(PathBuf, String)>>,
}

pub trait CalibreStandalone {
    fn compile_file(self, path: impl AsRef<Path>) -> Result<CalibreArtifacts, CalibreError>;

    fn run_file(self, path: impl AsRef<Path>) -> Result<RunResult, CalibreError>;

    fn run_source(
        &self,
        source: impl Into<String>,
        readable: bool,
    ) -> Result<RunResult, CalibreError>;

    fn stdlib_cache_tag() -> String;

    fn cache_key(&self, full_source: &str) -> blake3::Hash;

    fn cache_root(&self) -> Option<PathBuf>;

    fn try_load_cached_program(
        &self,
        full_source: &str,
        readable: bool,
    ) -> Result<Option<CachedProgramBlob>, CalibreError>;

    fn store_cached_program(
        &self,
        full_source: &str,
        artifacts: &CalibreArtifacts,
        readable: bool,
    ) -> Result<(), CalibreError>;

    fn compile_cached_program_source(
        &self,
        source: impl Into<String>,
        include_tests: bool,
        readable: bool,
    ) -> Result<CalibreArtifacts, CalibreError>;

    fn compile_source(
        &self,
        source: impl Into<String>,
        include_tests: bool,
    ) -> Result<CalibreArtifacts, CalibreError>;
}

impl CalibreStandalone for CalibreEngine {
    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn compile_file(self, path: impl AsRef<Path>) -> Result<CalibreArtifacts, CalibreError> {
        let path = path.as_ref();
        self.with_source_path(path.to_path_buf())
            .compile_source(fs::read_to_string(path)?, false)
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn run_file(self, path: impl AsRef<Path>) -> Result<RunResult, CalibreError> {
        let path = path.as_ref();
        self.with_source_path(path.to_path_buf())
            .run_source(fs::read_to_string(path)?, false)
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn compile_file(self, _path: impl AsRef<Path>) -> Result<CalibreArtifacts, CalibreError> {
        Err(CalibreError::Io(std::io::Error::new(
            std::io::ErrorKind::Unsupported,
            "compile_file is not available without the 'cli' feature",
        )))
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn run_file(self, _path: impl AsRef<Path>) -> Result<RunResult, CalibreError> {
        Err(CalibreError::Io(std::io::Error::new(
            std::io::ErrorKind::Unsupported,
            "run_file is not available without the 'cli' feature",
        )))
    }

    #[instrument(skip_all, fields(source = ?self.source_path, entry = %self.entry_name))]
    fn run_source(
        &self,
        source: impl Into<String>,
        readable: bool,
    ) -> Result<RunResult, CalibreError> {
        let source = source.into();
        let full_source = self.compose_source(&source);
        let path = self
            .source_path
            .clone()
            .unwrap_or_else(|| PathBuf::from("<embedded>"));

        let artifacts = self.compile_cached_program_source(source, false, readable)?;

        let mut vm = VM::new(
            VMRegistry::from(artifacts.lir.data.clone()),
            artifacts.mappings.clone(),
            self.vm_config.clone(),
        );

        vm.set_native_library_bindings(self.configured_native_libraries(&path)?);
        vm.set_source_file_override(&path);

        vm.suppress_output = self.suppress_output;
        vm.input_buffer = self.input_buffer.iter().map(|x| Ustr::from(x)).collect();

        self.install_bindings(&mut vm);

        let Some(main) = vm.registry.functions.get(&artifacts.entry_name).cloned() else {
            return Err(CalibreError::MissingEntryPoint(
                artifacts.entry_name.to_string(),
            ));
        };

        Ok(RunResult {
            artifacts,
            return_value: vm.run(main.as_ref(), Vec::new()).map_err(|error| {
                let error_path = path.to_path_buf();

                #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
                let error_contents = if error_path != path {
                    fs::read_to_string(&error_path).unwrap_or_else(|_| full_source.clone())
                } else {
                    full_source.clone()
                };

                #[cfg(any(
                    not(all(feature = "cli", not(target_arch = "wasm32"))),
                    target_arch = "wasm32"
                ))]
                let error_contents = full_source.clone();

                CalibreError::Runtime {
                    path: error_path,
                    contents: error_contents,
                    error: Box::new(error),
                }
            })?,
            vm,
        })
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn stdlib_cache_tag() -> String {
        let mut hasher = blake3::Hasher::new();

        fn hash_dir(dir: &include_dir::Dir, hasher: &mut blake3::Hasher, prefix: &str) {
            for entry in dir.entries() {
                let path = format!("{}/{}", prefix, entry.path().display());
                match entry {
                    include_dir::DirEntry::Dir(subdir) => {
                        hash_dir(subdir, hasher, &path);
                    }
                    include_dir::DirEntry::File(file) => {
                        hasher.update(path.as_bytes());
                        if let Some(contents) = file.contents_utf8() {
                            hasher.update(contents.as_bytes());
                        }
                    }
                }
            }
        }

        hash_dir(&STD_DIR, &mut hasher, "src");

        hasher.finalize().to_string()
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn stdlib_cache_tag() -> String {
        "wasm-stdlib-tag".to_string()
    }

    fn cache_key(&self, full_source: &str) -> blake3::Hash {
        let path = self
            .source_path
            .as_ref()
            .map(|p| p.to_string_lossy().to_string())
            .unwrap_or_default();

        let package = self
            .package_metadata
            .as_ref()
            .map(|p| {
                format!(
                    "{}:{}:{}:{}:{}:{}:{}:{}",
                    p.name,
                    p.version,
                    p.description,
                    p.license,
                    p.repository,
                    p.homepage,
                    p.src,
                    p.root
                )
            })
            .unwrap_or_default();

        let include_hash = if self.included.is_empty() {
            String::new()
        } else {
            let mut hasher = blake3::Hasher::new();

            for manifest in &self.included {
                let serialized =
                    bincode_next::serde::encode_to_vec(manifest, bincode_next::config::standard())
                        .unwrap_or_default();
                hasher.update(&serialized);
            }

            hasher.finalize().to_hex().to_string()
        };

        blake3::hash(
            format!(
                "{}:{}:{}:{}:{}:{}:{}:{}",
                CACHE_FORMAT_VERSION,
                env!("CARGO_PKG_VERSION"),
                self.entry_name,
                path,
                package,
                Self::stdlib_cache_tag(),
                include_hash,
                full_source
            )
            .as_bytes(),
        )
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn cache_root(&self) -> Option<PathBuf> {
        use calibre_frontend::config::ProjectContext;

        if let Some(path) = &self.cache_dir {
            return Some(path.clone());
        }

        if let Some(path) = &self.source_path
            && let Ok(Some(project)) = ProjectContext::load(path)
        {
            return Some(project.root.join("target").join("calibre").join("bins"));
        }

        let cwd = std::env::current_dir().ok()?;
        Some(cwd.join("target").join("calibre").join("bins"))
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn cache_root(&self) -> Option<PathBuf> {
        self.cache_dir.clone()
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn try_load_cached_program(
        &self,
        full_source: &str,
        readable: bool,
    ) -> Result<Option<CachedProgramBlob>, CalibreError> {
        let Some(root) = self.cache_root() else {
            return Ok(None);
        };

        let key = self.cache_key(full_source);
        let extension = if readable { "jcalb" } else { "calb" };
        let path =
            root.join(env!("CARGO_PKG_VERSION"))
                .join(format!("{}.{}", key.to_hex(), extension));

        let file = match File::open(&path) {
            Ok(file) => file,
            Err(err) if err.kind() == std::io::ErrorKind::NotFound => return Ok(None),
            Err(err) => return Err(CalibreError::Io(err)),
        };

        let mut reader = std::io::BufReader::new(file);

        if readable {
            match serde_json::from_reader::<_, CachedProgramBlob>(&mut reader) {
                Ok(cache) => return Ok(Some(cache)),
                Err(_) => {
                    let _ = fs::remove_file(&path);
                    return Ok(None);
                }
            }
        }

        match bincode_next::serde::decode_from_reader::<CachedProgramBlob, _, _>(
            &mut reader,
            bincode_next::config::standard(),
        ) {
            Ok(cache) => Ok(Some(cache)),
            Err(_) => {
                let _ = fs::remove_file(&path);
                Ok(None)
            }
        }
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn try_load_cached_program(
        &self,
        _full_source: &str,
        _readable: bool,
    ) -> Result<Option<CachedProgramBlob>, CalibreError> {
        Ok(None)
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn store_cached_program(
        &self,
        full_source: &str,
        artifacts: &CalibreArtifacts,
        readable: bool,
    ) -> Result<(), CalibreError> {
        let Some(root) = self.cache_root() else {
            return Ok(());
        };

        let key = self.cache_key(full_source);
        let dir = root.join(env!("CARGO_PKG_VERSION"));
        fs::create_dir_all(&dir)?;
        let extension = if readable { "jcalb" } else { "calb" };
        let path = dir.join(format!("{}.{}", key.to_hex(), extension));
        let file = File::create(path)?;

        let mut writer = std::io::BufWriter::new(file);

        let dep_hashes = artifacts
            .deps
            .iter()
            .filter_map(|path| {
                fs::read(path)
                    .ok()
                    .map(|contents| (path.clone(), blake3::hash(&contents).to_hex().to_string()))
            })
            .collect();

        let cache = CachedProgramBlob {
            entry_name: artifacts.entry_name.clone(),
            mappings: artifacts.mappings.clone(),
            lir_registry: artifacts.lir.data.clone(),
            registry: VMRegistry::from(artifacts.lir.data.clone()),
            init_functions: Some(artifacts.init_functions.clone()),
            fin_functions: Some(artifacts.fin_functions.clone()),
            testing: Some(artifacts.testing.clone()),
            dep_hashes: Some(dep_hashes),
        };

        if readable {
            serde_json::to_writer_pretty(&mut writer, &cache)
                .map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))
                .map_err(CalibreError::Io)?;
        } else {
            bincode_next::serde::encode_into_std_write(
                &cache,
                &mut writer,
                bincode_next::config::standard(),
            )
            .map_err(|e| std::io::Error::new(std::io::ErrorKind::InvalidData, e))
            .map_err(CalibreError::Io)?;
        }
        Ok(())
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn store_cached_program(
        &self,
        _full_source: &str,
        _artifacts: &CalibreArtifacts,
        _readable: bool,
    ) -> Result<(), CalibreError> {
        Ok(())
    }

    #[instrument(skip_all, fields(enabled = self.cache_enabled))]
    fn compile_cached_program_source(
        &self,
        source: impl Into<String>,
        include_tests: bool,
        readable: bool,
    ) -> Result<CalibreArtifacts, CalibreError> {
        let start = std::time::Instant::now();

        let input = source.into();
        let full_source = self.compose_source(&input);

        if self.cache_enabled
            && let Some(mut cached) = self.try_load_cached_program(&full_source, readable)?
            && self.deps_unchanged(&cached)
        {
            if !include_tests {
                cached.lir_registry = cached.lir_registry.eliminate_dead_code(
                    cached
                        .init_functions
                        .clone()
                        .unwrap_or_default()
                        .into_iter()
                        .map(|x| x.1)
                        .chain(
                            cached
                                .fin_functions
                                .clone()
                                .unwrap_or_default()
                                .into_iter()
                                .map(|x| x.1),
                        )
                        .collect(),
                    include_tests,
                );
            }

            debug!("loaded program from cache");
            return Ok(CalibreArtifacts {
                cache_elapsed: Some(start.elapsed()),
                ast: None,
                mir: None,
                lir: Timed::from(cached.lir_registry),
                mappings: cached.mappings,
                entry_name: cached.entry_name,
                init_functions: cached.init_functions.unwrap_or_default(),
                fin_functions: cached.fin_functions.unwrap_or_default(),
                testing: cached.testing.unwrap_or_default(),
                deps: cached
                    .dep_hashes
                    .unwrap_or_default()
                    .into_iter()
                    .map(|(path, _)| path)
                    .collect(),
            });
        }

        let cache_elapsed = start.elapsed();

        let mut artifacts = self.compile_source(&input, true)?;

        let start = std::time::Instant::now();

        if self.cache_enabled {
            self.store_cached_program(&full_source, &artifacts, readable)?;
        }

        artifacts.cache_elapsed = Some(start.elapsed() + cache_elapsed);

        if !include_tests {
            artifacts.lir.data = artifacts.lir.data.eliminate_dead_code(
                artifacts
                    .init_functions
                    .clone()
                    .into_iter()
                    .map(|x| x.1)
                    .chain(artifacts.fin_functions.clone().into_iter().map(|x| x.1))
                    .collect(),
                include_tests,
            );
        }

        Ok(artifacts)
    }

    #[instrument(skip_all, fields(source = ?self.source_path))]
    fn compile_source(
        &self,
        source: impl Into<String>,
        include_tests: bool,
    ) -> Result<CalibreArtifacts, CalibreError> {
        let start = std::time::Instant::now();

        let input = source.into();
        let full_source = self.compose_source(&input);
        let path = self
            .source_path
            .clone()
            .unwrap_or_else(|| PathBuf::from("<embedded>"));

        let mut parser = Parser::default();
        parser.set_source_path(Some(path.clone()));

        let ast = parser.produce_ast(&full_source);
        let ast_elapsed = start.elapsed();
        if !parser.errors.is_empty() {
            return Err(CalibreError::Parse {
                path,
                contents: full_source,
                errors: parser.errors,
            });
        }

        let included = self.included.iter().map(|x| x.manifest.clone()).collect();

        let (mut env, scope, mut mir) = if self.build_script_mode {
            MiddleEnvironment::new_and_evaluate_for_build_script(
                ast.clone(),
                path.clone(),
                included,
                self.no_std,
                self.type_check,
            )
        } else if let Some(metadata) = &self.package_metadata {
            MiddleEnvironment::new_and_evaluate_with_package(
                ast.clone(),
                path.clone(),
                Some(metadata.clone()),
                included,
                self.no_std,
                self.type_check,
            )
        } else {
            MiddleEnvironment::new_and_evaluate(
                ast.clone(),
                path.clone(),
                included,
                self.no_std,
                self.type_check,
            )
        };

        let mir_elapsed = start.elapsed().saturating_sub(ast_elapsed);

        let mir_errors = env.context.take_errors();
        if !mir_errors.is_empty() {
            return Err(CalibreError::Middle {
                path,
                ast_artifacts: Some(Box::new(ast)),
                contents: full_source,
                error: Box::new(MiddleErr::Multiple(mir_errors)),
            });
        }

        mir.inline_calls(20);
        debug!("MIR construction completed");

        let entry_name = env
            .resolve(scope, &self.entry_name, ResolutionOptions::idents())
            .map_err(|e| CalibreError::Middle {
                path: path.clone(),
                ast_artifacts: Some(Box::new(ast.clone())),
                contents: full_source.clone(),
                error: Box::new(e),
            })?
            .unwrap_variable();

        let mut init_functions = std::mem::take(&mut env.tagging.init_functions);

        if !init_functions.iter().any(|x| x.1 == entry_name) {
            init_functions.push((0, entry_name.clone()));
        }

        init_functions.sort_by_key(|a| a.0);

        let mut fin_functions = std::mem::take(&mut env.tagging.fin_functions);
        fin_functions.sort_by_key(|a| a.0);

        let testing = std::mem::take(&mut env.testing);

        let mut lir = LirEnvironment::lower(&env, mir.clone());

        for registry in &self.included {
            lir.append(registry.program.clone());
        }

        lir = lir.eliminate_dead_code(
            init_functions
                .clone()
                .into_iter()
                .map(|x| x.1)
                .chain(fin_functions.clone().into_iter().map(|x| x.1))
                .collect(),
            include_tests,
        );

        let lir_elapsed = start.elapsed().saturating_sub(mir_elapsed);

        let deps = self.collect_deps(&env, &path);

        Ok(CalibreArtifacts {
            cache_elapsed: None,
            ast: Some(Timed {
                data: ast,
                elapsed: ast_elapsed,
            }),
            mir: Some(Timed {
                data: mir,
                elapsed: mir_elapsed,
            }),
            lir: Timed {
                data: lir.clone(),
                elapsed: lir_elapsed,
            },
            mappings: env.symbols.variables.keys().cloned().collect(),
            entry_name,
            init_functions,
            fin_functions,
            testing,
            deps,
        })
    }
}

impl CalibreEngine {
    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn deps_unchanged(&self, cached: &CachedProgramBlob) -> bool {
        let Some(dep_hashes) = &cached.dep_hashes else {
            return true;
        };

        dep_hashes.iter().all(|(path, expected)| {
            fs::read(path)
                .map(|contents| blake3::hash(&contents).to_hex().to_string() == *expected)
                .unwrap_or(false)
        })
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn deps_unchanged(&self, _cached: &CachedProgramBlob) -> bool {
        true
    }

    #[cfg(all(feature = "cli", not(target_arch = "wasm32")))]
    fn collect_deps(&self, env: &MiddleEnvironment, entry: &Path) -> Vec<PathBuf> {
        let mut deps: Vec<PathBuf> = env
            .scoping
            .scopes
            .iter()
            .map(|scope| scope.get().path.clone())
            .filter(|path| path.is_file())
            .collect();

        if entry.is_file() {
            deps.push(entry.to_path_buf());
        }

        deps.sort();
        deps.dedup();
        deps
    }

    #[cfg(any(
        not(all(feature = "cli", not(target_arch = "wasm32"))),
        target_arch = "wasm32"
    ))]
    fn collect_deps(&self, _env: &MiddleEnvironment, _entry: &Path) -> Vec<PathBuf> {
        Vec::new()
    }
}
