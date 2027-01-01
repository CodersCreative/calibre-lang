use crate::cli::{BuildArgs, BuildOutputType, Lto, Verbosity};
use crate::commands::utils::aot_output_name;
use crate::commands::{
    output_debug_info,
    utils::{executable_name, install_binary_name, package_metadata_from_project},
};
use calibre::CalibreEngine;
use calibre::building::build_script::BuildScriptManager;
use calibre::{CalibreArtifacts, PackagedProgramBlob};
use calibre_frontend::config::ProjectContext;
use calibre_frontend::paths::resolve_run_targets;
use calibre_mir::{MirBackend, tags::context::PackageMetadata};
use calibre_vm::config::VMConfig;
use derive_builder::Builder;
use serde_json::Value as JsonValue;
use smol::fs;
use std::{error::Error, path::PathBuf};
use tracing::instrument;
use wasm_thread as thread;

#[derive(Builder, Debug)]
pub struct Build {
    paths: Vec<String>,
    example: Option<String>,
    verbosity: Option<Verbosity>,
    no_std: Option<bool>,
    parallel: bool,
    cache_enabled: bool,
    type_check: bool,
    readable: bool,
    time: bool,
    output_type: Option<BuildOutputType>,
    out: Option<String>,
    lto: Lto,
    install_dir: Option<PathBuf>,
}

impl BuildArgs {
    #[allow(clippy::wrong_self_convention)]
    pub fn to_build(self, install_dir: Option<PathBuf>) -> Result<Build, Box<dyn Error>> {
        BuildBuilder::default()
            .paths(self.paths)
            .example(self.example)
            .verbosity(self.verbosity)
            .no_std(self.no_std)
            .parallel(!self.sequential)
            .cache_enabled(!self.no_cache)
            .type_check(!self.no_type_check)
            .readable(self.readable)
            .time(self.time)
            .output_type(self.output_type)
            .out(self.out)
            .lto(self.lto)
            .install_dir(install_dir)
            .build()
            .map_err(|e| e.into())
    }
}

impl Build {
    #[instrument]
    pub async fn execute(mut self) -> Result<(), Box<dyn Error>> {
        let targets = resolve_run_targets(
            ProjectContext::load_from_cwd().ok().flatten().as_ref(),
            self.paths,
            self.example,
        )?;

        if targets.is_empty() {
            return Err("No targets to build".into());
        }

        let mut handles = Vec::new();
        let mut build_scripts = BuildScriptManager::default();

        for (index, path) in targets.into_iter().enumerate() {
            let contents = fs::read_to_string(&path).await?;
            let project = ProjectContext::load(&path).map_err(|e| format!("config error: {e}"))?;
            let script_bindings = build_scripts.prepare_for_aot(project.as_ref())?;

            let mut build = BuildSourceBuilder::default();
            build.path(path);
            build.contents(contents);
            build.entry_name(None);
            build.vm_config(project.as_ref().map(VMConfig::from).unwrap_or_default());
            build.package_metadata(package_metadata_from_project(project.as_ref()));
            build.cache_base_dir(project.as_ref().map(|p| p.root.clone()));
            build.included(PackagedProgramBlob::load(project.as_ref()));
            build.build_script_bindings(script_bindings);

            if let Some(project) = project
                && self.no_std.is_none()
            {
                self.no_std = Some(project.config.no_std);
            }

            build.no_std(self.no_std);
            build.cache(self.cache_enabled);
            build.verbosity(self.verbosity.clone().unwrap_or_default());
            build.type_check(self.type_check);
            build.readable(self.readable);
            build.time(self.time);
            build.out(self.out.clone());
            build.output_type(if self.install_dir.is_some() {
                BuildOutputType::Binary
            } else {
                self.output_type.clone().unwrap_or_default()
            });
            build.lto(self.lto);
            build.install_dir(self.install_dir.clone());

            let build = build.build()?;
            if self.parallel {
                handles.push(
                    thread::Builder::new()
                        .name(format!("calibre-{}", index))
                        .stack_size(128 * 1024 * 1024)
                        .spawn(move || {
                            smol::block_on(async move {
                                build.execute().await.map_err(|x| x.to_string())
                            })
                        })?,
                );
            } else {
                build.execute().await?
            }
        }

        for handle in handles {
            match handle.join() {
                Ok(Ok(())) => {}
                Ok(Err(e)) => return Err(e.into()),
                Err(_) => return Err("parallel build task panicked".into()),
            }
        }

        Ok(())
    }
}

#[derive(Debug, Builder)]
struct BuildSource {
    contents: String,
    path: PathBuf,
    cache: bool,
    verbosity: Verbosity,
    entry_name: Option<String>,
    vm_config: VMConfig,
    package_metadata: Option<PackageMetadata>,
    cache_base_dir: Option<PathBuf>,
    no_std: Option<bool>,
    type_check: bool,
    readable: bool,
    time: bool,
    out: Option<String>,
    output_type: BuildOutputType,
    lto: Lto,
    install_dir: Option<PathBuf>,
    included: Vec<PackagedProgramBlob>,
    build_script_bindings: Vec<JsonValue>,
}

impl BuildSource {
    async fn execute(self) -> Result<(), Box<dyn Error>> {
        let mut engine = CalibreEngine::default()
            .with_vm_config(self.vm_config.clone())
            .with_source_path(self.path.to_path_buf())
            .with_cache_enabled(self.cache)
            .with_included(self.included)
            .with_build_script_bindings(self.build_script_bindings);

        let cache_dir = if let Some(dir) = &self.cache_base_dir {
            dir.join("target").join("calibre")
        } else {
            PathBuf::from("target/calibre")
        };

        engine = engine.with_cache_dir(cache_dir.clone());

        let output_name = aot_output_name(&self.path, self.package_metadata.as_ref());

        if let Some(metadata) = self.package_metadata {
            engine = engine.with_package_metadata(metadata);
        }

        if let Some(name) = self.entry_name {
            engine = engine.with_entry_name(name);
        }

        if let Some(no_std) = self.no_std {
            engine = engine.with_no_std(no_std);
        }

        engine = engine.with_type_check(self.type_check);
        engine = engine.with_backend(MirBackend::Aot);

        let artifacts = CalibreArtifacts::compile_and_output_errors(
            &engine,
            &self.path,
            self.verbosity.is_level(&Verbosity::Ast),
            self.cache,
            self.contents.clone(),
            self.readable,
            false,
        )?;

        output_debug_info(&artifacts, &self.verbosity, self.time);

        #[cfg(feature = "cranelift")]
        {
            use crate::commands::find_runtime_static_lib;
            use crate::commands::utils::aot_link_command_with_native;
            use calibre_cranelift::AotCompiler;

            let (native_bindings, native_artifacts) = engine.configured_aot_native_libraries()?;
            let aot = AotCompiler::new(
                &artifacts.entry_name.to_string(),
                artifacts.lir.data,
                artifacts.init_functions,
                artifacts.fin_functions,
                self.path
                    .parent()
                    .map(|dir| dir.to_string_lossy().to_string()),
                calibre_cranelift::CraneliftConfig {
                    max_per_thread: self.vm_config.async_max_per_thread,
                    stack_size: self.vm_config.thread_stack_size,
                    print_clif: self.verbosity.is_level(&Verbosity::Byte),
                    print_asm: self.verbosity.is_level(&Verbosity::Asm),
                },
                native_bindings,
            )?;

            let obj = aot.finish()?;

            fs::create_dir_all(&cache_dir).await?;

            let install_name = self
                .install_dir
                .as_ref()
                .map(|_| install_binary_name(self.out.as_deref(), &output_name));

            let obj_path = if let Some(out) = self.out {
                cache_dir.join(out)
            } else {
                cache_dir.join(format!("{output_name}.o"))
            };

            fs::write(&obj_path, &obj).await?;

            if self.output_type == BuildOutputType::Binary {
                let bin_path = if let Some(dir) = &self.install_dir {
                    fs::create_dir_all(dir).await?;
                    dir.join(executable_name(
                        install_name.as_deref().unwrap_or(&output_name),
                    ))
                } else {
                    obj_path.with_extension("")
                };

                let runtime_lib_path = find_runtime_static_lib().ok_or(
                    "Failed to locate calibre_runtime static library. Please build the runtime crate first with: cargo build --release -p calibre-runtime",
                )?;

                let link_result = aot_link_command_with_native(
                    &obj_path,
                    &bin_path,
                    &runtime_lib_path,
                    self.lto,
                    &native_artifacts,
                )?
                .output();

                match link_result {
                    Ok(output) => {
                        if !output.status.success() {
                            let stderr = String::from_utf8_lossy(&output.stderr);
                            return Err(format!("Linking failed: {}", stderr).into());
                        }
                        if self.install_dir.is_some() {
                            println!("Installed binary to {}", bin_path.display());
                        } else {
                            println!("Binary written to {}", bin_path.display());
                        }
                    }
                    Err(e) => {
                        return Err(format!("Failed to execute linker: {}", e).into());
                    }
                }
            } else {
                println!(
                    "Object file written to {} (use `--output-type binary` to get a binary instead)",
                    obj_path.display()
                );
            }
        }

        #[cfg(not(feature = "cranelift"))]
        {
            return Err(
                "Calibre was compiled without the 'cranelift' feature. Cannot use build command."
                    .into(),
            );
        }

        Ok(())
    }
}
