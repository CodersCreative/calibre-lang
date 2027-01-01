use crate::cli::{Backend, Verbosity};
use crate::commands::output_debug_info;
use crate::commands::repl::{Repl, ReplBuilder};
use crate::commands::utils::{aot_output_name, is_repl_file, package_metadata_from_project};
use crate::commands::watch::WatchConfig;
use calibre::CalibreEngine;
use calibre::building::build_script::{BuildScriptManager, NativeArtifactKind};
use calibre::{CalibreArtifacts, PackagedProgramBlob};
use calibre_bytecode::VMRegistry;
use calibre_frontend::config::ProjectContext;
use calibre_frontend::paths::resolve_run_targets;
use calibre_lir::VariableKey;
use calibre_mir::{MirBackend, tags::context::PackageMetadata};
use calibre_vm::{VM, config::VMConfig, value::RuntimeValue};
use derive_builder::Builder;
use smol::fs;
use std::process::exit;
use std::{error::Error, path::PathBuf};
use tracing::instrument;
use wasm_thread as thread;

#[derive(Builder, Debug)]
pub struct Run {
    paths: Vec<String>,
    example: Option<String>,
    verbosity: Option<Verbosity>,
    backend: Option<Backend>,
    no_std: Option<bool>,
    parallel: bool,
    program_args: Vec<String>,
    cache_enabled: bool,
    type_check: bool,
    readable: bool,
    watch: bool,
    race: bool,
    time: bool,
    profiling: bool,
    profiling_output: Option<PathBuf>,
    backtrace: bool,
}

impl Run {
    #[instrument]
    pub async fn execute(mut self) -> Result<(), Box<dyn Error>> {
        if self.race
            && self
                .backend
                .as_ref()
                .is_some_and(|backend| matches!(backend, Backend::Jit | Backend::Aot))
        {
            return Err("--race is only supported with the interpreter backend".into());
        }

        let mut targets = resolve_run_targets(
            ProjectContext::load_from_cwd().ok().flatten().as_ref(),
            self.paths,
            self.example,
        )?;

        if targets.is_empty() {
            return Repl::default().execute().await;
        }

        if self.watch {
            if targets.len() != 1 {
                // TODO Eventually allow it to watch many targets at once
                return Err("--watch requires exactly one target file".into());
            }

            let path = targets.pop().expect("Unreachable");
            let contents = fs::read_to_string(&path).await?;
            let project = ProjectContext::load(&path).map_err(|e| format!("config error: {e}"))?;

            return WatchConfig {
                path,
                contents,
                project,
                cache_enabled: self.cache_enabled,
                no_std: self.no_std,
                type_check: self.type_check,
                readable: self.readable,
                race: self.race,
                backend: self.backend.clone(),
                verbosity: self.verbosity.clone(),
                program_args: self.program_args.clone(),
                time: self.time,
                profiling: self.profiling,
                profiling_output: self.profiling_output.clone(),
                backtrace: self.backtrace,
            }
            .supervise();
        }

        let mut handles = Vec::new();
        self.parallel = self.parallel && targets.len() > 1;
        let mut build_scripts = BuildScriptManager::default();

        for (index, path) in targets.into_iter().enumerate() {
            let contents = fs::read_to_string(&path).await?;
            if is_repl_file(&contents) {
                return ReplBuilder::default()
                    .initial_session(contents.lines().skip(1).map(|x| x.to_string()).collect())
                    .build()?
                    .execute()
                    .await;
            }

            let project = ProjectContext::load(&path).map_err(|e| format!("config error: {e}"))?;

            let script_bindings = if self.backend.as_ref().is_some_and(|x| x == &Backend::Aot) {
                build_scripts.prepare_for_aot(project.as_ref())?
            } else {
                build_scripts.prepare_for_project(project.as_ref(), NativeArtifactKind::Dynamic)?
            };

            let mut run = RunSourceBuilder::default();
            run.path(path);
            run.contents(contents);
            run.entry_name(None);
            run.vm_config(project.as_ref().map(VMConfig::from).unwrap_or_default());
            run.package_metadata(package_metadata_from_project(project.as_ref()));
            run.cache_base_dir(project.as_ref().map(|p| p.root.clone()));
            run.included(PackagedProgramBlob::load(project.as_ref()));
            run.build_script_bindings(script_bindings);

            if let Some(project) = project
                && self.no_std.is_none()
            {
                self.no_std = Some(project.config.no_std);
            }

            run.no_std(self.no_std);
            run.cache(self.cache_enabled);
            run.verbosity(self.verbosity.clone().unwrap_or_default());
            run.backend(self.backend.clone().unwrap_or_default());
            run.program_args(self.program_args.clone());
            run.type_check(self.type_check);
            run.readable(self.readable);
            run.race(self.race);
            run.time(self.time);
            run.profiling(self.profiling);
            run.profiling_output(self.profiling_output.clone());
            run.backtrace(self.backtrace);

            let run = run.build()?;

            if self.parallel {
                handles.push(
                    thread::Builder::new()
                        .name(format!("calibre-{}", index))
                        .stack_size(128 * 1024 * 1024)
                        .spawn(move || {
                            smol::block_on(
                                async move { run.execute().await.map_err(|x| x.to_string()) },
                            )
                        })?,
                );
            } else {
                run.execute().await?
            }
        }

        let mut last_err = None;

        for handle in handles {
            match handle.join() {
                Ok(Err(err)) => last_err = Some(err.into()),
                Err(_) => last_err = Some("Error occured when joining process".into()),
                Ok(_) => {}
            }
        }

        if let Some(err) = last_err {
            Err(err)
        } else {
            Ok(())
        }
    }
}

#[derive(Debug, Builder)]
struct RunSource {
    contents: String,
    path: PathBuf,
    cache: bool,
    verbosity: Verbosity,
    backend: Backend,
    program_args: Vec<String>,
    entry_name: Option<String>,
    vm_config: VMConfig,
    package_metadata: Option<PackageMetadata>,
    cache_base_dir: Option<PathBuf>,
    no_std: Option<bool>,
    type_check: bool,
    readable: bool,
    race: bool,
    time: bool,
    profiling: bool,
    profiling_output: Option<PathBuf>,
    backtrace: bool,
    included: Vec<PackagedProgramBlob>,
    build_script_bindings: Vec<serde_json::Value>,
}

enum ExitOutcome {
    Continue,
    Code(i32),
    Fail(String),
}

impl ExitOutcome {
    pub fn get(vm: &VM, value: &RuntimeValue) -> Self {
        match value {
            RuntimeValue::Int(x) => ExitOutcome::Code(*x as i32),
            RuntimeValue::UInt(x) => ExitOutcome::Code(*x as i32),
            RuntimeValue::Byte(x) => ExitOutcome::Code(*x as i32),
            RuntimeValue::Option(None) => ExitOutcome::Code(1),
            RuntimeValue::Result(Err(slot)) => {
                ExitOutcome::Fail(RuntimeValue::from(slot).display(vm))
            }
            _ => ExitOutcome::Continue,
        }
    }
}

impl RunSource {
    async fn execute(self) -> Result<(), Box<dyn Error>> {
        let start = std::time::Instant::now();
        let mut engine = CalibreEngine::default()
            .with_vm_config(self.vm_config.clone())
            .with_source_path(self.path.to_path_buf())
            .with_cache_enabled(self.cache)
            .with_included(self.included)
            .with_build_script_bindings(self.build_script_bindings);

        if let Some(dir) = &self.cache_base_dir {
            engine = engine.with_cache_dir(dir.join("target").join("calibre"));
        } else {
            engine = engine.with_cache_dir(PathBuf::from("target/calibre"));
        }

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

        engine = engine.with_backend(MirBackend::from(self.backend.clone()));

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

        let vm_begin = start.elapsed();

        let entry_name = artifacts.entry_name.clone();
        let program_args = self.program_args.clone();
        let mut vm_config = self.vm_config;
        vm_config.race = self.race;
        vm_config.profiling = self.profiling;
        vm_config.profiling_output = self.profiling_output.clone();
        vm_config.backtrace = self.backtrace;

        let mut vm: VM = VM::new(
            VMRegistry::from(artifacts.lir.data.clone()),
            artifacts.mappings,
            vm_config.clone(),
        );

        let native_library_bindings = engine.configured_native_libraries(&self.path)?;
        vm.set_native_library_bindings(native_library_bindings.clone());
        vm.set_source_file_override(&self.path);
        vm.set_race_source(&self.path, &self.contents);

        vm.set_program_args(self.program_args.clone());

        if self.time {
            println!(
                "Bytecode - elapsed {}ms",
                start.elapsed().saturating_sub(vm_begin).as_millis()
            );
        }

        if self.verbosity.is_level(&Verbosity::Byte) {
            println!("Bytecode : ");
            println!("{}", vm.registry.as_ref());
        };

        match self.backend {
            #[cfg(feature = "cranelift")]
            Backend::Jit => {
                use calibre_cranelift::JitCompiler;

                let jit_begin = start.elapsed();

                let config = calibre_cranelift::CraneliftConfig {
                    max_per_thread: vm_config.async_max_per_thread,
                    stack_size: vm_config.thread_stack_size,
                    print_clif: self.verbosity.is_level(&Verbosity::Byte),
                    print_asm: false,
                };

                let jit = JitCompiler::new(
                    artifacts.lir.data,
                    artifacts.init_functions,
                    artifacts.fin_functions,
                    self.program_args,
                    self.path
                        .parent()
                        .map(|dir| dir.to_string_lossy().to_string()),
                    config,
                    native_library_bindings.clone(),
                )?;

                if self.time {
                    println!(
                        "Cranelift - elapsed {}ms",
                        start.elapsed().saturating_sub(jit_begin).as_millis()
                    );
                }

                let start_key = VariableKey::from("_start");

                if let Some(code_ptr) = jit.get_function(&start_key) {
                    let start_fn: extern "C" fn() = unsafe { std::mem::transmute(code_ptr) };
                    start_fn();
                } else {
                    return Err(String::from("Missing _start entry point in JIT").into());
                }

                if self.time {
                    println!("Finished - elapsed {}ms", start.elapsed().as_millis());
                }

                return Ok(());
            }
            #[cfg(not(feature = "cranelift"))]
            Backend::Jit => {
                return Err(
                    "Calibre was compiled without the 'cranelift' feature. Cannot use JIT backend."
                        .into(),
                );
            }
            #[cfg(feature = "cranelift")]
            Backend::Aot => {
                use crate::cli::Lto;
                use crate::commands::find_runtime_static_lib;
                use crate::commands::utils::aot_link_command_with_native;
                use calibre_cranelift::AotCompiler;
                use std::process::Command;

                let (native_bindings, native_artifacts) =
                    engine.configured_aot_native_libraries()?;

                let aot = AotCompiler::new(
                    &entry_name.to_string(),
                    artifacts.lir.data,
                    artifacts.init_functions,
                    artifacts.fin_functions,
                    self.path
                        .parent()
                        .map(|dir| dir.to_string_lossy().to_string()),
                    calibre_cranelift::CraneliftConfig {
                        max_per_thread: vm_config.async_max_per_thread,
                        stack_size: vm_config.thread_stack_size,
                        print_clif: self.verbosity.is_level(&Verbosity::Byte),
                        print_asm: self.verbosity.is_level(&Verbosity::Asm),
                    },
                    native_bindings,
                )?;

                let obj = aot.finish()?;

                let cache_dir = if let Some(ref dir) = self.cache_base_dir {
                    dir.join("target").join("calibre")
                } else {
                    PathBuf::from("target/calibre")
                };

                fs::create_dir_all(&cache_dir).await?;

                let obj_path = cache_dir.join(format!("{output_name}.o"));
                let bin_path = cache_dir.join(&output_name);

                fs::write(&obj_path, &obj).await?;

                let runtime_lib_path = find_runtime_static_lib()
                    .ok_or("Failed to locate calibre_runtime static library. Please build the runtime crate first with: cargo build --release -p calibre-runtime")?;

                let link_result = aot_link_command_with_native(
                    &obj_path,
                    &bin_path,
                    &runtime_lib_path,
                    Lto::Off,
                    &native_artifacts,
                )?
                .output();

                match link_result {
                    Ok(output) => {
                        if !output.status.success() {
                            let stderr = String::from_utf8_lossy(&output.stderr);
                            eprintln!("{}", stderr);

                            let _ = fs::remove_file(&obj_path).await;
                            return Err(format!("Linking failed: {}", stderr).into());
                        }
                    }
                    Err(e) => {
                        let _ = fs::remove_file(&obj_path).await;
                        return Err(format!("Failed to execute linker: {}", e).into());
                    }
                }

                let exec_result = Command::new(&bin_path).args(&program_args).status();

                match exec_result {
                    Ok(status) => {
                        if !status.success() {
                            eprintln!("Execution failed with exit code: {:?}", status.code());
                        }
                    }
                    Err(e) => {
                        eprintln!("Failed to execute: {}", e);
                    }
                };

                let _ = fs::remove_file(&obj_path).await;
                let _ = fs::remove_file(&bin_path).await;

                return Ok(());
            }
            #[cfg(not(feature = "cranelift"))]
            Backend::Aot => {
                return Err(
                    "Calibre was compiled without the 'cranelift' feature. Cannot use AOT backend."
                        .into(),
                );
            }
            Backend::Interpreter => {}
        }

        let vm_begin = start.elapsed();

        let mut ran = false;
        for (_, func_name) in artifacts.init_functions {
            if let Some(init_func) = vm.registry.functions.get(&func_name).cloned() {
                match vm.run(init_func.as_ref(), Vec::new()) {
                    Err(err) => {
                        if self.backtrace {
                            eprintln!("{}", vm.format_backtrace());
                        }

                        calibre_frontend::diagnostics::emit_calibre_error(
                            &self.path,
                            &self.contents,
                            &err,
                            None,
                        );

                        return Err("runtime error".into());
                    }
                    Ok(value) => {
                        ran = true;

                        match ExitOutcome::get(&vm, &value) {
                            ExitOutcome::Continue => {}
                            ExitOutcome::Code(code) => exit(code),
                            ExitOutcome::Fail(message) => {
                                return Err(message.into());
                            }
                        }
                    }
                }
            }
        }

        if !ran {
            if self.backtrace {
                eprintln!("{}", vm.format_backtrace());
            }

            calibre_frontend::diagnostics::emit_error(
                &self.path,
                &self.contents,
                format!("Missing @init fn or {} fn", entry_name),
                None,
            );

            return Err("runtime error".into());
        }

        let mut fin_code = 0;
        let mut fin_error = None;
        let mut fin_failure = None;

        for (_, func_name) in artifacts.fin_functions {
            if let Some(fin_func) = vm.registry.functions.get(&func_name).cloned() {
                match vm.run(fin_func.as_ref(), Vec::new()) {
                    Ok(value) => match ExitOutcome::get(&vm, &value) {
                        ExitOutcome::Continue => {}
                        ExitOutcome::Code(code) => fin_code = code,
                        ExitOutcome::Fail(message) => {
                            if fin_error.is_none() {
                                fin_error = Some(message);
                            }

                            fin_code = 1;
                        }
                    },
                    Err(err) => {
                        if fin_failure.is_none() {
                            fin_failure = Some(err);
                        }
                    }
                }
            }
        }

        if let Some(err) = fin_failure {
            if self.backtrace {
                eprintln!("{}", vm.format_backtrace());
            }

            calibre_frontend::diagnostics::emit_calibre_error(
                &self.path,
                &self.contents,
                &err,
                None,
            );

            return Err("runtime error".into());
        } else if let Some(message) = fin_error {
            return Err(message.into());
        } else if fin_code != 0 {
            exit(fin_code);
        }

        if self.time {
            println!(
                "VM - elapsed {}ms",
                start.elapsed().saturating_sub(vm_begin).as_millis()
            );

            println!("Finished - elapsed {}ms", start.elapsed().as_millis());
        }

        if self.profiling
            && let Some(folded_stacks) = vm.export_folded_stacks()
        {
            let output_path = self
                .profiling_output
                .unwrap_or_else(|| PathBuf::from("calibre.folded"));

            fs::write(&output_path, folded_stacks)
                .await
                .map_err(|e| format!("Failed to write profiling output: {}", e))?;

            println!("Profiling data written to {}", output_path.display());
        }

        Ok(())
    }
}
