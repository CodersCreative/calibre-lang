use crate::cli::{Backend, Verbosity};
use crate::commands::utils::package_metadata_from_project;
use calibre::{CalibreArtifacts, CalibreEngine, PackagedProgramBlob};
use calibre_frontend::config::ProjectContext;
use calibre_vm::config::VMConfig;
use clap::ValueEnum;
use notify::{RecursiveMode, Watcher};
use rustc_hash::FxHashSet;
use std::error::Error;
use std::path::{Path, PathBuf};
use std::process::{Child, Command};
use std::sync::mpsc::{self, RecvTimeoutError};
use std::time::Duration;
use tracing::warn;

pub struct WatchConfig {
    pub path: PathBuf,
    pub contents: String,
    pub project: Option<ProjectContext>,
    pub cache_enabled: bool,
    pub no_std: Option<bool>,
    pub type_check: bool,
    pub readable: bool,
    pub race: bool,
    pub backend: Option<Backend>,
    pub verbosity: Option<Verbosity>,
    pub program_args: Vec<String>,
    pub time: bool,
    pub profiling: bool,
    pub profiling_output: Option<PathBuf>,
    pub backtrace: bool,
}

impl WatchConfig {
    pub fn supervise(mut self) -> Result<(), Box<dyn Error>> {
        let (tx, rx) = mpsc::channel::<Vec<PathBuf>>();
        let mut watcher =
            notify::recommended_watcher(move |res: notify::Result<notify::Event>| {
                if let Ok(event) = res
                    && !matches!(event.kind, notify::EventKind::Access(_))
                {
                    let _ = tx.send(event.paths);
                }
            })?;

        let mut deps = normalize_deps(self.refresh_deps(), &self.path);
        let mut dep_set: FxHashSet<PathBuf> = deps.iter().cloned().collect();

        let mut watched = FxHashSet::default();
        sync_watches(&mut watcher, &mut watched, &deps);

        let mut child = Some(self.spawn_child()?);

        println!(
            "running {} ({} file(s) being watched)",
            self.path.display(),
            dep_set.len()
        );

        let mut reload_pending = false;

        loop {
            match rx.recv_timeout(Duration::from_millis(100)) {
                Ok(paths) => {
                    if paths.iter().any(|path| dep_set.contains(path)) {
                        reload_pending = true;
                    }
                }
                Err(RecvTimeoutError::Timeout) => {}
                Err(RecvTimeoutError::Disconnected) => break,
            }

            if let Some(status) = child
                .as_mut()
                .and_then(|child| child.try_wait().ok().flatten())
            {
                println!("program exited ({status}), waiting for changes");
                child = None;
            }

            if reload_pending {
                while rx.recv_timeout(Duration::from_millis(150)).is_ok() {}
                reload_pending = false;

                println!("change detected, restarting...");

                if let Some(mut child) = child.take() {
                    let _ = child.kill();
                    let _ = child.wait();
                }

                self.contents = std::fs::read_to_string(&self.path)?;

                deps = normalize_deps(self.refresh_deps(), &self.path);
                dep_set = deps.iter().cloned().collect();
                sync_watches(&mut watcher, &mut watched, &deps);

                child = Some(self.spawn_child()?);
            }
        }

        if let Some(mut child) = child {
            let _ = child.kill();
            let _ = child.wait();
        }

        Ok(())
    }

    fn build_engine(&self) -> CalibreEngine {
        let mut vm_config = self
            .project
            .as_ref()
            .map(VMConfig::from)
            .unwrap_or_default();

        vm_config.race = self.race;

        let mut engine = CalibreEngine::default()
            .with_vm_config(vm_config)
            .with_source_path(self.path.clone())
            .with_cache_enabled(self.cache_enabled)
            .with_included(PackagedProgramBlob::load(self.project.as_ref()));

        if let Some(metadata) = package_metadata_from_project(self.project.as_ref()) {
            engine = engine.with_package_metadata(metadata);
        }

        if let Some(dir) = self.project.as_ref().map(|p| p.root.clone()) {
            engine = engine.with_cache_dir(dir.join("target").join("calibre"));
        } else {
            engine = engine.with_cache_dir(PathBuf::from("target/calibre"));
        }

        let mut no_std = self.no_std;

        if let Some(project) = &self.project
            && no_std.is_none()
        {
            no_std = Some(project.config.no_std);
        }

        if let Some(no_std) = no_std {
            engine = engine.with_no_std(no_std);
        }

        engine.with_type_check(self.type_check)
    }

    fn refresh_deps(&self) -> Vec<PathBuf> {
        let engine = self.build_engine();

        match CalibreArtifacts::compile_and_output_errors(
            &engine,
            &self.path,
            self.verbosity
                .as_ref()
                .is_some_and(|v| v.is_level(&Verbosity::Ast)),
            self.cache_enabled,
            self.contents.clone(),
            self.readable,
            false,
        ) {
            Ok(artifacts) => artifacts.deps,
            Err(_) => vec![self.path.clone()],
        }
    }

    fn spawn_child(&self) -> Result<Child, Box<dyn Error>> {
        let exe = std::env::current_exe()?;
        let mut cmd = Command::new(exe);

        if self.backtrace {
            cmd.arg("--backtrace");
        }

        cmd.arg("run");

        if !self.cache_enabled {
            cmd.arg("--no-cache");
        }

        if self.race {
            cmd.arg("--race");
        }

        if let Some(backend) = &self.backend
            && let Some(name) = backend
                .to_possible_value()
                .map(|v| v.get_name().to_string())
        {
            cmd.arg("--backend").arg(name);
        }

        if !self.type_check {
            cmd.arg("--no-type-check");
        }

        if self.readable {
            cmd.arg("--readable");
        }

        if self.time {
            cmd.arg("--time");
        }

        if self.profiling {
            cmd.arg("--profile");
        }

        if let Some(output) = &self.profiling_output {
            cmd.arg("--profile-output").arg(output);
        }

        if let Some(verbosity) = &self.verbosity
            && let Some(name) = verbosity
                .to_possible_value()
                .map(|v| v.get_name().to_string())
        {
            cmd.arg("--verbosity").arg(name);
        }

        cmd.arg(&self.path);

        if !self.program_args.is_empty() {
            cmd.arg("--");
            cmd.args(&self.program_args);
        }

        Ok(cmd.spawn()?)
    }
}

fn sync_watches(
    watcher: &mut notify::RecommendedWatcher,
    watched: &mut FxHashSet<PathBuf>,
    deps: &[PathBuf],
) {
    let next = deps
        .iter()
        .filter_map(|path| {
            path.parent().map(|dir| {
                if dir.as_os_str().is_empty() {
                    PathBuf::from(".")
                } else {
                    dir.to_path_buf()
                }
            })
        })
        .collect();

    for path in watched.difference(&next) {
        let _ = watcher.unwatch(path);
    }

    for path in next.difference(watched) {
        if let Err(err) = watcher.watch(path, RecursiveMode::NonRecursive) {
            warn!("watch: failed to watch {}: {err}", path.display());
        }
    }

    *watched = next;
}

fn normalize_deps(mut deps: Vec<PathBuf>, entry: impl AsRef<Path>) -> Vec<PathBuf> {
    deps.push(entry.as_ref().to_path_buf());

    deps = deps
        .into_iter()
        .map(|path| path.canonicalize().unwrap_or(path))
        .collect();

    deps.sort();
    deps.dedup();

    deps
}
