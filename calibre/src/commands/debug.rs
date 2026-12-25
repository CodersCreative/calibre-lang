use crate::commands::utils::package_metadata_from_project;
use calibre::{CalibreArtifacts, CalibreEngine, PackagedProgramBlob};
use calibre_bytecode::VMRegistry;
use calibre_frontend::{config::ProjectContext, paths::resolve_run_targets};
use calibre_vm::{
    VM,
    config::VMConfig,
    debug::{
        Breakpoint, DebugCommand, DebugEvent, DebugInbound, DebugOutbound, DebugRequest,
        DebugSession, DebugSessionHandle, SourceText, StepOptions, StopReason,
    },
};
use derive_builder::Builder;
use rustc_hash::FxHashMap;
use serde_json::{Value, json};
use std::{
    error::Error,
    io::{BufRead, BufReader, Read, Write},
    path::PathBuf,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
        mpsc,
    },
    thread,
    time::Duration,
};
use ustr::Ustr;

#[derive(Builder, Debug)]
pub struct Debug {
    pub path: Option<String>,
    pub example: Option<String>,
    pub program_args: Vec<String>,
    pub no_std: Option<bool>,
    pub no_type_check: bool,
    pub stop_on_entry: bool,
}

impl Debug {
    pub async fn execute(self) -> Result<(), Box<dyn Error>> {
        let targets = resolve_run_targets(
            ProjectContext::load_from_cwd().ok().flatten().as_ref(),
            self.path.clone().into_iter().collect(),
            self.example.clone(),
        )?;

        let Some(path) = targets.into_iter().next() else {
            return Err("no Calibre source file found: pass a .cal path or use --example".into());
        };

        let contents = std::fs::read_to_string(&path)?;
        let project = ProjectContext::load(&path).ok().flatten();

        let mut engine = CalibreEngine::default()
            .with_source_path(path.clone())
            .with_included(PackagedProgramBlob::load(project.as_ref()));

        if let Some(metadata) = package_metadata_from_project(project.as_ref()) {
            engine = engine.with_package_metadata(metadata);
        }

        if let Some(dir) = project.as_ref().map(|p| p.root.clone()) {
            engine = engine.with_cache_dir(dir.join("target").join("calibre"));
        }

        if let Some(no_std) = self.no_std {
            engine = engine.with_no_std(no_std);
        }

        engine = engine.with_type_check(!self.no_type_check);

        let artifacts = CalibreArtifacts::compile_and_output_errors(
            &engine,
            &path,
            false,
            true,
            contents.clone(),
            false,
            false,
        )?;

        let (session, handle) = DebugSession::new();

        {
            let sources = handle.sources.clone();
            let text = contents.clone();
            let key = Ustr::from(path.to_string_lossy().as_ref());

            if let Ok(mut map) = sources.lock() {
                map.insert(key, Arc::new(SourceText::new(&text)));
            }
        }

        let mut vm = VM::new(
            VMRegistry::from(artifacts.lir.data.clone()),
            artifacts.mappings.clone(),
            project.as_ref().map(VMConfig::from).unwrap_or_default(),
        );

        vm.set_source_file_override(&path);

        vm.set_program_args(
            self.program_args
                .iter()
                .map(|x| Ustr::from(x.as_str()))
                .collect(),
        );

        vm.suppress_output = true;
        vm.debugger = Some(session);

        let registry = vm.registry.clone();
        let init_functions = artifacts.init_functions.clone();
        let entry_name = artifacts.entry_name.clone();

        let (done_tx, done_rx) = mpsc::channel::<Option<String>>();
        let (start_tx, start_rx) = mpsc::channel::<()>();
        let finished = Arc::new(AtomicBool::new(false));
        let finished_worker = finished.clone();

        thread::Builder::new()
            .name("calibre-dap".into())
            .stack_size(128 * 1024 * 1024)
            .spawn(move || {
                let _ = start_rx.recv();
                let mut last_err = None;

                for (_, func_name) in init_functions {
                    if let Some(func) = vm.registry.functions.get(&func_name).cloned()
                        && let Err(err) = vm.run(func.as_ref(), Vec::new())
                    {
                        last_err = Some(err.to_string());
                        break;
                    }
                }

                if last_err.is_none() && !vm.registry.functions.contains_key(&entry_name) {
                    last_err = Some(format!("missing entry point {}", entry_name));
                }

                let _ = done_tx.send(last_err);
                finished_worker.store(true, Ordering::Release);
            })?;

        // dap seq -> (request id, command)
        let mut pending: FxHashMap<u64, (u64, String)> = FxHashMap::default();
        let mut seq = 0;
        let mut initialized = false;

        let mut reader = BufReader::new(std::io::stdin());
        let (dap_tx, dap_rx) = mpsc::channel::<Option<Value>>();

        thread::Builder::new()
            .name("calibre-dap-stdin".into())
            .spawn(move || {
                while let Ok(Some(msg)) = DapIo::read_stdin(&mut reader) {
                    if dap_tx.send(Some(msg)).is_err() {
                        break;
                    }
                }

                let _ = dap_tx.send(None);
            })?;

        let mut io = DapIo::new(dap_rx);

        while let Some(read) = io.read_message()? {
            if let DapRead::Message(msg) = read
                && msg
                    .get("type")
                    .and_then(Value::as_str)
                    .is_some_and(|x| x == "request")
            {
                seq += 1;
                let request_seq = msg.get("seq").and_then(Value::as_u64).unwrap_or_default();

                let command = msg
                    .get("command")
                    .and_then(Value::as_str)
                    .unwrap_or_default()
                    .to_string();

                let args = msg.get("arguments").cloned().unwrap_or(json!({}));

                match command.as_str() {
                    "initialize" => {
                        io.respond_with_command(
                            request_seq,
                            &command,
                            true,
                            json!({
                                "supportsConfigurationDoneRequest": true,
                                "supportsEvaluateForHovers": false,
                                "supportsStepBack": false,
                                "supportsSetVariable": true,
                                "supportsConditionalBreakpoints": true,
                                "supportsLogPoints": true,
                                "exceptionBreakpointFilters": [{
                                    "filter": "uncaught",
                                    "label": "Uncaught Exceptions",
                                    "default": true,
                                }],
                            }),
                        );
                        initialized = true;
                    }
                    "launch" | "attach" => {
                        io.respond_with_command(request_seq, &command, true, json!({}));
                        io.event("initialized", json!({}));
                    }
                    "setBreakpoints" => {
                        let body = self.set_breakpoints(&handle, &registry, &args);
                        io.respond_with_command(request_seq, &command, true, body);
                    }
                    "setFunctionBreakpoints" => {
                        io.respond_with_command(
                            request_seq,
                            &command,
                            true,
                            json!({"breakpoints": []}),
                        );
                    }
                    "setExceptionBreakpoints" => {
                        let enabled =
                            args.get("filters")
                                .and_then(Value::as_array)
                                .is_some_and(|filters| {
                                    filters.iter().any(|filter| {
                                        filter
                                            .get("filter")
                                            .and_then(Value::as_str)
                                            .is_some_and(|x| x == "uncaught")
                                    })
                                });

                        handle.stop_on_exceptions.store(enabled, Ordering::Release);

                        io.respond_with_command(
                            request_seq,
                            &command,
                            true,
                            json!({"breakpoints": []}),
                        );
                    }
                    "configurationDone" => {
                        io.respond_with_command(request_seq, &command, true, json!({}));

                        if self.stop_on_entry {
                            handle.pause.store(true, Ordering::Release);
                        }

                        let _ = start_tx.send(());
                    }
                    "threads" => {
                        io.respond_with_command(
                            request_seq,
                            &command,
                            true,
                            json!({"threads": [{"id": 1, "name": "main"}]}),
                        );
                    }
                    "stackTrace" | "scopes" | "variables" | "evaluate" | "setVariable" => {
                        if !initialized {
                            io.respond_with_command(request_seq, &command, false, json!({}));
                        } else {
                            let request = match command.as_str() {
                                "stackTrace" => DebugRequest::StackTrace,
                                "scopes" => DebugRequest::Scopes {
                                    frame: args
                                        .get("frameId")
                                        .and_then(Value::as_u64)
                                        .unwrap_or_default()
                                        as usize,
                                },
                                "variables" => DebugRequest::Variables {
                                    frame: args
                                        .get("variablesReference")
                                        .and_then(Value::as_u64)
                                        .unwrap_or_default()
                                        as usize,
                                },
                                "evaluate" => DebugRequest::Evaluate {
                                    expr: args
                                        .get("expression")
                                        .and_then(Value::as_str)
                                        .unwrap_or_default()
                                        .to_string(),
                                },
                                _ => DebugRequest::SetVariable {
                                    frame: args
                                        .get("variablesReference")
                                        .and_then(Value::as_u64)
                                        .unwrap_or_default()
                                        as usize,
                                    name: args
                                        .get("name")
                                        .and_then(Value::as_str)
                                        .unwrap_or_default()
                                        .to_string(),
                                    value: args
                                        .get("value")
                                        .and_then(Value::as_str)
                                        .unwrap_or_default()
                                        .to_string(),
                                },
                            };

                            let id = seq;
                            pending.insert(id, (request_seq, command.clone()));

                            if handle
                                .inbound
                                .send(DebugInbound::Request { id, request })
                                .is_err()
                            {
                                pending.remove(&id);
                                io.respond_with_command(request_seq, &command, false, json!({}));
                            }
                        }
                    }
                    "continue" | "next" | "stepIn" | "stepOut" => {
                        let options = StepOptions::from(&args);

                        let cmd = match command.as_str() {
                            "continue" => DebugCommand::Continue,
                            "next" => DebugCommand::StepOver(options),
                            "stepIn" => DebugCommand::StepInto(options),
                            _ => DebugCommand::StepOut(options),
                        };

                        let _ = handle.inbound.send(DebugInbound::Command(cmd));

                        io.respond_with_command(
                            request_seq,
                            &command,
                            true,
                            json!({"allThreadsContinued": true}),
                        );
                    }
                    "pause" => {
                        handle.pause.store(true, Ordering::Release);
                        io.respond_with_command(request_seq, &command, true, json!({}));
                    }
                    "disconnect" | "terminate" => {
                        let _ = handle
                            .inbound
                            .send(DebugInbound::Command(DebugCommand::Disconnect));

                        io.respond_with_command(request_seq, &command, true, json!({}));
                        io.event("terminated", json!({}));

                        break;
                    }
                    _ => {
                        io.respond_with_command(request_seq, &command, false, json!({}));
                    }
                }
            }

            while let Ok(msg) = handle.outbound.try_recv() {
                match msg {
                    DebugOutbound::Event(DebugEvent::Stopped {
                        reason,
                        location,
                        message,
                    }) => {
                        let reason = match reason {
                            StopReason::Breakpoint => "breakpoint",
                            StopReason::Step => "step",
                            StopReason::Pause => "pause",
                            StopReason::Entry => "entry",
                            StopReason::Exception => "exception",
                        };

                        io.event(
                            "stopped",
                            json!({
                                "reason": reason,
                                "threadId": 1,
                                "allThreadsStopped": true,
                                "description": message.as_deref().or(location.function.as_deref()),
                                "text": message,
                            }),
                        );
                    }
                    DebugOutbound::Event(DebugEvent::Continued) => {
                        io.event(
                            "continued",
                            json!({"threadId": 1, "allThreadsContinued": true}),
                        );
                    }
                    DebugOutbound::Event(DebugEvent::Output(text)) => {
                        io.event(
                            "output",
                            json!({"category": "stdout", "output": text + "\n"}),
                        );
                    }
                    DebugOutbound::Event(DebugEvent::Terminated) => {
                        io.event("terminated", json!({}));
                    }
                    DebugOutbound::Response {
                        id,
                        success,
                        result,
                    } => {
                        if let Some((dap_seq, cmd)) = pending.remove(&id) {
                            io.respond(dap_seq, &cmd, success, result);
                        }
                    }
                }
            }

            if finished.load(Ordering::Acquire)
                && let Ok(err) = done_rx.try_recv()
            {
                if let Some(err) = err {
                    io.event(
                        "output",
                        json!({"category": "stderr", "output": err + "\n"}),
                    );
                }

                io.event("terminated", json!({}));
                io.event("exited", json!({"exitCode": 0}));
                break;
            }
        }

        Ok(())
    }

    fn set_breakpoints(
        &self,
        handle: &DebugSessionHandle,
        registry: &VMRegistry,
        args: &Value,
    ) -> Value {
        let source_path = args
            .get("source")
            .and_then(|s| s.get("path"))
            .and_then(Value::as_str)
            .unwrap_or_default()
            .to_string();

        let breakpoints: Vec<(u64, Option<String>, Option<String>)> = args
            .get("breakpoints")
            .and_then(Value::as_array)
            .map(|bps| {
                bps.iter()
                    .filter_map(|b| {
                        let line = b.get("line").and_then(Value::as_u64)?;

                        let condition = b
                            .get("condition")
                            .and_then(Value::as_str)
                            .map(str::to_string);

                        let log_message = b
                            .get("logMessage")
                            .and_then(Value::as_str)
                            .map(str::to_string);

                        Some((line, condition, log_message))
                    })
                    .collect()
            })
            .unwrap_or_default();

        let text = std::fs::read_to_string(&source_path).unwrap_or_default();
        let source_text = SourceText::new(&text);
        let mut resolved = Vec::new();

        let canon =
            std::fs::canonicalize(&source_path).unwrap_or_else(|_| PathBuf::from(&source_path));

        let is_same_file = |f: Ustr| {
            let p = PathBuf::from(f.as_str());
            std::fs::canonicalize(&p).unwrap_or(p) == canon
        };

        let key = Ustr::from(source_path.as_str());
        let mut results = Vec::new();

        for (want, condition, log_message) in &breakpoints {
            let Some(start) = usize::try_from(*want)
                .ok()
                .and_then(|line| source_text.offset_of_line(line))
            else {
                results.push(json!({"verified": false, "line": want}));
                continue;
            };

            let offset = text[start..]
                .char_indices()
                .find(|(_, c)| !c.is_whitespace())
                .map(|(idx, _)| start + idx)
                .unwrap_or(start);

            let verified = registry.functions.values().any(|func| {
                func.source_file.is_some_and(is_same_file)
                    && func.blocks.iter().flatten().any(|block| {
                        block
                            .instruction_spans
                            .iter()
                            .any(|span| span.from <= offset && offset < span.to.max(span.from + 1))
                    })
            });

            resolved.push(Breakpoint {
                offset,
                condition: condition.clone(),
                log_message: log_message.clone(),
            });

            results.push(json!({"verified": verified, "line": want}));
        }

        let mut keys: Vec<Ustr> = vec![key];
        for func in registry.functions.values() {
            if let Some(sf) = func.source_file
                && is_same_file(sf)
                && !keys.contains(&sf)
            {
                keys.push(sf);
            }
        }

        for g in registry.globals.values() {
            if let Some(sf) = g.source_file
                && is_same_file(sf)
                && !keys.contains(&sf)
            {
                keys.push(sf);
            }
        }

        resolved.sort_by_key(|breakpoint| breakpoint.offset);
        resolved.dedup_by(|a, b| a.offset == b.offset);

        let source = Arc::new(source_text);
        for k in &keys {
            if let Ok(mut map) = handle.breakpoints.lock() {
                map.remove(k);
                if !resolved.is_empty() {
                    map.insert(*k, resolved.clone());
                }
            }

            if let Ok(mut sources) = handle.sources.lock() {
                sources.insert(*k, source.clone());
            }
        }

        json!({"breakpoints": results})
    }
}

enum DapRead {
    Message(Value),
    Timeout,
}

struct DapIo {
    reader: mpsc::Receiver<Option<Value>>,
    writer: std::io::Stdout,
    seq: u64,
}

impl DapIo {
    fn new(reader: mpsc::Receiver<Option<Value>>) -> Self {
        Self {
            reader,
            writer: std::io::stdout(),
            seq: 0,
        }
    }

    fn read_stdin(reader: &mut BufReader<std::io::Stdin>) -> std::io::Result<Option<Value>> {
        let mut content_length = None;

        loop {
            let mut line = String::new();

            if reader.read_line(&mut line)? == 0 {
                return Ok(None);
            }

            let line = line.trim_end();

            if line.is_empty() {
                break;
            }

            if let Some((name, value)) = line.split_once(':')
                && name.trim().eq_ignore_ascii_case("content-length")
            {
                content_length = value.trim().parse::<usize>().ok();
            }
        }

        let Some(len) = content_length else {
            return Ok(None);
        };

        let mut buf = vec![0u8; len];
        reader.read_exact(&mut buf)?;
        Ok(serde_json::from_slice(&buf).ok())
    }

    fn read_message(&mut self) -> std::io::Result<Option<DapRead>> {
        match self.reader.recv_timeout(Duration::from_millis(10)) {
            Ok(Some(msg)) => Ok(Some(DapRead::Message(msg))),
            Ok(None) => Ok(None),
            Err(mpsc::RecvTimeoutError::Timeout) => Ok(Some(DapRead::Timeout)),
            Err(mpsc::RecvTimeoutError::Disconnected) => Ok(None),
        }
    }

    fn send(&mut self, msg: Value) {
        let body = serde_json::to_vec(&msg).unwrap_or_default();

        let _ = write!(self.writer, "Content-Length: {}\r\n\r\n", body.len());

        let _ = self.writer.write_all(&body);
        let _ = self.writer.flush();
    }

    fn respond_with_command(
        &mut self,
        request_seq: u64,
        command: &str,
        success: bool,
        body: Value,
    ) {
        self.seq += 1;

        self.send(json!({
            "seq": self.seq,
            "type": "response",
            "request_seq": request_seq,
            "success": success,
            "command": command,
            "body": body,
        }));
    }

    fn respond(&mut self, request_seq: u64, command: &str, success: bool, body: Value) {
        self.seq += 1;

        self.send(json!({
            "seq": self.seq,
            "type": "response",
            "request_seq": request_seq,
            "success": success,
            "command": command,
            "body": body,
        }));
    }

    fn event(&mut self, event: &str, body: Value) {
        self.seq += 1;

        self.send(json!({
            "seq": self.seq,
            "type": "event",
            "event": event,
            "body": body,
        }));
    }
}
