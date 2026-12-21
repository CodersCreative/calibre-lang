use crate::VM;
use calibre_bytecode::VMBlock;
use calibre_lir::VariableKey;
use rustc_hash::FxHashMap;
use serde_json::{Value as JsonValue, json};
use std::{
    fmt::Debug,
    sync::{
        Arc, Mutex as StdMutex,
        atomic::{AtomicBool, Ordering},
        mpsc::{Receiver, Sender, channel},
    },
};
use ustr::Ustr;
use wasm_sync::Mutex;

#[derive(Debug, Clone)]
pub struct DebugLocation {
    pub function: Option<String>,
    pub file: Option<Ustr>,
    pub line: Option<usize>,
    pub offset: usize,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum StopReason {
    Entry,
    Breakpoint,
    Step,
    Pause,
    Exception,
}

#[derive(Debug)]
pub enum DebugEvent {
    Stopped {
        reason: StopReason,
        location: DebugLocation,
    },
    Continued,
    Terminated,
    Output(String),
}

#[derive(Debug)]
pub enum DebugCommand {
    Continue,
    StepInto,
    StepOver,
    StepOut,
    Pause,
    Disconnect,
}

#[derive(Debug)]
pub enum DebugRequest {
    StackTrace,
    Scopes { frame: usize },
    Variables { frame: usize },
    Evaluate { expr: String },
}

#[derive(Debug)]
pub enum DebugInbound {
    Command(DebugCommand),
    Request { id: u64, request: DebugRequest },
}

#[derive(Debug)]
pub enum DebugOutbound {
    Event(DebugEvent),
    Response { id: u64, result: JsonValue },
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
enum StepMode {
    #[default]
    Running,
    Into,
    Over,
    Out,
}

#[derive(Debug, Default)]
struct StepState {
    mode: StepMode,
    origin_file: Option<Ustr>,
    origin_pos: usize,
    origin_depth: usize,
}

#[derive(Debug)]
pub struct SourceText {
    line_starts: Vec<usize>,
}

impl SourceText {
    pub fn new(text: &str) -> Self {
        let mut line_starts = vec![0];

        for (idx, ch) in text.chars().enumerate() {
            if ch == '\n' {
                line_starts.push(idx + 1);
            }
        }

        Self { line_starts }
    }

    pub fn line_of(&self, offset: usize) -> Option<usize> {
        let idx = self.line_starts.partition_point(|start| *start <= offset);
        (idx > 0).then_some(idx)
    }
}

pub type BreakpointMap = Mutex<FxHashMap<Ustr, Vec<usize>>>;
pub type SourceMap = Mutex<FxHashMap<Ustr, Arc<SourceText>>>;

pub struct DebugSession {
    pub pause: Arc<AtomicBool>,
    pub breakpoints: Arc<BreakpointMap>,
    pub sources: Arc<SourceMap>,
    outbound: Sender<DebugOutbound>,
    inbound: StdMutex<Receiver<DebugInbound>>,
    state: StdMutex<StepState>,
}

impl Debug for DebugSession {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DebugSession")
    }
}

pub struct DebugSessionHandle {
    pub pause: Arc<AtomicBool>,
    pub breakpoints: Arc<BreakpointMap>,
    pub sources: Arc<SourceMap>,
    pub inbound: Sender<DebugInbound>,
    pub outbound: Receiver<DebugOutbound>,
}

impl DebugSession {
    pub fn new() -> (Arc<Self>, DebugSessionHandle) {
        let (outbound_tx, outbound_rx) = channel();
        let (inbound_tx, inbound_rx) = channel();

        let session = Arc::new(Self {
            pause: Arc::new(AtomicBool::new(false)),
            breakpoints: Arc::new(Mutex::new(FxHashMap::default())),
            sources: Arc::new(Mutex::new(FxHashMap::default())),
            outbound: outbound_tx,
            inbound: StdMutex::new(inbound_rx),
            state: StdMutex::new(StepState::default()),
        });

        let handle = DebugSessionHandle {
            pause: session.pause.clone(),
            breakpoints: session.breakpoints.clone(),
            sources: session.sources.clone(),
            inbound: inbound_tx,
            outbound: outbound_rx,
        };

        (session, handle)
    }

    fn send(&self, msg: DebugOutbound) {
        let _ = self.outbound.send(msg);
    }

    fn send_event(&self, event: DebugEvent) {
        self.send(DebugOutbound::Event(event));
    }

    fn line_of(&self, file: Option<Ustr>, offset: usize) -> Option<usize> {
        let file = file?;
        let sources = self.sources.lock().ok()?;
        sources.get(&file)?.line_of(offset)
    }

    fn location(&self, vm: &VM, file: Option<Ustr>, offset: usize) -> DebugLocation {
        DebugLocation {
            function: vm
                .frames
                .last()
                .and_then(|f| f.func_name.as_ref())
                .map(|n| n.to_string()),
            file,
            line: self.line_of(file, offset),
            offset,
        }
    }

    fn position_changed(&self, file: Option<Ustr>, pos: usize) -> bool {
        let state = match self.state.lock() {
            Ok(s) => s,
            Err(_) => return false,
        };

        if state.mode == StepMode::Running {
            return false;
        }

        let line = self.line_of(file, pos).unwrap_or(pos);

        let origin_line = self
            .line_of(state.origin_file, state.origin_pos)
            .unwrap_or(state.origin_pos);

        file != state.origin_file || line != origin_line
    }

    fn step_allows_stop(&self, vm: &VM) -> bool {
        let Ok(state) = self.state.lock() else {
            return false;
        };

        match state.mode {
            StepMode::Running => false,
            StepMode::Into => true,
            StepMode::Over => vm.frames.len() <= state.origin_depth,
            StepMode::Out => vm.frames.len() < state.origin_depth,
        }
    }

    fn hits_breakpoint(&self, file: Option<Ustr>, span: calibre_parser::Span) -> bool {
        let Some(file) = file else {
            return false;
        };

        let Ok(breakpoints) = self.breakpoints.lock() else {
            return false;
        };

        let Some(offsets) = breakpoints.get(&file) else {
            return false;
        };

        let start = offsets.partition_point(|o| *o < span.from);

        offsets
            .get(start)
            .is_some_and(|o| *o < span.to.max(span.from + 1))
    }

    pub fn on_instruction(&self, vm: &mut VM, block: &VMBlock, ip: u32, file: Option<Ustr>) {
        if let Some(frame) = vm.frames.last_mut() {
            let offset = block
                .instruction_spans
                .get(ip as usize)
                .map(|s| s.from)
                .unwrap_or(0);
            frame.debug_pos = Some((offset, file));
        }

        if self.pause.swap(false, Ordering::AcqRel) {
            self.enter_debugger(vm, block, ip, file, StopReason::Pause);
            return;
        }

        let span = block
            .instruction_spans
            .get(ip as usize)
            .copied()
            .unwrap_or_default();

        let reason = if self.hits_breakpoint(file, span) {
            Some(StopReason::Breakpoint)
        } else if self.step_allows_stop(vm) && self.position_changed(file, span.from) {
            Some(StopReason::Step)
        } else {
            None
        };

        if let Some(reason) = reason {
            self.enter_debugger(vm, block, ip, file, reason);
        }
    }

    fn drain_output(&self, vm: &mut VM) {
        for line in vm.take_captured_output() {
            self.send_event(DebugEvent::Output(line.to_string()));
        }
    }

    fn enter_debugger(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        ip: u32,
        file: Option<Ustr>,
        reason: StopReason,
    ) {
        self.drain_output(vm);

        let offset = block
            .instruction_spans
            .get(ip as usize)
            .map(|s| s.from)
            .unwrap_or(0);

        let location = self.location(vm, file, offset);
        self.send_event(DebugEvent::Stopped { reason, location });

        loop {
            let msg = {
                let Ok(rx) = self.inbound.lock() else {
                    return;
                };
                rx.recv()
            };

            let Ok(msg) = msg else {
                return;
            };

            match msg {
                DebugInbound::Command(DebugCommand::Continue) => {
                    self.set_mode(StepMode::Running);
                    self.send_event(DebugEvent::Continued);
                    self.drain_output(vm);
                    return;
                }
                DebugInbound::Command(DebugCommand::StepInto) => {
                    self.set_step(StepMode::Into, file, offset, vm.frames.len());
                    self.send_event(DebugEvent::Continued);
                    self.drain_output(vm);
                    return;
                }
                DebugInbound::Command(DebugCommand::StepOver) => {
                    self.set_step(StepMode::Over, file, offset, vm.frames.len());
                    self.send_event(DebugEvent::Continued);
                    self.drain_output(vm);
                    return;
                }
                DebugInbound::Command(DebugCommand::StepOut) => {
                    self.set_step(StepMode::Out, file, offset, vm.frames.len());
                    self.send_event(DebugEvent::Continued);
                    self.drain_output(vm);
                    return;
                }
                DebugInbound::Command(DebugCommand::Pause) => {
                    self.pause.store(true, Ordering::Release);
                }
                DebugInbound::Command(DebugCommand::Disconnect) => {
                    vm.debugger = None;
                    return;
                }
                DebugInbound::Request { id, request } => {
                    let result = self.service_request(vm, request);
                    self.send(DebugOutbound::Response { id, result });
                }
            }
        }
    }

    fn set_mode(&self, mode: StepMode) {
        if let Ok(mut state) = self.state.lock() {
            state.mode = mode;
        }
    }

    fn set_step(&self, mode: StepMode, file: Option<Ustr>, pos: usize, depth: usize) {
        if let Ok(mut state) = self.state.lock() {
            state.mode = mode;
            state.origin_file = file;
            state.origin_pos = pos;
            state.origin_depth = depth;
        }
    }

    fn service_request(&self, vm: &mut VM, request: DebugRequest) -> JsonValue {
        match request {
            DebugRequest::StackTrace => json!(self.stack_trace(vm)),
            DebugRequest::Scopes { frame } => json!([{
                "name": "Locals",
                "variablesReference": frame,
                "namedVariables": vm
                    .frames
                    .get(frame)
                    .map(|f| f.var_map.len())
                    .unwrap_or(0),
                "indexedVariables": 0,
            }]),
            DebugRequest::Variables { frame } => json!(self.variables(vm, frame)),
            DebugRequest::Evaluate { expr } => self.evaluate(vm, &expr),
        }
    }

    fn stack_trace(&self, vm: &VM) -> Vec<JsonValue> {
        vm.frames
            .iter()
            .enumerate()
            .rev()
            .map(|(i, frame)| {
                let (offset, file) = frame.debug_pos.unwrap_or((0, None));

                let name = frame
                    .func_name
                    .as_ref()
                    .map(|n| n.to_string())
                    .unwrap_or_else(|| format!("<frame {}>", i));

                json!({
                    "id": i,
                    "name": name,
                    "line": self.line_of(file, offset),
                    "column": 1,
                    "source": file.map(|f| json!({ "name": f.as_str(), "path": f.as_str() })),
                })
            })
            .collect()
    }

    fn variables(&self, vm: &VM, frame_idx: usize) -> Vec<JsonValue> {
        let Some(frame) = vm.frames.get(frame_idx) else {
            return Vec::new();
        };

        let mut out: Vec<JsonValue> = frame
            .var_map
            .iter()
            .map(|(name, reg)| {
                let value = vm.get_reg_value_in_frame(frame_idx, *reg).clone();

                let value = vm.resolve_value_shallow(&value).unwrap_or(value);

                json!({
                    "name": name.name().to_string(),
                    "value": value.display(vm),
                    "type": "variable",
                })
            })
            .collect();

        out.sort_by(|a, b| {
            a["name"]
                .as_str()
                .unwrap_or("")
                .cmp(b["name"].as_str().unwrap_or(""))
        });

        out
    }

    fn evaluate(&self, vm: &mut VM, expr: &str) -> JsonValue {
        let expr = expr.trim();

        for i in (0..vm.frames.len()).rev() {
            let Some(frame) = vm.frames.get(i) else {
                continue;
            };

            if let Some((_, reg)) = frame
                .var_map
                .iter()
                .find(|(key, _)| key.name().as_str() == expr)
            {
                let value = vm.get_reg_value_in_frame(i, *reg).clone();
                let value = vm.resolve_value_shallow(&value).unwrap_or(value);

                return json!({
                    "result": value.display(vm),
                    "variablesReference": 0,
                });
            }
        }

        if let Some(value) = vm.variables.get(&VariableKey::from(expr)) {
            let value = vm
                .resolve_value_shallow(value)
                .unwrap_or_else(|_| value.clone());

            return json!({
                "result": value.display(vm),
                "variablesReference": 0,
            });
        }

        json!({
            "result": "null",
            "variablesReference": 0,
        })
    }
}
