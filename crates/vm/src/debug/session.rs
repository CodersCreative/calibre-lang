use super::expression::format_log_message;
use super::*;
use crate::VM;
use calibre_bytecode::VMBlock;
use calibre_lir::ast::BlockId;
use std::sync::atomic::Ordering;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
enum StepMode {
    #[default]
    Running,
    Into,
    Over,
    Out,
}

#[derive(Debug, Default)]
pub(crate) struct StepState {
    mode: StepMode,
    granularity: StepGranularity,
    skip_files: Vec<String>,
    origin_file: Option<Ustr>,
    origin_pos: usize,
    origin_block: Option<BlockId>,
    origin_ip: u32,
    origin_depth: usize,
}

#[derive(Debug, Clone)]
struct StepOrigin {
    file: Option<Ustr>,
    pos: usize,
    block: BlockId,
    ip: u32,
    depth: usize,
}

enum BreakpointAction {
    Ignore,
    Stop,
    Log(String),
}

impl DebugSession {
    fn position_changed(&self, file: Option<Ustr>, pos: usize, block: &VMBlock, ip: u32) -> bool {
        let state = match self.state.lock() {
            Ok(s) => s,
            Err(_) => return false,
        };

        if state.mode == StepMode::Running {
            return false;
        }

        if state.granularity == StepGranularity::Instruction {
            return file != state.origin_file
                || state.origin_block != Some(block.id)
                || state.origin_ip != ip;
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

    fn is_skipped(&self, file: Option<Ustr>) -> bool {
        let Some(file) = file else {
            return false;
        };

        let Ok(state) = self.state.lock() else {
            return false;
        };

        if state.skip_files.is_empty() {
            return false;
        }

        let file = file.as_str();
        state.skip_files.iter().any(|skip| {
            let skip = skip.trim_end_matches('/');
            file == skip
                || file
                    .strip_suffix(skip)
                    .is_some_and(|prefix| prefix.ends_with('/'))
        })
    }

    fn breakpoint_at(&self, file: Option<Ustr>, span: calibre_parser::Span) -> Option<Breakpoint> {
        let file = file?;

        let breakpoints = self.breakpoints.lock().ok()?;
        let offsets = breakpoints.get(&file)?;

        let start = offsets.partition_point(|o| o.offset < span.from);
        let bp = offsets.get(start)?;

        (bp.offset < span.to.max(span.from + 1)).then(|| bp.clone())
    }

    fn evaluate_breakpoint(&self, vm: &mut VM, breakpoint: &Breakpoint) -> BreakpointAction {
        if let Some(condition) = &breakpoint.condition {
            match vm.evaluate_expr(condition) {
                Ok(value) if value.truthy() => {}
                _ => return BreakpointAction::Ignore,
            }
        }

        if let Some(template) = &breakpoint.log_message {
            return BreakpointAction::Log(format_log_message(vm, template));
        }

        BreakpointAction::Stop
    }

    pub fn on_instruction(&self, vm: &mut VM, block: &VMBlock, ip: u32, file: Option<Ustr>) {
        if let Some(frame) = vm.frames.last_mut() {
            let offset = block
                .instruction_spans
                .get(ip as usize)
                .map(|s| s.from)
                .unwrap_or(0);
            
            frame.debug_pos = Some((offset, file));
            frame.debug_loc = Some((block.id, ip));
        }

        if self.pause.swap(false, Ordering::AcqRel) {
            self.enter_debugger(vm, block, ip, file, StopReason::Pause, None);
            return;
        }

        let span = block
            .instruction_spans
            .get(ip as usize)
            .copied()
            .unwrap_or_default();

        if let Some(breakpoint) = self.breakpoint_at(file, span) {
            match self.evaluate_breakpoint(vm, &breakpoint) {
                BreakpointAction::Stop => {
                    self.enter_debugger(vm, block, ip, file, StopReason::Breakpoint, None);
                    return;
                }
                BreakpointAction::Log(message) => {
                    self.send_event(DebugEvent::Output(message));
                }
                BreakpointAction::Ignore => {}
            }
        }

        if self.step_allows_stop(vm)
            && !self.is_skipped(file)
            && self.position_changed(file, span.from, block, ip)
        {
            self.enter_debugger(vm, block, ip, file, StopReason::Step, None);
        }
    }

    pub fn on_error(
        &self,
        vm: &mut VM,
        block: &VMBlock,
        ip: u32,
        file: Option<Ustr>,
        error: &crate::error::RuntimeError,
    ) {
        if !self.stop_on_exceptions.load(Ordering::Acquire) {
            return;
        }

        self.enter_debugger(
            vm,
            block,
            ip,
            file,
            StopReason::Exception,
            Some(error.to_string()),
        );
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
        message: Option<String>,
    ) {
        self.drain_output(vm);

        let offset = block
            .instruction_spans
            .get(ip as usize)
            .map(|s| s.from)
            .unwrap_or(0);

        self.send_event(DebugEvent::Stopped {
            location: self.location(vm, file, offset),
            reason,
            message,
        });

        let origin = StepOrigin {
            file,
            pos: offset,
            block: block.id,
            ip,
            depth: vm.frames.len(),
        };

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
                DebugInbound::Command(DebugCommand::StepInto(options)) => {
                    self.set_step(StepMode::Into, options, origin.clone());
                    self.send_event(DebugEvent::Continued);
                    self.drain_output(vm);
                    return;
                }
                DebugInbound::Command(DebugCommand::StepOver(options)) => {
                    self.set_step(StepMode::Over, options, origin.clone());
                    self.send_event(DebugEvent::Continued);
                    self.drain_output(vm);
                    return;
                }
                DebugInbound::Command(DebugCommand::StepOut(options)) => {
                    self.set_step(StepMode::Out, options, origin.clone());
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
                    let (success, result) = self.service_request(vm, request);
                    self.send(DebugOutbound::Response {
                        id,
                        success,
                        result,
                    });
                }
            }
        }
    }

    fn set_mode(&self, mode: StepMode) {
        if let Ok(mut state) = self.state.lock() {
            state.mode = mode;
        }
    }

    fn set_step(&self, mode: StepMode, options: StepOptions, origin: StepOrigin) {
        if let Ok(mut state) = self.state.lock() {
            state.mode = mode;
            state.granularity = options.granularity;
            state.skip_files = options.skip_files;
            state.origin_file = origin.file;
            state.origin_pos = origin.pos;
            state.origin_block = Some(origin.block);
            state.origin_ip = origin.ip;
            state.origin_depth = origin.depth;
        }
    }
}
