use crate::{
    config::VMConfig,
    error::RuntimeError,
    native::NativeFunction,
    profiler::CallTreeProfiler,
    race::{RaceActor, RaceContext, RaceScopeGuard},
    value::{
        Captures, GcMap, MAX_REF_DEPTH, RuntimeValue, SlotOrRuntimeValue, SlotOrRuntimeValueMut,
        ValueSlot,
        hashable::HashKey,
        spawn::{TaskInner, WaitGroupInner},
    },
    variables::VariableStore,
};
use astro_float::Consts;
use calibre_bytecode::{Reg, VMFunction, VMFunctionCapture, VMRegistry};
use calibre_lir::{VariableKey, ast::BlockId};
use calibre_parser::ast::types::{ParserDataType, ParserInnerType};
use dumpster::sync::Gc;
use rustc_hash::{FxHashMap, FxHashSet};
use std::sync::{
    OnceLock,
    atomic::{AtomicBool, Ordering},
};
use std::{fmt::Debug, path::Path, sync::Arc};
use tracing::instrument;
use ustr::Ustr;
use wasm_sync::Mutex;

pub mod config;
pub mod debug;
pub mod error;
pub mod evaluate;
pub mod native;
pub mod profiler;
pub mod race;
pub mod scheduler;
pub mod value;
pub mod variables;
mod vm_lookup;

static NULL_RUNTIME_VALUE: RuntimeValue = RuntimeValue::Null;
static EMPTY_FRAME: OnceLock<VMFrame> = OnceLock::new();
static EMPTY_CAPTURES: OnceLock<Gc<Captures>> = OnceLock::new();

#[derive(Debug, Clone, Default)]
pub struct VMFrame {
    pub id: u64,
    pub reg_start: usize,
    pub reg_count: usize,
    pub func_ptr: usize,
    pub func_name: Option<VariableKey>,
    pub var_map: Arc<FxHashMap<VariableKey, Reg>>,
    pub alias_slots: Vec<Reg>,
    pub mut_slots: Arc<FxHashSet<Reg>>,
    pub captures: Gc<Captures>,
    profiler_call_id: Option<u64>,
    pub debug_pos: Option<(usize, Option<Ustr>)>,
    pub debug_loc: Option<(BlockId, u32)>,
}

#[derive(Debug, Clone, Default)]
pub struct TaskState {
    pub block: Option<BlockId>,
    pub ip: usize,
    pub prev_block: Option<BlockId>,
}

#[derive(Debug)]
pub struct VM {
    pub variables: VariableStore,
    pub registry: Arc<VMRegistry>,
    pub mappings: Arc<Vec<VariableKey>>,
    pub program_args: Arc<Vec<String>>,
    pub counter: u64,
    pub ptr_heap: FxHashMap<u64, RuntimeValue>,
    pub config: VMConfig,
    race: Option<Arc<RaceContext>>,
    race_actor: Option<RaceActor>,
    source_file_override: Option<Ustr>,
    native_library_bindings: FxHashMap<String, Option<String>>,
    reg_arena: Vec<RuntimeValue>,
    reg_top: usize,
    pub frames: Vec<VMFrame>,
    frame_pool: Vec<VMFrame>,
    next_frame_id: u64,
    caches: VMCaches,
    gc: VMGC,
    scheduler: Option<scheduler::SchedulerHandle>,
    task_state: TaskState,
    pub suppress_output: bool,
    pub in_global: bool,
    pub captured_output: Vec<String>,
    pub input_buffer: Vec<String>,
    pub big_consts: Consts,
    profiler: Option<CallTreeProfiler>,
    pub debugger: Option<Arc<debug::DebugSession>>,
    current_task_id: u64,
}

impl Clone for VM {
    fn clone(&self) -> Self {
        VM {
            variables: self.variables.clone(),
            registry: self.registry.clone(),
            mappings: self.mappings.clone(),
            program_args: self.program_args.clone(),
            counter: self.counter,
            ptr_heap: self.ptr_heap.clone(),
            config: self.config.clone(),
            race: self.race.clone(),
            race_actor: self.race_actor.clone(),
            source_file_override: self.source_file_override,
            native_library_bindings: self.native_library_bindings.clone(),
            reg_arena: self.reg_arena.clone(),
            reg_top: self.reg_top,
            frames: self.frames.clone(),
            frame_pool: self.frame_pool.clone(),
            next_frame_id: self.next_frame_id,
            caches: self.caches.clone(),
            gc: self.gc.clone(),
            scheduler: self.scheduler.clone(),
            task_state: self.task_state.clone(),
            suppress_output: self.suppress_output,
            captured_output: self.captured_output.clone(),
            input_buffer: self.input_buffer.clone(),
            big_consts: Consts::new().expect("Big Consts failed to initiate"),
            in_global: self.in_global,
            profiler: self.profiler.clone(),
            debugger: self.debugger.clone(),
            current_task_id: self.current_task_id,
        }
    }
}

#[derive(Debug, Clone, Default)]
pub struct VMCaches {
    #[allow(clippy::type_complexity)]
    memo: FxHashMap<VariableKey, Arc<Mutex<FxHashMap<Vec<HashKey>, RuntimeValue>>>>,
}

#[derive(Debug, Clone)]
pub struct VMGC {
    interval: u64,
    counter: u64,
    in_flight: Arc<AtomicBool>,
}

impl Default for VMGC {
    fn default() -> Self {
        Self {
            interval: 1_048_576,
            counter: 0,
            in_flight: Arc::new(AtomicBool::new(false)),
        }
    }
}

impl From<VMRegistry> for VM {
    fn from(value: VMRegistry) -> Self {
        Self::from_shared_parts(
            Arc::new(value),
            Arc::new(Vec::new()),
            VMConfig::default(),
            false,
            None,
            None,
        )
    }
}

impl VM {
    fn from_shared_parts(
        registry: Arc<VMRegistry>,
        mappings: Arc<Vec<VariableKey>>,
        config: VMConfig,
        install_builtins: bool,
        race: Option<Arc<RaceContext>>,
        race_actor: Option<RaceActor>,
    ) -> Self {
        let race = race.or_else(|| config.race.then(RaceContext::new));

        let race_actor = race
            .as_ref()
            .and(race_actor)
            .or_else(|| race.as_ref().map(|context| context.new_actor("main")));

        let profiler = if config.profiling {
            let profiler = CallTreeProfiler::default();
            Some(profiler)
        } else {
            None
        };

        let current_task_id = profiler.as_ref().map(|p| p.generate_task_id()).unwrap_or(0);

        let mut vm = Self {
            registry,
            mappings,
            program_args: Arc::new(Vec::new()),
            variables: VariableStore::default(),
            counter: 0,
            ptr_heap: FxHashMap::default(),
            config,
            race,
            race_actor,
            source_file_override: None,
            native_library_bindings: FxHashMap::default(),
            reg_arena: Vec::new(),
            reg_top: 0,
            frames: vec![VMFrame::default()],
            frame_pool: Vec::with_capacity(256),
            next_frame_id: 1,
            caches: VMCaches {
                ..VMCaches::default()
            },
            gc: VMGC::default(),
            scheduler: None,
            task_state: TaskState::default(),
            suppress_output: false,
            in_global: false,
            captured_output: Vec::new(),
            input_buffer: Vec::new(),
            big_consts: Consts::new().expect("Big Consts failed to initiate"),
            profiler,
            debugger: None,
            current_task_id,
        };

        if let Some(interval) = vm.config.gc_interval {
            vm.gc.interval = interval;
        }

        vm.preallocate_execution_buffers();

        if install_builtins {
            vm.setup_stdlib();
        }

        vm
    }

    fn preallocate_execution_buffers(&mut self) {
        let mut max_regs = 0;
        for func in self.registry.functions.values() {
            max_regs = max_regs.max(func.reg_count as usize);
        }

        let frame_capacity = 1024;
        let reg_capacity = max_regs.max(32).saturating_mul(16).min(102_400);

        self.frames.reserve(frame_capacity);
        self.frame_pool.reserve(frame_capacity);
        self.reg_arena.reserve(reg_capacity);
    }

    #[inline]
    pub(crate) fn empty_captures() -> Gc<Captures> {
        EMPTY_CAPTURES
            .get_or_init(|| Gc::new(Captures(Vec::new())))
            .clone()
    }

    #[inline]
    pub(crate) fn get_function_ref(&self, name: &VariableKey) -> Option<&VMFunction> {
        self.registry.functions.get(name).map(Arc::as_ref)
    }

    pub fn new(registry: VMRegistry, mappings: Vec<VariableKey>, config: VMConfig) -> Self {
        Self::from_shared_parts(
            Arc::new(registry),
            Arc::new(mappings),
            config,
            true,
            None,
            None,
        )
    }

    pub fn new_shared(
        registry: Arc<VMRegistry>,
        mappings: Arc<Vec<VariableKey>>,
        config: VMConfig,
    ) -> Self {
        Self::from_shared_parts(registry, mappings, config, true, None, None)
    }

    pub(crate) fn new_shared_with_race(
        registry: Arc<VMRegistry>,
        mappings: Arc<Vec<VariableKey>>,
        config: VMConfig,
        race: Option<Arc<RaceContext>>,
        race_actor: Option<RaceActor>,
    ) -> Self {
        Self::from_shared_parts(registry, mappings, config, true, race, race_actor)
    }

    pub fn get_current_task_id(&self) -> u64 {
        self.current_task_id
    }

    pub fn set_current_task_id(&mut self, task_id: u64) {
        self.current_task_id = task_id;
    }

    pub(crate) fn ensure_race_actor(&mut self) {
        if self.race.is_some()
            && self.race_actor.is_none()
            && let Some(context) = &self.race
        {
            self.race_actor = Some(context.new_actor("main"));
        }
    }

    pub(crate) fn race_scope(&self) -> Option<RaceScopeGuard> {
        let context = self.race.clone()?;
        let actor = self.race_actor.clone()?;
        Some(RaceScopeGuard::new(&context, &actor))
    }

    pub fn export_folded_stacks(&self) -> Option<String> {
        self.profiler.as_ref().map(|p| p.export())
    }

    #[instrument(skip_all)]
    pub fn spawn_async_task(
        &mut self,
        mut func: RuntimeValue,
        wait_group: Option<Arc<WaitGroupInner>>,
        task: Option<Arc<TaskInner>>,
    ) {
        if self.scheduler.is_none() {
            self.scheduler = Some(scheduler::SchedulerHandle::new(&self.config));
        }

        if let RuntimeValue::Function { name: _, captures } = &mut func {
            let resolved: Vec<(VariableKey, RuntimeValue)> = captures
                .as_ref()
                .iter()
                .map(|(key, value)| {
                    let resolved = if self.registry.task_locals.contains(key) {
                        RuntimeValue::Ref(key.clone())
                    } else {
                        self.resolve_value_from_ref(value)
                            .unwrap_or_else(|_| RuntimeValue::Null)
                    };
                    (key.clone(), resolved)
                })
                .collect();
            *captures = Gc::new(Captures(resolved));
        }

        self.ensure_race_actor();

        let race_actor =
            if let (Some(context), Some(parent)) = (self.race.as_ref(), self.race_actor.as_ref()) {
                let mut child = context.new_actor("task");
                child.label = format!("task-{}", child.id);
                context.fork(parent, &child);

                if let Some(task) = &task {
                    task.set_race_actor(child.clone());
                }

                Some(child)
            } else {
                None
            };

        if let Some(scheduler) = &self.scheduler {
            scheduler.spawn(self, func, wait_group, task, race_actor);
        }
    }

    pub fn set_program_args(&mut self, args: Vec<String>) {
        self.program_args = Arc::new(args);
    }

    pub fn program_args(&self) -> &[String] {
        self.program_args.as_ref()
    }

    pub fn set_source_file_override(&mut self, path: impl AsRef<Path>) {
        let path = path
            .as_ref()
            .canonicalize()
            .unwrap_or_else(|_| path.as_ref().to_path_buf());
        self.source_file_override = Some(Ustr::from(&path.to_string_lossy()));
    }

    pub fn set_race_source(&mut self, path: impl AsRef<Path>, contents: &str) {
        if let Some(race) = &self.race {
            race.set_source(path.as_ref().to_path_buf(), contents);
        }
    }

    pub fn set_native_library_bindings(&mut self, bindings: FxHashMap<String, Option<String>>) {
        self.native_library_bindings = bindings;
    }

    pub fn take_task_state(&mut self) -> TaskState {
        std::mem::take(&mut self.task_state)
    }

    pub fn store_task_state(&mut self, state: TaskState) {
        self.task_state = state;
    }

    pub fn take_captured_output(&mut self) -> Vec<String> {
        std::mem::take(&mut self.captured_output)
    }

    pub fn get_ref_id(&mut self) -> u64 {
        let id = self.counter;
        self.counter = self.counter.wrapping_add(1).max(1);
        id
    }

    fn push_frame(&mut self, function: &VMFunction) {
        let reg_count = function.reg_count as usize;
        let start = self.reg_top;
        let new_top = self.reg_top.saturating_add(reg_count);

        if new_top > self.reg_arena.len() {
            let new_capacity = new_top.saturating_add(new_top / 4).max(64);
            self.reg_arena.resize(new_capacity, RuntimeValue::Null);
        }

        self.reg_top = new_top;

        let profiler_call_id = if let Some(profiler) = &self.profiler
            && !self.in_global
        {
            Some(profiler.record_function_enter(self.current_task_id, function.name.clone()))
        } else {
            None
        };

        let id = self.next_frame_id;
        self.next_frame_id = self.next_frame_id.wrapping_add(1);

        if let Some(mut frame) = self.frame_pool.pop() {
            frame.id = id;
            frame.reg_start = start;
            frame.reg_count = reg_count;
            frame.func_ptr = function as *const VMFunction as usize;
            frame.func_name = Some(function.name.clone());
            frame.var_map = Arc::clone(&function.var_map);
            frame.mut_slots = Arc::clone(&function.mut_regs);
            frame.alias_slots.clear();
            frame.captures = Self::empty_captures();
            frame.debug_pos = None;
            frame.debug_loc = None;
            frame.profiler_call_id = profiler_call_id;
            self.frames.push(frame);
        } else {
            self.frames.push(VMFrame {
                id,
                reg_start: start,
                reg_count,
                func_ptr: function as *const VMFunction as usize,
                func_name: Some(function.name.clone()),
                var_map: Arc::clone(&function.var_map),
                alias_slots: Vec::new(),
                mut_slots: Arc::clone(&function.mut_regs),
                captures: Self::empty_captures(),
                profiler_call_id,
                debug_pos: None,
                debug_loc: None,
            });
        }

        let mut_slots = self.frames.last().map(|frame| Arc::clone(&frame.mut_slots));

        if let Some(mut_slots) = mut_slots {
            for reg in mut_slots.iter() {
                self.ensure_slot_backed(start + *reg as usize);
            }
        }
    }

    fn pop_frame(&mut self) {
        if let Some(mut frame) = self.frames.pop() {
            let start = frame.reg_start;
            let end = self.reg_top.min(self.reg_arena.len()).max(start);

            for slot in &mut self.reg_arena[start..end] {
                *slot = RuntimeValue::Null;
            }

            self.reg_top = start;

            if let Some(profiler) = &self.profiler
                && let Some(call_id) = frame.profiler_call_id
            {
                profiler.record_function_exit(self.current_task_id, call_id);
            }

            frame.captures = Self::empty_captures();
            self.frame_pool.push(frame);
        }
    }

    #[inline]
    pub(crate) fn frame_slot_pos(&self, frame: u64, reg: Reg) -> Option<usize> {
        let frame = self.frames.iter().find(|f| f.id == frame)?;
        let idx = reg as usize;
        (idx < frame.reg_count).then_some(frame.reg_start + idx)
    }

    #[inline]
    pub(crate) fn ensure_slot_backed(&mut self, pos: usize) -> ValueSlot {
        if pos >= self.reg_arena.len() {
            self.reg_arena.resize(pos + 1, RuntimeValue::Null);
        }

        if let RuntimeValue::GcRef(slot) = &self.reg_arena[pos] {
            return slot.clone();
        }

        let current = std::mem::replace(&mut self.reg_arena[pos], RuntimeValue::Null);
        let slot = ValueSlot::new(current);
        self.reg_arena[pos] = RuntimeValue::GcRef(slot.clone());
        slot
    }

    fn current_frame_mut(&mut self) -> &mut VMFrame {
        if self.frames.is_empty() {
            self.frames.push(VMFrame::default());
        }
        let idx = self.frames.len() - 1;
        &mut self.frames[idx]
    }

    fn current_frame(&self) -> &VMFrame {
        self.frames
            .last()
            .unwrap_or_else(|| EMPTY_FRAME.get_or_init(VMFrame::default))
    }

    #[inline]
    pub(crate) fn current_var_slot(&self, name: &VariableKey) -> Option<Reg> {
        self.frames.last()?.var_map.get(name).copied()
    }

    #[inline(always)]
    #[instrument(skip_all)]
    pub(crate) fn take_reg_value(&mut self, reg: Reg) -> RuntimeValue {
        let frame = self.current_frame_mut();
        let idx = reg as usize;
        if idx < frame.reg_count {
            let arena_idx = frame.reg_start + idx;
            std::mem::replace(&mut self.reg_arena[arena_idx], RuntimeValue::Null)
        } else {
            RuntimeValue::Null
        }
    }

    #[inline(always)]
    #[instrument(skip_all)]
    pub(crate) fn get_reg_value(&self, reg: Reg) -> &RuntimeValue {
        let frame = self.current_frame();
        let idx = reg as usize;
        if idx < frame.reg_count {
            unsafe { self.reg_arena.get_unchecked(frame.reg_start + idx) }
        } else {
            &NULL_RUNTIME_VALUE
        }
    }

    #[inline(always)]
    pub(crate) fn get_reg_value_in_frame(&self, frame_idx: usize, reg: Reg) -> &RuntimeValue {
        if let Some(frame) = self.frames.get(frame_idx) {
            let idx = reg as usize;
            if idx < frame.reg_count {
                return &self.reg_arena[frame.reg_start + idx];
            }
        }

        &NULL_RUNTIME_VALUE
    }

    #[inline(always)]
    pub(crate) fn set_reg_value_in_frame(
        &mut self,
        frame_idx: usize,
        reg: Reg,
        value: RuntimeValue,
    ) -> Option<RuntimeValue> {
        let frame = self.frames.get(frame_idx)?;
        let idx = reg as usize;

        if idx >= frame.reg_count {
            return None;
        }

        let pos = frame.reg_start + idx;
        Some(std::mem::replace(&mut self.reg_arena[pos], value))
    }

    #[inline(always)]
    pub(crate) fn take_reg_value_in_frame(&mut self, frame_idx: usize, reg: Reg) -> RuntimeValue {
        if let Some(frame) = self.frames.get(frame_idx)
            && (reg as usize) < frame.reg_count
        {
            let pos = frame.reg_start + reg as usize;
            return std::mem::replace(&mut self.reg_arena[pos], RuntimeValue::Null);
        }

        RuntimeValue::Null
    }

    #[inline(always)]
    pub(crate) fn set_reg_value(&mut self, reg: Reg, value: RuntimeValue) -> RuntimeValue {
        if let RuntimeValue::Null = value {
            let frame = self.current_frame();
            let idx = reg as usize;
            if idx < frame.reg_count && self.reg_arena[frame.reg_start + idx].is_null() {
                return RuntimeValue::Null;
            }
        }

        self.replace_reg_value(reg, value)
    }

    #[inline(always)]
    pub(crate) fn replace_reg_value(&mut self, reg: Reg, value: RuntimeValue) -> RuntimeValue {
        let idx = reg as usize;
        let (start, mut reg_count) = {
            let frame = self.current_frame();
            (frame.reg_start, frame.reg_count)
        };

        if idx >= reg_count {
            let new_len = idx + 1;
            if start + new_len > self.reg_arena.len() {
                self.reg_arena.resize(start + new_len, RuntimeValue::Null);
            }

            if start + new_len > self.reg_top {
                self.reg_top = start + new_len;
            }

            reg_count = new_len;
            let frame = self.current_frame_mut();
            frame.reg_count = reg_count;
        }

        let pos = start + idx;

        match &mut self.reg_arena[pos] {
            RuntimeValue::GcRef(slot) => {
                let value = match &value {
                    RuntimeValue::GcRef(other)
                        if other.chain_contains(slot) && !other.ptr_eq(slot) =>
                    {
                        other.get_innermost()
                    }
                    _ => value,
                };

                if matches!(&value, RuntimeValue::GcRef(other) if slot.ptr_eq(other)) {
                    slot.get().clone()
                } else {
                    slot.replace(value)
                }
            }
            cell => std::mem::replace(cell, value),
        }
    }

    #[inline]
    pub(crate) fn maybe_collect_garbage(&mut self) {
        self.gc.counter = self.gc.counter.wrapping_add(1);

        if self.gc.counter < self.gc.interval {
            return;
        }

        self.gc.counter = 0;

        if self
            .gc
            .in_flight
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .is_err()
        {
            return;
        }

        dumpster::sync::collect();
        self.gc.in_flight.store(false, Ordering::Release);
    }

    // Create a version of this that returns a &mut RuntimeValue
    #[inline]
    pub(crate) fn resolve_value(&self, value: RuntimeValue) -> Result<RuntimeValue, RuntimeError> {
        let mut value = value;

        for _ in 0..MAX_REF_DEPTH {
            if !value.is_ref_like() {
                return Ok(value);
            }

            value = self.resolve_value_ref(&value).map(RuntimeValue::from)?;
        }

        Err(RuntimeError::DanglingRef(String::from("<ref-depth-limit>")))
    }

    #[inline]
    pub(crate) fn resolve_value_from_ref<'a>(
        &'a self,
        value: &'a RuntimeValue,
    ) -> Result<RuntimeValue, RuntimeError> {
        self.resolve_value(self.resolve_value_ref(value).map(RuntimeValue::from)?)
    }

    #[inline]
    pub(crate) fn resolve_value_shallow(
        &self,
        value: &RuntimeValue,
    ) -> Result<RuntimeValue, RuntimeError> {
        match value {
            RuntimeValue::Ref(name) => {
                if let Some(value) = self.variables.get(name) {
                    Ok(value.clone())
                } else if let Some(value) = self.get_function_ref(name) {
                    Ok(self.make_runtime_function(value))
                } else {
                    Err(RuntimeError::DanglingRef(name.to_string()))
                }
            }
            RuntimeValue::MutexGuard(guard) => Ok(guard.get_clone()),
            RuntimeValue::GcRef(x) => Ok(x.get().clone()),
            other => Ok(other.clone()),
        }
    }

    #[instrument(skip_all)]
    pub(crate) fn resolve_value_ref<'a>(
        &'a self,
        value: &'a RuntimeValue,
    ) -> Result<SlotOrRuntimeValue<'a>, RuntimeError> {
        if !value.is_ref_like() {
            return Ok(SlotOrRuntimeValue::Value(value));
        }

        self.resolve_reference_chain_ref(value)
    }

    #[instrument(skip_all)]
    fn resolve_reference_chain_ref<'a>(
        &'a self,
        value: &'a RuntimeValue,
    ) -> Result<SlotOrRuntimeValue<'a>, RuntimeError> {
        let mut owned: Option<SlotOrRuntimeValue<'a>> = None;
        let mut seen_refs = FxHashSet::default();

        for _ in 0..MAX_REF_DEPTH {
            let (current, from_owned) = match &owned {
                Some(v) => (v.clone(), true),
                None => (SlotOrRuntimeValue::Value(value), false),
            };

            match current {
                SlotOrRuntimeValue::Value(RuntimeValue::Ref(pointer)) => {
                    if !seen_refs.insert(pointer.clone()) {
                        return Err(RuntimeError::DanglingRef(format!("ref-cycle({})", pointer)));
                    }

                    let v = if let Some(v) = self.variables.get(pointer) {
                        if matches!(&v, RuntimeValue::Ref(next) if next == pointer) {
                            return Err(RuntimeError::DanglingRef(pointer.to_string()));
                        } else {
                            SlotOrRuntimeValue::Value(v)
                        }
                    } else if let Some(value) = self.get_function_ref(pointer) {
                        SlotOrRuntimeValue::Owned(self.make_runtime_function(value))
                    } else {
                        return Err(RuntimeError::DanglingRef(pointer.to_string()));
                    };

                    owned = Some(v);
                }
                SlotOrRuntimeValue::Value(RuntimeValue::MutexGuard(guard)) => {
                    // This can be VERY VERY BAD and cause a race condition
                    owned = Some(SlotOrRuntimeValue::Value(guard.get_mut_unsafe()));
                }
                SlotOrRuntimeValue::Value(RuntimeValue::GcRef(x)) => {
                    owned = Some(SlotOrRuntimeValue::Slot(x.clone()));
                }
                SlotOrRuntimeValue::Owned(v) if v.is_ref_like() => {
                    owned = Some(SlotOrRuntimeValue::Owned(self.resolve_value_shallow(&v)?));
                }
                _ => {
                    if let SlotOrRuntimeValue::Slot(slot) = &current {
                        let inner = slot.get();

                        if inner.is_ref_like() {
                            owned = Some(SlotOrRuntimeValue::Owned((*inner).clone()));
                            continue;
                        }
                    }

                    if from_owned {
                        if let Some(value) = owned.take() {
                            return Ok(value);
                        }
                        return Err(RuntimeError::DanglingRef(String::from("<owned-missing>")));
                    }

                    return Ok(current);
                }
            }
        }

        Err(RuntimeError::DanglingRef(String::from("<ref-depth-limit>")))
    }

    #[inline]
    pub fn update_value<'a, T, F>(
        &'a mut self,
        value: &'a mut RuntimeValue,
        func: F,
    ) -> Result<T, RuntimeError>
    where
        F: FnOnce(&mut RuntimeValue) -> Result<T, RuntimeError>,
    {
        let resolved = self.resolve_value_mut(value);

        match resolved {
            Some(SlotOrRuntimeValueMut::Value(x)) => func(x),
            Some(SlotOrRuntimeValueMut::Owned(mut x)) => func(&mut x),
            Some(SlotOrRuntimeValueMut::Slot(x)) => func(&mut x.get()),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value.clone()),
                target_type: ParserInnerType::Mut(Box::new(ParserDataType::from(
                    ParserInnerType::Dynamic,
                ))),
            }),
        }
    }

    #[inline]
    pub fn with_value<'a, T, F>(
        &'a self,
        value: &'a RuntimeValue,
        func: F,
    ) -> Result<T, RuntimeError>
    where
        F: FnOnce(&RuntimeValue) -> Result<T, RuntimeError>,
    {
        let resolved = self.resolve_value_ref(value)?;

        match resolved {
            SlotOrRuntimeValue::Value(x) => func(x),
            SlotOrRuntimeValue::Owned(mut x) => func(&mut x),
            SlotOrRuntimeValue::Slot(x) => func(&mut x.get()),
        }
    }

    #[inline]
    fn resolve_mut_named_ref(
        &mut self,
        pointer: &VariableKey,
    ) -> Option<SlotOrRuntimeValueMut<'_>> {
        if self.variables.contains_key(pointer) {
            let value = self.variables.get_mut(pointer)?;
            return Some(SlotOrRuntimeValueMut::Value(value));
        }

        let func = self.get_function_ref(pointer).cloned()?;
        Some(SlotOrRuntimeValueMut::Owned(
            self.make_runtime_function(&func),
        ))
    }

    #[instrument(skip_all)]
    pub(crate) fn resolve_value_mut<'a>(
        &'a mut self,
        value: &'a mut RuntimeValue,
    ) -> Option<SlotOrRuntimeValueMut<'a>> {
        let RuntimeValue::GcRef(slot) = value else {
            return match value {
                RuntimeValue::Ref(pointer) => self.resolve_mut_named_ref(pointer),
                RuntimeValue::MutexGuard(guard) => {
                    Some(SlotOrRuntimeValueMut::Value(guard.get_mut_unsafe()))
                }
                other => Some(SlotOrRuntimeValueMut::Value(other)),
            };
        };

        let mut slot = slot.clone();

        for _ in 0..MAX_REF_DEPTH {
            enum Step {
                Next(ValueSlot),
                Named(VariableKey),
                Done,
            }

            let step = {
                let inner = slot.get();
                match &*inner {
                    RuntimeValue::GcRef(next) => Step::Next(next.clone()),
                    RuntimeValue::Ref(pointer) => Step::Named(pointer.clone()),
                    _ => Step::Done,
                }
            };

            match step {
                Step::Next(next) => slot = next,
                Step::Named(pointer) => {
                    return self.resolve_mut_named_ref(&pointer);
                }
                Step::Done => return Some(SlotOrRuntimeValueMut::Slot(slot)),
            }
        }

        None
    }

    fn drop_runtime_value(&mut self, value: RuntimeValue) {
        let mut seen: FxHashSet<VariableKey> = FxHashSet::default();

        self.drop_runtime_value_inner_ref(&value, &mut seen);
    }

    fn drop_runtime_value_inner_ref(
        &mut self,
        value: &RuntimeValue,
        seen: &mut FxHashSet<VariableKey>,
    ) {
        match value {
            RuntimeValue::Ref(name) => {
                if !seen.insert(name.clone()) {
                    return;
                }

                if let Some(inner) = self.variables.remove(name) {
                    self.drop_runtime_value_inner_ref(&inner, seen);
                }
            }
            RuntimeValue::List(list) => {
                for item in list.iter() {
                    self.drop_runtime_value_inner_ref(&item.get(), seen);
                }
            }
            RuntimeValue::Aggregate(_, data) => {
                for (_, value) in data.as_ref().iter() {
                    self.drop_runtime_value_inner_ref(&value.get(), seen);
                }
            }
            RuntimeValue::HashMap(map) => {
                if let Ok(map) = map.lock() {
                    for value in map.values() {
                        self.drop_runtime_value_inner_ref(&value.get(), seen);
                    }
                }
            }
            RuntimeValue::HashSet(_) => {}
            RuntimeValue::Option(Some(x)) => {
                self.drop_runtime_value_inner_ref(&x.get(), seen);
            }
            RuntimeValue::Result(Ok(x)) => {
                self.drop_runtime_value_inner_ref(&x.get(), seen);
            }
            RuntimeValue::Result(Err(x)) => {
                self.drop_runtime_value_inner_ref(&x.get(), seen);
            }
            RuntimeValue::Enum(_, _, Some(x)) => {
                self.drop_runtime_value_inner_ref(&x.get(), seen);
            }
            RuntimeValue::Channel(ch) => {
                if let Ok(mut queue) = ch.queue.try_lock() {
                    while let Some(item) = queue.pop_front() {
                        self.drop_runtime_value_inner_ref(&item, seen);
                    }
                }
            }
            _ => {}
        }
    }
}
