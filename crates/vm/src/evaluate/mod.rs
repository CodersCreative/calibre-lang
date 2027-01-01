use crate::{
    VM,
    error::RuntimeError,
    evaluate::instruction::VMEvaluation,
    race::{self, RaceLocationRef},
    value::{RuntimeValue, TerminateValue},
};
use calibre_bytecode::{EdgeCopy, VMBlock, VMFunction, VMFunctionCapture, VMGlobal};
use calibre_lir::{MirDataType, TemplateType, VariableKey, ast::BlockId};
use rustc_hash::FxHashSet;
use std::{path::PathBuf, sync::Arc};
use tracing::{debug, instrument};

pub mod access;
pub mod binary;
pub mod calling;
pub mod functions;
pub mod instruction;
pub mod literals;
pub mod memory;
pub mod registers;
pub mod termination;
pub mod variables;

#[derive(Debug)]
enum CaptureRestore {
    Value(Option<RuntimeValue>),
    Keep,
}

impl VM {
    #[inline]
    fn install_captures(
        &mut self,
        captures: &[(VariableKey, RuntimeValue)],
        func_captures: &[VMFunctionCapture],
    ) -> Vec<(VariableKey, CaptureRestore)> {
        if captures.is_empty() {
            return Vec::new();
        }

        let mut prev_vars = Vec::with_capacity(captures.len() * 2);

        for (key, value) in captures {
            if let Some(reg) = self.current_var_slot(key) {
                if matches!(value, RuntimeValue::Ref(_) | RuntimeValue::GcRef(_))
                    && func_captures.iter().any(|c| c.mutable && c.name == *key)
                    && let Some(frame) = self.frames.last_mut()
                {
                    frame.alias_slots.push(reg);
                }

                self.set_reg_value(reg, value.clone());
                continue;
            }

            if let RuntimeValue::Ref(target) = value
                && target == key
            {
                prev_vars.push((key.clone(), CaptureRestore::Keep));
                continue;
            }

            prev_vars.push((
                key.clone(),
                CaptureRestore::Value(self.variables.insert(key.clone(), value.clone())),
            ));
        }

        prev_vars
    }

    #[inline]
    fn restore_captures(&mut self, prev_vars: Vec<(VariableKey, CaptureRestore)>) {
        for (name, old) in prev_vars {
            match old {
                CaptureRestore::Value(Some(value)) => {
                    self.variables.insert(name, value);
                }
                CaptureRestore::Value(None) => {
                    self.variables.remove(&name);
                }
                CaptureRestore::Keep => {}
            }
        }
    }

    #[inline(always)]
    fn call_arg_from_frame_reg(&self, frame: usize, reg: u16) -> RuntimeValue {
        match self.get_reg_value_in_frame(frame, reg) {
            RuntimeValue::Ref(name) => {
                if let Ok(resolved) = self.resolve_value(RuntimeValue::Ref(name.clone())) {
                    if resolved.should_pass_by_reg_ref() {
                        RuntimeValue::Ref(name.clone())
                    } else {
                        resolved
                    }
                } else {
                    RuntimeValue::Ref(name.clone())
                }
            }
            other => other.clone(),
        }
    }

    #[inline]
    fn collect_call_args_vec(&self, args: &[u16]) -> Vec<RuntimeValue> {
        let frame = self.frames.len().saturating_sub(1);

        args.iter()
            .map(|reg| self.call_arg_from_frame_reg(frame, *reg))
            .collect()
    }

    fn runtime_matches_type(&self, value: &RuntimeValue, target: &MirDataType) -> bool {
        match target {
            MirDataType::Never => false,
            MirDataType::ConstInt(_) => false,
            MirDataType::Dynamic => true,
            MirDataType::FfiType(x) => self.runtime_matches_type(value, &MirDataType::from(x)),
            MirDataType::Mut(inner) => self.runtime_matches_type(value, inner),
            MirDataType::Big => matches!(value, RuntimeValue::Big(_)),
            MirDataType::Float => matches!(value, RuntimeValue::Float(_)),
            MirDataType::Int => matches!(value, RuntimeValue::Int(_)),
            MirDataType::UInt => matches!(value, RuntimeValue::UInt(_)),
            MirDataType::Host => matches!(value, RuntimeValue::Host(_) | RuntimeValue::Reader(_)),
            MirDataType::Struct { identifier } if identifier.name() == "gen" => {
                matches!(value, RuntimeValue::Aggregate(..))
            }
            MirDataType::Byte => matches!(value, RuntimeValue::Byte(_)),
            MirDataType::Null => matches!(value, RuntimeValue::Null),
            MirDataType::Bool => matches!(value, RuntimeValue::Bool(_)),
            MirDataType::Str => matches!(value, RuntimeValue::Str(_)),
            MirDataType::Char => matches!(value, RuntimeValue::Char(_)),
            MirDataType::Range => matches!(value, RuntimeValue::Range(_, _)),
            MirDataType::Ptr(_) => matches!(value, RuntimeValue::Ptr(_)),
            MirDataType::List(inner) => {
                if let RuntimeValue::List(items) = value {
                    items
                        .iter()
                        .all(|item| self.runtime_matches_type(&item.get(), inner))
                } else {
                    false
                }
            }
            MirDataType::Array {
                element,
                dimensions,
            } => match (value, dimensions.split_first()) {
                (RuntimeValue::List(items), Some((len, rest))) => {
                    items.len() == len.get_int().unwrap_or(usize::MAX)
                        && items.iter().all(|item| {
                            let inner = if rest.is_empty() {
                                (**element).clone()
                            } else {
                                MirDataType::Array {
                                    element: element.clone(),
                                    dimensions: rest.to_vec(),
                                }
                            };

                            self.runtime_matches_type(&item.get(), &inner)
                        })
                }
                _ => false,
            },
            MirDataType::Tuple(types) => {
                if let RuntimeValue::Aggregate(None, fields) = value {
                    if fields.as_ref().len() != types.len() {
                        return false;
                    }
                    types.iter().enumerate().all(|(i, t)| {
                        fields
                            .as_ref()
                            .0
                            .iter()
                            .find(|(name, _)| name == &i.to_string())
                            .map(|(_, v)| self.runtime_matches_type(&v.get(), t))
                            .unwrap_or(false)
                    })
                } else {
                    false
                }
            }
            MirDataType::Option(inner) => match value {
                RuntimeValue::Option(Some(v)) => self.runtime_matches_type(&v.get(), inner),
                RuntimeValue::Option(None) => true,
                _ => false,
            },
            MirDataType::Result { ok, err } => match value {
                RuntimeValue::Result(Ok(v)) => self.runtime_matches_type(&v.get(), ok),
                RuntimeValue::Result(Err(v)) => self.runtime_matches_type(&v.get(), err),
                _ => false,
            },
            MirDataType::Function { .. } | MirDataType::NativeFunction { .. } => {
                let val = matches!(
                    value,
                    RuntimeValue::Function { .. } | RuntimeValue::NativeFunction(_)
                );

                #[cfg(not(target_arch = "wasm32"))]
                {
                    val || matches!(value, RuntimeValue::ExternFunction(_))
                }
                #[cfg(target_arch = "wasm32")]
                val
            }
            MirDataType::Struct { identifier } => match value {
                RuntimeValue::Aggregate(Some(actual), _) | RuntimeValue::Enum(actual, _, _) => {
                    actual == identifier
                }
                _ => false,
            },
            MirDataType::Template(template) => match template.as_ref() {
                TemplateType::Struct { identifier, .. } if identifier.name() == "gen" => {
                    matches!(value, RuntimeValue::Aggregate(..))
                }
                TemplateType::Struct { identifier, .. } => match value {
                    RuntimeValue::Aggregate(Some(actual), _) | RuntimeValue::Enum(actual, _, _) => {
                        actual == identifier
                    }
                    _ => false,
                },
                _ => false,
            },
        }
    }

    #[inline]
    pub(crate) fn write_alias_target(
        &mut self,
        target: &RuntimeValue,
        value: RuntimeValue,
    ) -> Option<RuntimeValue> {
        match target {
            RuntimeValue::Ref(name) => self.variables.insert(name.clone(), value),
            RuntimeValue::GcRef(x) => {
                let inner = {
                    let guard = x.get();
                    guard.is_ref_like().then(|| (*guard).clone())
                };

                match inner {
                    Some(inner) => self.write_alias_target(&inner, value),
                    None => {
                        let value = match &value {
                            RuntimeValue::GcRef(other)
                                if other.chain_contains(x) && !other.ptr_eq(x) =>
                            {
                                other.get_innermost()
                            }
                            _ => value,
                        };

                        if matches!(&value, RuntimeValue::GcRef(other) if x.ptr_eq(other)) {
                            Some(x.get().clone())
                        } else {
                            Some(x.replace(value))
                        }
                    }
                }
            }
            _ => None,
        }
    }

    #[inline]
    fn get_value(&self, name: &VariableKey) -> Option<RuntimeValue> {
        if let Some(native) = RuntimeValue::natives().get(name.name().as_str()) {
            return Some(native.clone());
        }

        if let Some(func) = self.get_function_ref(name) {
            return Some(self.make_runtime_function(func));
        }

        for (idx, frame) in self.frames.iter().enumerate().rev() {
            if let Some(&reg) = frame.var_map.get(name) {
                return Some(self.get_reg_value_in_frame(idx, reg).clone());
            }
        }

        self.variables.get(name).cloned()
    }

    #[inline]
    fn remove_value(&mut self, name: &VariableKey) -> Option<RuntimeValue> {
        if let Some(func) = self.get_function_ref(name) {
            return Some(self.make_runtime_function(func));
        }

        for idx in (0..self.frames.len()).rev() {
            if let Some(&reg) = self.frames[idx].var_map.get(name) {
                return Some(self.take_reg_value_in_frame(idx, reg));
            }
        }

        self.variables.remove(name)
    }

    pub fn run(
        &mut self,
        function: &VMFunction,
        args: Vec<RuntimeValue>,
    ) -> Result<RuntimeValue, RuntimeError> {
        self.run_globals()?;
        self.run_function(function, args, Self::empty_captures(), true)
    }

    #[instrument(skip_all, fields(count = self.registry.globals.len()))]
    pub fn run_globals(&mut self) -> Result<(), RuntimeError> {
        if self.registry.globals.is_empty() {
            return Ok(());
        }

        let registry = Arc::clone(&self.registry);
        self.in_global = true;

        let mut seen = FxHashSet::default();
        let mut names = Vec::new();

        for name in registry.global_order.iter().chain(registry.globals.keys()) {
            if seen.insert(name.clone()) {
                names.push(name.clone());
            }
        }

        let mut result = Ok(());

        for name in names {
            if let Some(global) = registry.globals.get(&name)
                && !self.registry.functions.contains_key(&name)
                && !self.variables.contains_key(&name)
                && let Err(err) = self.run_global(global)
            {
                result = Err(err);
                break;
            }
        }

        self.in_global = false;
        result
    }

    pub(crate) fn initialize_task_locals(&mut self) -> Result<(), RuntimeError> {
        if self.registry.task_locals.is_empty() {
            return Ok(());
        }

        let registry = Arc::clone(&self.registry);
        self.in_global = true;

        let mut result = Ok(());

        for name in &registry.task_locals {
            if self.variables.contains_key(name) {
                continue;
            }

            if let Some(global) = registry.globals.get(name)
                && let Err(err) = self.run_global(global)
            {
                result = Err(err);
                break;
            }
        }

        self.in_global = false;
        result
    }

    #[instrument(skip_all, fields(entry = ?global.entry))]
    pub fn run_global(&mut self, global: &VMGlobal) -> Result<RuntimeValue, RuntimeError> {
        debug!("running global");

        let mut block_idx = global
            .block_map
            .get(&global.entry)
            .copied()
            .ok_or_else(|| RuntimeError::InvalidBytecode("global has no blocks".to_string()))?;

        let mut block = global
            .blocks
            .get(block_idx)
            .and_then(Option::as_ref)
            .ok_or_else(|| {
                RuntimeError::InvalidBytecode(format!(
                    "block {} is missing or out of bounds",
                    block_idx
                ))
            })?;

        let mut prev_block: Option<BlockId> = None;

        loop {
            match self.run_block(block, prev_block, global.source_file)? {
                TerminateValue::Jump(target) => {
                    prev_block = Some(block.id);
                    block_idx = *global.block_map.get(&target).unwrap_or(&0);
                    block = global
                        .blocks
                        .get(block_idx)
                        .and_then(Option::as_ref)
                        .ok_or_else(|| {
                            RuntimeError::InvalidBytecode(format!(
                                "invalid global block {}",
                                target.0
                            ))
                        })?;
                }
                TerminateValue::Return(x) => match x {
                    RuntimeValue::Null => break,
                    x => return Ok(x),
                },
                TerminateValue::Yield { .. } => break,
                TerminateValue::None => break,
            }
        }

        Ok(RuntimeValue::Null)
    }

    #[inline]
    fn apply_edge_copies(&mut self, block: &VMBlock, target: &BlockId) {
        let Some(plan) = EdgeCopy::get(block, target) else {
            return;
        };

        for copy in &plan.copies {
            copy.run_inner(self);
        }
    }

    #[inline]
    pub fn run_block(
        &mut self,
        block: &VMBlock,
        prev: Option<BlockId>,
        source_file: Option<ustr::Ustr>,
    ) -> Result<TerminateValue, RuntimeError> {
        self.ensure_race_actor();
        let _race_scope = self.race_scope();

        self.run_block_with_budget(block, prev, 0, None, source_file)
    }

    #[instrument(skip_all)]
    pub fn run_block_with_budget(
        &mut self,
        block: &VMBlock,
        prev: Option<BlockId>,
        mut start_ip: usize,
        mut budget: Option<usize>,
        source_file: Option<ustr::Ustr>,
    ) -> Result<TerminateValue, RuntimeError> {
        loop {
            let mut recurse = false;

            for (ip, instruction) in block.instructions.iter().enumerate().skip(start_ip) {
                self.maybe_collect_garbage();

                if let Some(debugger) = self.debugger.clone() {
                    debugger.on_instruction(self, block, ip as u32, source_file);
                }

                let _race_location = self.race.is_some().then(|| {
                    race::RaceLocationScope::new(Some(RaceLocationRef {
                        file: source_file
                            .as_ref()
                            .map(|source| PathBuf::from(source.as_str())),
                        span: block.instruction_spans.get(ip).copied().unwrap_or_default(),
                    }))
                });

                let step = match instruction.run(self, block, ip as u32, prev) {
                    Ok(step) => step,
                    Err(e) => {
                        let span = block.instruction_spans.get(ip).cloned().unwrap_or_default();

                        let error = RuntimeError::at(
                            self.source_file_override
                                .as_ref()
                                .map(|s| PathBuf::from(s.as_str()))
                                .unwrap_or_else(|| std::path::PathBuf::from("<unknown>")),
                            span,
                            e,
                        );

                        if let Some(debugger) = self.debugger.clone() {
                            debugger.on_error(self, block, ip as u32, source_file, &error);
                        }

                        return Err(error);
                    }
                };

                match step {
                    TerminateValue::None => {}
                    TerminateValue::Jump(target) => {
                        if target == block.id {
                            start_ip = 0;
                            recurse = true;
                            break;
                        }

                        self.apply_edge_copies(block, &target);
                        return Ok(TerminateValue::Jump(target));
                    }
                    x => return Ok(x),
                }

                if let Some(fuel) = &mut budget {
                    *fuel = (*fuel).saturating_sub(1);
                    if *fuel == 0 {
                        return Ok(TerminateValue::Yield {
                            block: block.id,
                            ip: ip + 1,
                            prev_block: prev,
                            yielded: None,
                        });
                    }
                }
            }

            if !recurse {
                break;
            }
        }

        Ok(TerminateValue::None)
    }
}
