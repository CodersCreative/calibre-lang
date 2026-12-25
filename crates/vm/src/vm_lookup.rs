use super::*;
#[cfg(not(target_arch = "wasm32"))]
use calibre_bytecode::VMLiteral;
use calibre_bytecode::{VMBlock, VMTypeInfo};
#[cfg(not(target_arch = "wasm32"))]
use calibre_lir::MirDataType;
use calibre_lir::{TypeKey, VariableKey};
use ustr::Ustr;

#[derive(Debug, Clone)]
pub(crate) enum Binding {
    FrameVar { frame: u64, reg: Reg },
    Var(VariableKey),
    Func(VariableKey),
}

impl VM {
    pub fn resolve_from_str(&self, name: &str) -> Result<RuntimeValue, RuntimeError> {
        for (idx, frame) in self.frames.iter().enumerate().rev() {
            if let Some((_, reg)) = frame
                .var_map
                .iter()
                .find(|(key, _)| key.name().as_str() == name || key.to_string() == name)
            {
                return self.resolve_value(self.get_reg_value_in_frame(idx, *reg).clone());
            }

            if let Some(reg) = self.frame_debug_reg(idx, name) {
                return self.resolve_value(self.get_reg_value_in_frame(idx, reg).clone());
            }
        }

        if let Some(value) = self.variables.get(&VariableKey::from(name)) {
            return self.resolve_value_from_ref(value);
        }

        if let Some(native) = RuntimeValue::natives().get(name) {
            return Ok(native.clone());
        }

        // TODO Add more appropriate error type
        Err(RuntimeError::FunctionNotFound(name.to_string()))
    }

    pub(crate) fn resolve_function_by_name(
        &self,
        name: &VariableKey,
    ) -> Result<Arc<VMFunction>, RuntimeError> {
        self.registry
            .functions
            .get(name)
            .cloned()
            .ok_or_else(|| RuntimeError::FunctionNotFound(name.to_string()))
    }

    pub(crate) fn resolve_library_candidates(
        &self,
        name: &Ustr,
    ) -> Result<Vec<String>, RuntimeError> {
        if let Some(artifact) = self.native_library_bindings.get(name.as_str()) {
            return artifact
                .as_ref()
                .map(|path| vec![path.clone()])
                .ok_or_else(|| {
                    RuntimeError::Ffi(format!(
                        "native binding `{name}` has no dynamic artifact for this target"
                    ))
                });
        }

        let has_path = name.contains('/') || name.contains('\\');
        let lower = name.to_ascii_lowercase();
        let has_ext =
            lower.ends_with(".so") || lower.ends_with(".dylib") || lower.ends_with(".dll");

        let base_candidates = if has_path || has_ext {
            vec![name.to_string()]
        } else {
            let base = match name.as_str() {
                "c" | "libc" => "c",
                other => other,
            };

            #[allow(unused_mut)]
            let mut out: Vec<String> = Vec::new();

            #[cfg(target_os = "android")]
            {
                if base == "c" {
                    out.push("libc.so".to_string());
                }
                out.push(format!("lib{}.so", base));
                out.push(format!("{}.so", base));
                out.push(base.to_string());
            }
            #[cfg(any(target_os = "linux", target_os = "android"))]
            {
                if base == "c" {
                    out.push("libc.so.6".to_string());
                }
                out.push(format!("lib{}.so", base));
                out.push(format!("{}.so", base));
                out.push(base.to_string());
            }
            #[cfg(target_os = "macos")]
            {
                if base == "c" {
                    out.push("libc.dylib".to_string());
                    out.push("/usr/lib/libc.dylib".to_string());
                }
                out.push(format!("lib{}.dylib", base));
                out.push(format!("{}.dylib", base));
                out.push(base.to_string());
            }
            #[cfg(target_os = "windows")]
            {
                if base == "c" {
                    out.push("msvcrt.dll".to_string());
                }
                out.push(format!("{}.dll", base));
                out.push(format!("lib{}.dll", base));
                out.push(base.to_string());
            }

            out.into_iter().filter(|c| !c.is_empty()).collect()
        };

        let mut out = Vec::with_capacity(base_candidates.len() * 2);

        if let Some(source) = &self.source_file_override
            && let Some(dir) = Path::new(source.as_str()).parent()
        {
            for candidate in &base_candidates {
                if !candidate.contains('/') && !candidate.contains('\\') {
                    out.push(dir.join(candidate).to_string_lossy().to_string());
                }
            }
        }

        out.extend(base_candidates);
        Ok(out)
    }

    #[cfg(not(target_arch = "wasm32"))]
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn load_extern_function(
        &self,
        abi: Ustr,
        library: Ustr,
        symbol: Ustr,
        parameters: Box<[MirDataType]>,
        return_type: MirDataType,
        pure: bool,
        memo: bool,
        memo_params: usize,
    ) -> Result<crate::value::ffi::ExternFunction, RuntimeError> {
        use crate::value::ffi::ExternFunction;

        let abi_lower = abi.to_ascii_lowercase();
        if abi_lower != "c" && abi_lower != "zig" {
            return Err(RuntimeError::Ffi(format!("unsupported ABI \"{}\"", abi)));
        }

        let mut last_err = None;
        let mut handle_opt = None;

        let candidates = self.resolve_library_candidates(&library)?;

        for candidate in candidates {
            match unsafe { libloading::Library::new(&candidate) } {
                Ok(h) => {
                    handle_opt = Some(h);
                    break;
                }
                Err(e) => last_err = Some(e.to_string()),
            }
        }

        let handle = handle_opt.ok_or_else(|| {
            RuntimeError::Ffi(format!(
                "failed to load library {} ({})",
                library,
                last_err.unwrap_or_else(|| "no candidates".to_string())
            ))
        })?;

        Ok(ExternFunction {
            abi,
            library,
            symbol,
            parameters,
            return_type,
            pure,
            memo,
            memo_params,
            handle: Arc::new(handle),
        })
    }

    #[cfg(not(target_arch = "wasm32"))]
    pub(crate) fn extern_function_literal(&self, function: &VMFunction) -> Option<VMLiteral> {
        function
            .blocks
            .iter()
            .flatten()
            .flat_map(|block| block.local_literals.iter())
            .find(|lit| matches!(lit, VMLiteral::ExternFunction { .. }))
            .cloned()
    }

    #[instrument(skip_all)]
    pub(crate) fn capture_values(
        &self,
        captures: &[VMFunctionCapture],
        seen: &mut FxHashSet<VariableKey>,
    ) -> Vec<(VariableKey, RuntimeValue)> {
        if captures.is_empty() {
            return Vec::new();
        }

        let mut out = Vec::with_capacity(captures.len());
        let mut seen_names = FxHashSet::default();

        for capture in captures {
            let name = &capture.name;
            if !seen_names.insert(name.clone()) {
                continue;
            }

            let value = if capture.mutable {
                match self.resolve_binding(name) {
                    Some(Binding::FrameVar { frame, reg }) => {
                        self.pin_frame(frame);
                        RuntimeValue::RegRef { frame, reg }
                    }
                    Some(Binding::Var(key)) => RuntimeValue::Ref(key),
                    _ => self.capture_value(name, seen),
                }
            } else {
                self.capture_value(name, seen)
            };

            out.push((name.clone(), value));
        }

        out
    }

    pub(crate) fn make_runtime_function(&self, func: &VMFunction) -> RuntimeValue {
        let mut seen = FxHashSet::default();
        self.make_runtime_function_inner(func, &mut seen)
    }

    pub(crate) fn make_runtime_function_inner(
        &self,
        func: &VMFunction,
        seen: &mut FxHashSet<VariableKey>,
    ) -> RuntimeValue {
        if !seen.insert(func.name.clone()) || func.captures.is_empty() {
            return RuntimeValue::Function {
                name: func.name.clone(),
                captures: Gc::new(Captures(Vec::new())),
            };
        }

        RuntimeValue::Function {
            name: func.name.clone(),
            captures: Gc::new(Captures(self.capture_values(&func.captures, seen))),
        }
    }

    pub(crate) fn resolve_aggregate_member_slot(
        &mut self,
        type_name: &TypeKey,
        map: &GcMap,
        name: &str,
    ) -> Option<usize> {
        let _ = type_name;
        map.0.0.iter().enumerate().find_map(
            |(idx, (field, _))| {
                if field == name { Some(idx) } else { None }
            },
        )
    }

    pub(crate) fn resolve_binding(&self, name: &VariableKey) -> Option<Binding> {
        if self.get_function_ref(name).is_some() {
            return Some(Binding::Func(name.clone()));
        }

        for frame in self.frames.iter().rev() {
            if let Some(&reg) = frame.var_map.get(name) {
                return Some(Binding::FrameVar {
                    frame: frame.id,
                    reg,
                });
            }
        }

        if self.variables.contains_key(name) {
            return Some(Binding::Var(name.clone()));
        }

        None
    }

    fn frame_debug_block(&self, frame_idx: usize) -> Option<(&VMBlock, u32)> {
        let frame = self.frames.get(frame_idx)?;
        let (block_id, ip) = frame.debug_loc?;

        let func = self.registry.functions.get(frame.func_name.as_ref()?)?;
        let &idx = func.block_map.get(&block_id)?;
        let block = func.blocks.get(idx)?.as_ref()?;

        Some((block, ip))
    }

    pub(crate) fn frame_debug_reg(&self, frame_idx: usize, name: &str) -> Option<Reg> {
        let (block, ip) = self.frame_debug_block(frame_idx)?;

        let mut found = None;
        for binding in &block.debug_bindings {
            if binding.ip > ip {
                break;
            }

            let Some(key) = block.local_variables.get(binding.variable as usize) else {
                continue;
            };

            if key.name().as_str() == name || key.to_string() == name {
                found = binding.reg;
            }
        }

        found
    }

    pub(crate) fn frame_debug_bindings(&self, frame_idx: usize) -> Vec<(VariableKey, Reg)> {
        let Some((block, ip)) = self.frame_debug_block(frame_idx) else {
            return Vec::new();
        };

        if block.debug_bindings.is_empty() {
            return Vec::new();
        }

        let mut active = FxHashMap::default();
        for binding in &block.debug_bindings {
            if binding.ip > ip {
                break;
            }

            if let Some(key) = block.local_variables.get(binding.variable as usize) {
                active.insert(key.clone(), binding.reg);
            }
        }

        active
            .into_iter()
            .filter_map(|(key, reg)| reg.map(|reg| (key, reg)))
            .collect()
    }

    pub(crate) fn frame_local_vars(&self, frame_idx: usize) -> Vec<(VariableKey, Reg)> {
        let mut out = Vec::new();

        if let Some(frame) = self.frames.get(frame_idx) {
            out.extend(frame.var_map.iter().map(|(key, reg)| (key.clone(), *reg)));
        }

        for (key, reg) in self.frame_debug_bindings(frame_idx) {
            if let Some(slot) = out.iter_mut().find(|(k, _)| *k == key) {
                slot.1 = reg;
            } else {
                out.push((key, reg));
            }
        }

        out
    }

    #[inline]
    fn checked_local_string_idx(&self, block: &VMBlock, idx: u16) -> Result<usize, RuntimeError> {
        let idx = idx as usize;
        if idx < block.local_strings.len() {
            return Ok(idx);
        }

        Err(RuntimeError::InvalidBytecode(format!(
            "missing string {}",
            idx
        )))
    }

    pub(crate) fn local_string<'a>(
        &self,
        block: &'a VMBlock,
        idx: u16,
    ) -> Result<&'a Ustr, RuntimeError> {
        let idx = self.checked_local_string_idx(block, idx)?;
        Ok(&block.local_strings[idx])
    }

    #[inline]
    fn checked_local_variable_idx(&self, block: &VMBlock, idx: u16) -> Result<usize, RuntimeError> {
        let idx = idx as usize;
        if idx < block.local_variables.len() {
            return Ok(idx);
        }

        Err(RuntimeError::InvalidBytecode(format!(
            "missing variable {}",
            idx
        )))
    }

    pub(crate) fn local_variable<'a>(
        &self,
        block: &'a VMBlock,
        idx: u16,
    ) -> Result<&'a VariableKey, RuntimeError> {
        let idx = self.checked_local_variable_idx(block, idx)?;
        Ok(&block.local_variables[idx])
    }

    #[inline]
    fn checked_local_type_idx(&self, block: &VMBlock, idx: u16) -> Result<usize, RuntimeError> {
        let idx = idx as usize;
        if idx < block.local_types.len() {
            return Ok(idx);
        }

        Err(RuntimeError::InvalidBytecode(format!(
            "missing type {}",
            idx
        )))
    }

    pub(crate) fn local_type<'a>(
        &self,
        block: &'a VMBlock,
        idx: u16,
    ) -> Result<&'a TypeKey, RuntimeError> {
        let idx = self.checked_local_type_idx(block, idx)?;
        Ok(&block.local_types[idx])
    }

    pub fn find_type_info(&self, name: &str) -> Option<VMTypeInfo> {
        let mut exact = self
            .registry
            .types
            .values()
            .filter(|info| info.name == name || info.type_key.to_string() == name)
            .cloned()
            .collect::<Vec<_>>();

        exact.sort_by(|a, b| a.name.cmp(&b.name));

        if let Some(info) = exact.into_iter().next() {
            return Some(info);
        }

        let mut matches = self
            .registry
            .types
            .values()
            .filter(|info| info.matches_name(name))
            .cloned()
            .collect::<Vec<_>>();

        matches.sort_by(|a, b| a.name.cmp(&b.name));

        if matches.len() == 1 {
            matches.pop()
        } else {
            None
        }
    }

    pub fn internal_type_key(&self, suffix: &str) -> Option<TypeKey> {
        let suffix = format!("::{suffix}");

        self.registry
            .types
            .values()
            .filter(|info| {
                info.name == suffix.trim_start_matches(':')
                    || info.name.ends_with(&suffix)
                    || info.type_key.to_string() == suffix.trim_start_matches(':')
            })
            .min_by(|a, b| a.name.cmp(&b.name))
            .map(|info| info.type_key.clone())
    }
}
