use crate::natives::{Natives, build_native_mapping};
use crate::values::{CompiledValue, CraneliftTypes};
use crate::{Functions, Globals, RuntimeFunctions};
use calibre_lir::ast::{BlockId, LirLiteral, LirNodeType, LirTerminator};
use calibre_lir::environment::{LirFunction, LirRegistry, LirTypeKind};
use calibre_lir::{MirDataType, TypeKey};
use calibre_mir::symbols::VariableKey;
use calibre_parser::ast::nodes::VarType;
use cranelift::codegen::ir::SigRef;
use cranelift::codegen::isa::TargetIsa;
use cranelift::prelude::*;
use cranelift_module::{FuncId, Module};
use rustc_hash::{FxHashMap, FxHashSet, FxHasher};
use std::error::Error;
use std::sync::Arc;
use ustr::Ustr;

pub mod access;
pub mod expression;
pub mod ffi;
pub mod flow;
pub mod functions;
pub mod literals;
pub mod memory;
pub mod statements;

pub trait CraneliftTranslation {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>>;
}

pub type Variables = FxHashMap<VariableKey, (MirDataType, Variable, Type)>;

pub struct FunctionTranslator<'a, M: Module> {
    pub types: &'a CraneliftTypes,
    pub builder: FunctionBuilder<'a>,
    pub module: &'a mut M,
    pub variables: Variables,
    pub globals: &'a Globals,
    pub functions: &'a Functions,
    pub registry: &'a LirRegistry,
    pub natives: Natives,
    pub runtime_functions: &'a RuntimeFunctions,
    pub counter: &'a mut i64,
    pub memo_hash: Option<Value>,
    pub return_type: MirDataType,
    pub isa: Arc<dyn TargetIsa>,
    pub boxed_vars: FxHashMap<VariableKey, CompiledValue>,
    pub function_ids: &'a FxHashMap<VariableKey, FuncId>,
    pub mutable_captures: FxHashSet<VariableKey>,
    pub indirect_call_sig: Option<SigRef>,
    pub current_function: Option<VariableKey>,
    pub self_env: Option<Value>,
    pub frame_mark: Option<Value>,
}

impl<'a, M: Module> FunctionTranslator<'a, M> {
    #[allow(clippy::too_many_arguments)]
    pub fn new(
        builder: FunctionBuilder<'a>,
        module: &'a mut M,
        registry: &'a LirRegistry,
        types: &'a CraneliftTypes,
        globals: &'a Globals,
        functions: &'a Functions,
        runtime_functions: &'a RuntimeFunctions,
        counter: &'a mut i64,
        return_type: MirDataType,
        isa: Arc<dyn TargetIsa>,
        function_ids: &'a FxHashMap<VariableKey, FuncId>,
    ) -> Self {
        let natives = build_native_mapping(registry);

        Self {
            types,
            builder,
            module,
            registry,
            variables: FxHashMap::default(),
            boxed_vars: FxHashMap::default(),
            mutable_captures: FxHashSet::default(),
            indirect_call_sig: None,
            current_function: None,
            self_env: None,
            frame_mark: None,
            globals,
            functions,
            natives,
            runtime_functions,
            counter,
            memo_hash: None,
            return_type,
            isa,
            function_ids,
        }
    }

    pub fn int_const(&mut self, value: i64) -> Value {
        self.builder.ins().iconst(self.types.int(), value)
    }

    pub fn runtime_call(&mut self, name: &str, args: &[Value]) -> Result<Value, Box<dyn Error>> {
        let func_id = *self
            .runtime_functions
            .get(name)
            .ok_or(format!("{} not found in runtime_functions", name))?;

        let func_ref = self.module.declare_func_in_func(func_id, self.builder.func);

        let call = self.builder.ins().call(func_ref, args);
        let results = self.builder.inst_results(call);

        results
            .first()
            .copied()
            .ok_or_else(|| format!("runtime function {} returned no value", name).into())
    }

    pub fn runtime_call_void(&mut self, name: &str, args: &[Value]) -> Result<(), Box<dyn Error>> {
        let func_id = *self
            .runtime_functions
            .get(name)
            .ok_or(format!("{} not found in runtime_functions", name))?;

        let func_ref = self.module.declare_func_in_func(func_id, self.builder.func);
        self.builder.ins().call(func_ref, args);

        Ok(())
    }

    pub fn task_local_index(&self, key: &VariableKey) -> Option<i64> {
        self.registry
            .task_locals
            .iter()
            .position(|task_local| task_local == key)
            .map(|index| index as i64)
    }

    pub(crate) fn register_types(&mut self) -> Result<(), Box<dyn Error>> {
        #[allow(clippy::type_complexity)]
        let mut types: Vec<(TypeKey, LirTypeKind, Vec<(Ustr, String, String)>)> = self
            .registry
            .types
            .iter()
            .map(|(key, ty)| {
                let (kind, info) = ty.to_kind_and_info();

                let members = info
                    .members
                    .iter()
                    .map(|member| {
                        (
                            member.name,
                            member
                                .data_type
                                .as_ref()
                                .map(|ty| ty.to_string())
                                .unwrap_or_default(),
                            serde_json::to_string(&member.tags)
                                .unwrap_or_else(|_| "[]".to_string()),
                        )
                    })
                    .collect::<Vec<_>>();

                (key.clone(), kind, members)
            })
            .collect();

        types.sort_by_key(|a| a.0.to_string());

        for (key, kind, members) in types {
            let id_value = self.int_const(key.get_type_id() as i64);
            let kind_value = self.int_const(i64::from(kind));
            let count_value = self.int_const(members.len() as i64);

            let name = LirLiteral::String(Ustr::from(key.to_string().as_str()))
                .translate(self, Some(MirDataType::Str))?;

            self.runtime_call(
                "calibre_type_register",
                &[id_value, name.value, kind_value, count_value],
            )?;

            for (index, (member, member_type, tags)) in members.iter().enumerate() {
                let member_name =
                    LirLiteral::String(*member).translate(self, Some(MirDataType::Str))?;

                let member_type_name = LirLiteral::String(Ustr::from(member_type.as_str()))
                    .translate(self, Some(MirDataType::Str))?;

                let tags_literal = LirLiteral::String(Ustr::from(tags.as_str()))
                    .translate(self, Some(MirDataType::Str))?;

                let index_value = self.int_const(index as i64);

                self.runtime_call_void(
                    "calibre_type_register_member",
                    &[
                        id_value,
                        index_value,
                        member_name.value,
                        member_type_name.value,
                        tags_literal.value,
                    ],
                )?;
            }

            let default_key = key.default_function_key();

            if let Some(function) = self.registry.functions.get(&default_key)
                && function.captures.is_empty()
                && let Some(&entry_id) = self.function_ids.get(&default_key)
            {
                let func_ref = self
                    .module
                    .declare_func_in_func(entry_id, self.builder.func);

                let function_ptr = self.builder.ins().func_addr(self.types.ptr(), func_ref);

                let return_tag =
                    self.int_const(function.return_type.type_tag(self.registry.enums()) as i64);

                self.runtime_call_void(
                    "calibre_reflect_register_default",
                    &[id_value, function_ptr, return_tag],
                )?;
            }
        }

        Ok(())
    }

    pub fn runtime_lifecycle_call(
        &mut self,
        func_key: &VariableKey,
        phase: i64,
    ) -> Result<(), Box<dyn Error>> {
        let Some(func_id) = self.functions.get(func_key).cloned() else {
            return Ok(());
        };

        let func_ref = self.module.declare_func_in_func(func_id, self.builder.func);

        let args = if self
            .registry
            .functions
            .get(func_key)
            .is_some_and(|f| !f.captures.is_empty())
        {
            vec![self.int_const(0)]
        } else {
            Vec::new()
        };

        let call = self.builder.ins().call(func_ref, &args);
        let result = self.builder.inst_results(call);

        let Some(&result) = result.first() else {
            return Ok(());
        };

        let return_type = self
            .registry
            .functions
            .get(func_key)
            .map(|f| f.return_type.clone())
            .unwrap_or(MirDataType::Null);

        if !return_type.is_option() && !return_type.is_result() && !return_type.is_int() {
            return Ok(());
        }

        let payload = self.convert_to_i64(CompiledValue::new(result, return_type.clone()))?;
        let tag = self.int_const(return_type.type_tag(self.registry.enums()) as i64);
        let phase = self.int_const(phase);

        self.runtime_call_void("calibre_exit_check", &[tag, payload, phase])?;

        Ok(())
    }

    pub(crate) fn set_type_for_ptr(
        &mut self,
        ptr: Value,
        data_type: &MirDataType,
    ) -> Result<(), Box<dyn Error>> {
        let (type_id, name) = if let Some(id) = self.registry.get_type_id(data_type) {
            (id as i64, self.int_const(0))
        } else {
            let descriptor = data_type.clone().unwrap_ffi().to_string();
            let name = LirLiteral::String(Ustr::from(descriptor.as_str()))
                .translate(self, Some(MirDataType::Str))?;

            (
                LirRegistry::get_type_from_string(&descriptor) as i64,
                name.value,
            )
        };

        let type_id = self.int_const(type_id);
        let tag = self.int_const(data_type.type_tag(self.registry.enums()) as i64);

        self.runtime_call_void("calibre_gc_set_type", &[ptr, type_id, tag, name])
    }

    pub(crate) fn unwrap_ref_value(
        &mut self,
        mut value: CompiledValue,
        target: &MirDataType,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        fn mut_depth(data_type: &MirDataType) -> usize {
            let mut depth = 0;
            let mut current = data_type;
            while let MirDataType::Mut(inner) = current {
                depth += 1;
                current = inner;
            }
            depth
        }

        let target_depth = mut_depth(target);

        while mut_depth(&value.data_type) > target_depth {
            let MirDataType::Mut(inner) = value.data_type.clone() else {
                break;
            };

            let payload = self.runtime_call(
                if inner.is_dyn() {
                    "calibre_deref_dyn"
                } else {
                    "calibre_deref"
                },
                &[value.value],
            )?;

            value = CompiledValue::new(payload, *inner);
        }

        if target.is_mut() {
            return Ok(value);
        }

        while let MirDataType::Mut(inner) = value.data_type.clone() {
            let payload = self.runtime_call(
                if inner.is_dyn() {
                    "calibre_deref_dyn"
                } else {
                    "calibre_deref"
                },
                &[value.value],
            )?;

            value = CompiledValue::new(payload, *inner);
        }

        if value.data_type.is_dyn() && !target.is_dyn() && !target.is_mut() {
            let payload = self.runtime_call("calibre_dyn_unbox", &[value.value])?;

            value.data_type = target.clone().unwrap_ffi();
            value.value = self.convert_from_i64(payload, &value.data_type);
        }

        Ok(value)
    }

    pub(crate) fn coerce_to_dyn(
        &mut self,
        value: CompiledValue,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        if value.data_type.is_dyn() {
            return Ok(value);
        }

        if value.data_type.is_mut() {
            let tag = self.int_const(value.data_type.type_tag(self.registry.enums()) as i64);
            let payload = self.convert_to_i64(value)?;
            let value = self.runtime_call("calibre_dyn_box", &[tag, payload])?;

            return Ok(CompiledValue::new(value, MirDataType::Dynamic));
        }

        let value = self.unwrap_ref_value(value, &MirDataType::Dynamic)?;

        if let Some(value) = self.box_dyn_if_scalar(&MirDataType::Dynamic, &value)? {
            return Ok(CompiledValue::new(value, MirDataType::Dynamic));
        }

        let payload = self.convert_to_i64(value)?;
        Ok(CompiledValue::new(payload, MirDataType::Dynamic))
    }

    pub(crate) fn box_dyn_if_scalar(
        &mut self,
        target: &MirDataType,
        value: &CompiledValue,
    ) -> Result<Option<Value>, Box<dyn Error>> {
        if value.data_type.is_boxed() || !target.is_dyn() || value.data_type.is_dyn() {
            return Ok(None);
        }

        let tag = self.int_const(value.data_type.type_tag(self.registry.enums()) as i64);
        let payload = self.convert_to_i64(value.clone())?;

        Ok(Some(self.runtime_call("calibre_dyn_box", &[tag, payload])?))
    }

    pub(crate) fn box_value(
        &mut self,
        data_type: &MirDataType,
        value: CompiledValue,
    ) -> Result<Value, Box<dyn Error>> {
        let value = self.unwrap_ref_value(value, data_type)?;

        let value = if let Some(value) = self.box_dyn_if_scalar(data_type, &value)? {
            value
        } else {
            self.convert_to_i64(value)?
        };

        let tag = self.int_const(data_type.type_tag(self.registry.enums()) as i64);
        self.runtime_call("calibre_value_cell_new", &[tag, value])
    }

    pub(crate) fn store_boxed(
        &mut self,
        boxed: CompiledValue,
        value: CompiledValue,
    ) -> Result<Value, Box<dyn Error>> {
        let func_id = *self
            .runtime_functions
            .get("calibre_set_ref")
            .ok_or("calibre_set_ref not found in runtime_functions")?;

        let func_ref = self.module.declare_func_in_func(func_id, self.builder.func);

        let target = if boxed.data_type.is_mut() {
            boxed.data_type.unwrap_all_muts().clone()
        } else {
            boxed.data_type.clone()
        };

        let value =
            if !boxed.data_type.is_mut() && boxed.data_type.is_dyn() && value.data_type.is_mut() {
                self.coerce_to_dyn(value)?
            } else {
                value
            };

        let value = self.unwrap_ref_value(value, &target)?;

        let value = if let Some(value) = self.box_dyn_if_scalar(&target, &value)? {
            value
        } else {
            self.convert_to_i64(value)?
        };

        let tag = self.int_const(target.type_tag(self.registry.enums()) as i64);

        let call = self
            .builder
            .ins()
            .call(func_ref, &[boxed.value, tag, value]);

        let results = self.builder.inst_results(call);

        results
            .first()
            .copied()
            .ok_or_else(|| "calibre_set_ref returned no value".into())
    }

    fn translate_boxed_var(
        &mut self,
        value: CompiledValue,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let data_type = value.data_type.unwrap_ffi();

        if data_type.is_mut() {
            return Ok(CompiledValue::new(value.value, data_type));
        }

        let value = self.runtime_call("calibre_deref", &[value.value])?;
        let value = self.convert_from_i64(value, &data_type);

        Ok(CompiledValue::new(value, data_type))
    }

    pub fn translate_function(mut self, function: LirFunction) -> Result<(), Box<dyn Error>> {
        let local_names: FxHashSet<VariableKey> = function
            .blocks
            .iter()
            .flatten()
            .flat_map(|block| {
                block
                    .instructions
                    .iter()
                    .filter_map(|node| node.node_type.local_name().cloned())
            })
            .collect();

        self.mutable_captures = self
            .registry
            .functions
            .iter()
            .flat_map(|(func_name, f)| {
                f.captures
                    .iter()
                    .map(move |c| (func_name.clone(), c.clone()))
            })
            .filter(|(_, c)| c.mutable)
            .map(|(_, c)| c.name.clone())
            .filter(|name| local_names.contains(name))
            .collect();

        self.current_function = Some(function.name.clone());
        let has_captures = !function.captures.is_empty();
        let param_offset = usize::from(has_captures);

        let block_map: FxHashMap<BlockId, Block> = function
            .blocks
            .iter()
            .flatten()
            .map(|b| {
                let block = self.builder.create_block();
                (b.id, block)
            })
            .collect();

        let entry_block = self.builder.create_block();

        self.builder
            .append_block_params_for_function_params(entry_block);
        self.builder.switch_to_block(entry_block);

        let block_params = self.builder.block_params(entry_block).to_vec();

        if let Ok(mark) = self.runtime_call("calibre_gc_root_mark", &[]) {
            self.frame_mark = Some(mark);
        }

        let mut selected_memo_param = None;
        let mut multiple_memo_params = false;

        if function.memo {
            for (i, param) in function.params.iter().enumerate() {
                if function.memo_params == 0 || (function.memo_params & (1 << i) != 0) {
                    if selected_memo_param.is_some() {
                        multiple_memo_params = true;
                        break;
                    }
                    selected_memo_param = Some((i, param));
                }
            }
        }

        let single_memo_param = if multiple_memo_params {
            None
        } else {
            selected_memo_param
        };

        let mut memo_hash = None;

        let memo_hasher = if function.memo {
            if let Some((i, param)) = single_memo_param {
                let value = block_params
                    .get(i + param_offset)
                    .copied()
                    .ok_or("memo parameter not found in compiled function parameters")?;

                let counter = self.int_const(*self.counter);
                *self.counter += 1;

                let tag = self.int_const(param.data_type.type_tag(self.registry.enums()) as i64);

                let value =
                    self.convert_to_i64(CompiledValue::new(value, param.data_type.clone()))?;

                memo_hash = Some(self.runtime_call("calibre_hash_single", &[counter, tag, value])?);

                None
            } else {
                let hash_init_func = *self
                    .runtime_functions
                    .get("calibre_hash_init")
                    .ok_or("calibre_hash_init not found in runtime_functions")?;

                let hasher_slot = self.builder.create_sized_stack_slot(StackSlotData::new(
                    StackSlotKind::ExplicitSlot,
                    std::mem::size_of::<FxHasher>() as u32,
                    std::mem::align_of::<FxHasher>().trailing_zeros() as u8,
                ));

                let hasher = self.builder.ins().stack_addr(types::I64, hasher_slot, 0);
                let hash_init_ref = self
                    .module
                    .declare_func_in_func(hash_init_func, self.builder.func);

                self.builder.ins().call(hash_init_ref, &[hasher]);

                let counter = self.int_const(*self.counter);
                *self.counter += 1;

                let tag = MirDataType::Int.type_tag(self.registry.enums()) as i64;
                let tag = self.int_const(tag);

                let hash_add_func = *self
                    .runtime_functions
                    .get("calibre_hash_add")
                    .ok_or("calibre_hash_add not found in runtime_functions")?;

                let hash_add_ref = self
                    .module
                    .declare_func_in_func(hash_add_func, self.builder.func);

                self.builder
                    .ins()
                    .call(hash_add_ref, &[hasher, tag, counter]);

                Some(hasher)
            }
        } else {
            None
        };

        for (i, param) in function.params.iter().enumerate() {
            let cl_ty = self.types.to_cranelift_type(&param.data_type);
            let var = self.builder.declare_var(cl_ty);

            let needs_box = function.captured_params & (1 << i) != 0
                || (function.referenced_params & (1 << i) != 0 && !param.data_type.is_mut())
                || (param.var_type == VarType::Mutable && !param.data_type.is_mut())
                || (!param.data_type.is_mut() && param.data_type.is_boxed());

            if let Some(&value) = block_params.get(i + param_offset) {
                let value = CompiledValue::new(value, param.data_type.clone());

                if function.memo
                    && let Some(hasher_ptr) = memo_hasher
                    && (function.memo_params == 0 || (function.memo_params & (1 << i) != 0))
                {
                    let tag = param.data_type.type_tag(self.registry.enums()) as i64;
                    let tag = self.int_const(tag);

                    let value = self.convert_to_i64(value.clone())?;

                    let hash_add_func = *self
                        .runtime_functions
                        .get("calibre_hash_add")
                        .ok_or("calibre_hash_add not found in runtime_functions")?;

                    let hash_add_ref = self
                        .module
                        .declare_func_in_func(hash_add_func, self.builder.func);

                    self.builder
                        .ins()
                        .call(hash_add_ref, &[hasher_ptr, tag, value]);
                }

                let value =
                    if param.var_type == VarType::Mutable && !param.data_type.is_mut() {
                        let func_id = self.runtime_functions.get("calibre_deep_clone").ok_or(
                            String::from("calibre_deep_clone not found in runtime_functions"),
                        )?;

                        let func_ref = self
                            .module
                            .declare_func_in_func(*func_id, self.builder.func);

                        let tag = value.data_type.type_tag(self.registry.enums()) as i64;
                        let tag = self.int_const(tag);

                        let value = self.convert_to_i64(value)?;

                        let call = self.builder.ins().call(func_ref, &[tag, value]);

                        self.builder.inst_results(call)[0]
                    } else {
                        value.value
                    };

                if needs_box {
                    if param.data_type.is_mut() {
                        self.boxed_vars.insert(
                            param.identifier.clone(),
                            CompiledValue::new(value, param.data_type.clone()),
                        );
                    } else {
                        let value = self.box_value(
                            &param.data_type,
                            CompiledValue::new(value, param.data_type.clone()),
                        )?;

                        self.frame_root_cell_perm(value);

                        self.boxed_vars.insert(
                            param.identifier.clone(),
                            CompiledValue::new(value, param.data_type.clone()),
                        );
                    }
                } else {
                    self.builder.def_var(var, value);
                }
            }

            if !needs_box {
                self.variables.insert(
                    param.identifier.clone(),
                    (param.data_type.clone(), var, cl_ty),
                );
            }
        }

        if has_captures {
            let env = block_params
                .first()
                .copied()
                .unwrap_or_else(|| self.int_const(0));
            self.self_env = Some(env);

            for (i, capture) in function.captures.iter().enumerate() {
                let data_type = capture.data_type.clone().unwrap_ffi();

                if !capture.mutable && self.functions.contains_key(&capture.name) {
                    let func_id = self
                        .function_ids
                        .get(&capture.name)
                        .copied()
                        .ok_or(format!(
                            "no uniform entry for captured function {}",
                            capture.name
                        ))?;

                    let func_ref = self.module.declare_func_in_func(func_id, self.builder.func);

                    let func_ptr = self.builder.ins().func_addr(self.types.ptr(), func_ref);

                    let field_count = self.int_const(1);
                    let closure =
                        self.runtime_call("calibre_fn_closure_new", &[field_count, func_ptr])?;
                    self.frame_root_cell_perm(closure);

                    let cl_ty = self.types.to_cranelift_type(&data_type);
                    let var = self.builder.declare_var(cl_ty);

                    self.builder.def_var(var, closure);
                    self.variables
                        .insert(capture.name.clone(), (data_type.clone(), var, cl_ty));

                    continue;
                }

                if self.globals.contains_key(&capture.name)
                    || self.natives.contains_key(&capture.name)
                {
                    continue;
                }

                let index = self.int_const(i as i64 + 1);
                let payload =
                    self.runtime_call("calibre_aggregate_get_field_and_deref", &[env, index])?;

                if capture.mutable {
                    self.boxed_vars.insert(
                        capture.name.clone(),
                        CompiledValue::new(payload, data_type.clone()),
                    );
                } else {
                    let cl_ty = self.types.to_cranelift_type(&data_type);
                    let var = self.builder.declare_var(cl_ty);
                    let value = self.convert_from_i64(payload, &data_type);
                    self.root_gc_value_perm(&CompiledValue::new(value, data_type.clone()));

                    self.builder.def_var(var, value);
                    self.variables
                        .insert(capture.name.clone(), (data_type.clone(), var, cl_ty));
                }
            }
        }

        let mut boxed_locals = function
            .blocks
            .iter()
            .flatten()
            .flat_map(|block| block.instructions.iter())
            .filter_map(|node| match &node.node_type {
                LirNodeType::Declare(decl)
                    if (decl.is_referenced
                        || self.mutable_captures.contains(&decl.dest)
                        || decl.data_type.is_boxed())
                        && !decl.data_type.is_mut()
                        && !self.boxed_vars.contains_key(&decl.dest)
                        && !self.variables.contains_key(&decl.dest)
                        && !self.globals.contains_key(&decl.dest)
                        && !self.functions.contains_key(&decl.dest)
                        && !self.natives.contains_key(&decl.dest) =>
                {
                    Some((decl.dest.clone(), decl.data_type.clone()))
                }
                _ => None,
            })
            .collect::<Vec<_>>();

        let mut seen = FxHashSet::default();
        boxed_locals.retain(|(name, _)| seen.insert(name.clone()));

        for (name, data_type) in boxed_locals {
            let zero = self.int_const(0);

            let value = self.box_value(
                &MirDataType::Null,
                CompiledValue::new(zero, MirDataType::Null),
            )?;

            self.frame_root_cell_perm(value);

            self.boxed_vars
                .insert(name, CompiledValue::new(value, data_type));
        }

        let memo_hash = match (memo_hash, memo_hasher) {
            (Some(hash), _) => Some(hash),
            (None, Some(hasher_ptr)) => {
                let hash_finish_func = *self
                    .runtime_functions
                    .get("calibre_hash_finish")
                    .ok_or("calibre_hash_finish not found in runtime_functions")?;

                let hash_finish_ref = self
                    .module
                    .declare_func_in_func(hash_finish_func, self.builder.func);

                let hash = self.builder.ins().call(hash_finish_ref, &[hasher_ptr]);
                Some(self.builder.inst_results(hash)[0])
            }
            (None, None) => None,
        };

        if let Some(hash) = memo_hash {
            let memo_contains_func = *self
                .runtime_functions
                .get("calibre_memo_contains")
                .ok_or("calibre_memo_contains not found in runtime_functions")?;

            let memo_contains_ref = self
                .module
                .declare_func_in_func(memo_contains_func, self.builder.func);

            let contains = self.builder.ins().call(memo_contains_ref, &[hash]);
            let contains = self.builder.inst_results(contains)[0];

            let cache_hit_block = self.builder.create_block();
            let cache_miss_block = self.builder.create_block();

            self.builder
                .ins()
                .brif(contains, cache_hit_block, &[], cache_miss_block, &[]);
            self.builder.switch_to_block(cache_hit_block);

            let memo_get_func = *self
                .runtime_functions
                .get("calibre_memo_get")
                .ok_or("calibre_memo_get not found in runtime_functions")?;

            let memo_get_ref = self
                .module
                .declare_func_in_func(memo_get_func, self.builder.func);

            let value = self.builder.ins().call(memo_get_ref, &[hash]);
            let value = self.builder.inst_results(value)[0];

            let value = self.cast_value(
                CompiledValue::new(value, function.return_type.clone()),
                &function.return_type,
            )?;

            self.emit_root_restore();
            self.builder.ins().return_(&[value]);
            self.builder.switch_to_block(cache_miss_block);

            self.memo_hash = Some(hash);
        }

        let first_id = function.blocks.iter().flatten().next().map(|b| b.id);
        if let Some(first_id) = first_id {
            if let Some(&target) = block_map.get(&first_id) {
                self.builder.ins().jump(target, &[]);
            }
        } else {
            // Function has no blocks
            if function.return_type.is_null() || function.return_type == MirDataType::Never {
                self.builder.ins().return_(&[]);
            } else if function.return_type == MirDataType::Float {
                let zero = self.builder.ins().f64const(0.0);
                self.builder.ins().return_(&[zero]);
            } else {
                let ty = self.types.to_cranelift_type(&function.return_type);
                let zero = self.builder.ins().iconst(ty, 0);
                self.builder.ins().return_(&[zero]);
            }
        }

        self.builder.seal_block(entry_block);

        for b in function.blocks.into_iter().flatten() {
            let Some(&cl_block) = block_map.get(&b.id) else {
                continue;
            };
            self.builder.switch_to_block(cl_block);

            for x in b.instructions {
                let temp_mark = self.runtime_call("calibre_gc_temp_mark", &[])?;
                x.node_type.translate(&mut self, None)?;
                self.runtime_call_void("calibre_gc_temp_restore", &[temp_mark])?;
            }

            if let Some(terminator) = b.terminator {
                self.translate_terminator(terminator, &block_map)?;
            } else {
                // If block has no terminator
                self.emit_root_restore();

                if function.return_type.is_null() || function.return_type == MirDataType::Never {
                    self.builder.ins().return_(&[]);
                } else if function.return_type == MirDataType::Float {
                    let zero = self.builder.ins().f64const(0.0);
                    self.builder.ins().return_(&[zero]);
                } else {
                    let ty = self.types.to_cranelift_type(&function.return_type);
                    let zero = self.builder.ins().iconst(ty, 0);
                    self.builder.ins().return_(&[zero]);
                }
            }
        }

        self.builder.seal_all_blocks();
        let frontend_config = self.isa.frontend_config();
        self.builder.finalize(frontend_config);

        Ok(())
    }

    fn translate_terminator(
        &mut self,
        term: LirTerminator,
        block_map: &FxHashMap<BlockId, Block>,
    ) -> Result<(), Box<dyn Error>> {
        match term {
            LirTerminator::Jump { target, .. } => {
                let dest = block_map[&target];
                self.builder.ins().jump(dest, &[]);
            }
            LirTerminator::Branch {
                condition,
                then_block,
                else_block,
                ..
            } => {
                let condition_value = condition.translate(self, Some(MirDataType::Bool))?;
                let then_dest = block_map[&then_block];

                if let Some(else_block) = else_block {
                    let else_dest = block_map[&else_block];

                    self.builder
                        .ins()
                        .brif(condition_value.value, then_dest, &[], else_dest, &[]);
                } else {
                    let fallthrough = self.builder.create_block();

                    self.builder.ins().brif(
                        condition_value.value,
                        then_dest,
                        &[],
                        fallthrough,
                        &[],
                    );

                    self.builder.switch_to_block(fallthrough);
                }
            }
            LirTerminator::Return { value, .. } => {
                let returns_value =
                    !self.return_type.is_null() && self.return_type != MirDataType::Never;

                if let Some(value) = value {
                    let value = value.translate(self, Some(self.return_type.clone()))?;

                    if returns_value {
                        if let Some(hash) = self.memo_hash {
                            let payload = self.convert_to_i64(value.clone())?;

                            let memo_set_func = *self
                                .runtime_functions
                                .get("calibre_memo_set")
                                .ok_or("calibre_memo_set not found in runtime_functions")?;

                            let memo_set_ref = self
                                .module
                                .declare_func_in_func(memo_set_func, self.builder.func);

                            self.builder.ins().call(memo_set_ref, &[hash, payload]);
                        }

                        let return_type = self.return_type.clone();
                        let ret = self.cast_value(value, &return_type)?;
                        self.emit_root_restore();
                        self.builder.ins().return_(&[ret]);
                    } else {
                        self.emit_root_restore();
                        self.builder.ins().return_(&[]);
                    }
                } else {
                    self.emit_root_restore();
                    self.builder.ins().return_(&[]);
                }
            }
        }

        Ok(())
    }

    pub(crate) fn frame_root_cell(&mut self, value: Value) {
        let _ = self.runtime_call_void("calibre_gc_frame_root", &[value]);
    }

    pub(crate) fn frame_root_cell_perm(&mut self, value: Value) {
        let _ = self.runtime_call_void("calibre_gc_frame_root_perm", &[value]);
    }

    pub(crate) fn root_gc_value(&mut self, value: &CompiledValue) {
        if value.data_type.is_gc_pointer() {
            self.frame_root_cell(value.value);
        }
    }

    pub(crate) fn root_gc_value_perm(&mut self, value: &CompiledValue) {
        if value.data_type.is_gc_pointer() {
            self.frame_root_cell_perm(value.value);
        }
    }

    pub(crate) fn emit_root_restore(&mut self) {
        if let Some(mark) = self.frame_mark {
            let _ = self.runtime_call_void("calibre_gc_root_restore", &[mark]);
        }
    }
}

impl CraneliftTranslation for LirNodeType {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let result = match self {
            LirNodeType::Noop | LirNodeType::ExternFunction(_) => {
                let val = translator.builder.ins().iconst(translator.types.int(), 0);
                Ok(CompiledValue::new(val, MirDataType::Null))
            }
            LirNodeType::Literal(x) => x.translate(translator, data_type),
            LirNodeType::Load(x) => x.translate(translator, data_type),
            LirNodeType::Declare(x) => x.translate(translator, data_type),
            LirNodeType::Assign(x) => x.translate(translator, data_type),
            LirNodeType::Binary(x) => x.translate(translator, data_type),
            LirNodeType::Comparison(x) => x.translate(translator, data_type),
            LirNodeType::Call(x) => x.translate(translator, data_type),
            LirNodeType::Closure(x) => x.translate(translator, data_type),
            LirNodeType::As(x) => x.translate(translator, data_type),
            LirNodeType::Is(x) => x.translate(translator, data_type),
            LirNodeType::Ref(x) => x.translate(translator, data_type),
            LirNodeType::RefLoad(x) => x.translate(translator, data_type),
            LirNodeType::Deref(x) => x.translate(translator, data_type),
            LirNodeType::Discriminant(x) => x.translate(translator, data_type),
            LirNodeType::Move(x) => x.translate(translator, data_type),
            LirNodeType::Clone(x) => x.translate(translator, data_type),
            LirNodeType::Drop(x) => x.translate(translator, data_type),
            LirNodeType::Member(x) => x.translate(translator, data_type),
            LirNodeType::Aggregate(x) => x.translate(translator, data_type),
            LirNodeType::Enum(x) => x.translate(translator, data_type),
            LirNodeType::List(x) => x.translate(translator, data_type),
            LirNodeType::Range(x) => x.translate(translator, data_type),
            LirNodeType::Index(x) => x.translate(translator, data_type),
            LirNodeType::Spawn(x) => x.translate(translator, data_type),
        }?;

        translator.root_gc_value(&result);
        Ok(result)
    }
}
