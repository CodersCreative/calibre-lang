use crate::{
    translation::{CraneliftTranslation, FunctionTranslator},
    values::CompiledValue,
};
use calibre_lir::{
    MirDataType,
    ast::{LirAssign, LirDeclare, LirLValue, LirNodeType},
};
use cranelift::codegen::ir::MachMemFlags;
use cranelift::prelude::*;
use cranelift_module::Module;
use std::error::Error;

impl CraneliftTranslation for LirDeclare {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let value = self
            .value
            .translate(translator, Some(self.data_type.clone()))?;

        let value = if self.data_type.is_dyn() && value.data_type.is_mut() {
            value
        } else {
            translator.unwrap_ref_value(value, &self.data_type)?
        };

        if let Some(index) = translator.task_local_index(&self.dest) {
            let index_value = translator.int_const(index);
            let payload = translator.convert_to_i64(value.clone())?;

            translator.runtime_call_void("calibre_task_local_set", &[index_value, payload])?;

            return Ok(CompiledValue::new(value.value, value.data_type.clone()));
        }

        if let Some((data_type, data_id)) = translator.globals.get(&self.dest).cloned() {
            let global = translator
                .module
                .declare_data_in_func(data_id, translator.builder.func);

            let addr = translator
                .builder
                .ins()
                .symbol_value(translator.types.ptr(), global);

            let cl_type = translator.types.to_cranelift_type(&data_type);
            let value = translator.cast_to(cl_type, value);

            translator
                .builder
                .ins()
                .store(MachMemFlags::new(), value, addr, 0);

            if data_type.is_gc_pointer() {
                translator.runtime_call_void("calibre_gc_add_root", &[value])?;
            }

            return Ok(CompiledValue::new(value, data_type));
        }

        if !self.data_type.is_mut()
            && (self.is_referenced
                || translator.mutable_captures.contains(&self.dest)
                || self.data_type.is_boxed())
        {
            if let Some(existing) = translator.boxed_vars.get(&self.dest).cloned() {
                translator.store_boxed(existing.clone(), value)?;
                return Ok(CompiledValue::new(existing.value, self.data_type.clone()));
            }

            let value = translator.box_value(&self.data_type, value)?;
            translator.frame_root_cell_perm(value);

            translator.boxed_vars.insert(
                self.dest.clone(),
                CompiledValue::new(value, self.data_type.clone()),
            );

            return Ok(CompiledValue::new(value, self.data_type.clone()));
        }

        if self.data_type.is_mut() && translator.mutable_captures.contains(&self.dest) {
            translator.boxed_vars.insert(
                self.dest.clone(),
                CompiledValue::new(value.value, self.data_type.clone()),
            );

            return Ok(CompiledValue::new(value.value, self.data_type.clone()));
        }

        let value = if self.data_type.is_dyn() {
            translator.coerce_to_dyn(value)?
        } else {
            value
        };

        let ty = translator.types.to_cranelift_type(&self.data_type);
        let var = translator.builder.declare_var(ty);

        let stored = translator.cast_to(ty, value.clone());
        translator.builder.def_var(var, stored);
        translator
            .variables
            .insert(self.dest.clone(), (self.data_type.clone(), var, ty));

        translator.root_gc_value_perm(&CompiledValue::new(stored, self.data_type.clone()));

        Ok(value)
    }
}

impl CraneliftTranslation for LirAssign {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        match self.dest {
            LirLValue::Var(key) => {
                if let Some(boxed) = translator.boxed_vars.get(&key).cloned() {
                    let value = self
                        .value
                        .translate(translator, Some(boxed.data_type.clone()))?;

                    let data_type = boxed.data_type.clone().unwrap_ffi();
                    let old = translator.store_boxed(boxed, value)?;
                    let old = translator.convert_from_i64(old, &data_type);

                    return Ok(CompiledValue::new(old, data_type));
                }

                if let Some((data_type, var, var_ty)) = translator.variables.get(&key).cloned() {
                    let value = self.value.translate(translator, Some(data_type.clone()))?;
                    let value = translator.unwrap_ref_value(value, &data_type)?;

                    if data_type.is_mut() && !value.data_type.is_mut() {
                        let ptr = translator.builder.use_var(var);

                        let tag = translator.builder.ins().iconst(
                            translator.types.int(),
                            data_type
                                .unwrap_all_muts()
                                .type_tag(translator.registry.enums())
                                as i64,
                        );

                        let payload = translator.convert_to_i64(value)?;

                        let func_id = translator
                            .runtime_functions
                            .get("calibre_set_ref")
                            .ok_or("calibre_set_ref not found in runtime_functions")?;

                        let func_ref = translator
                            .module
                            .declare_func_in_func(*func_id, translator.builder.func);

                        let call = translator
                            .builder
                            .ins()
                            .call(func_ref, &[ptr, tag, payload]);

                        let old_payload = translator.builder.inst_results(call)[0];

                        let pointee = match &data_type {
                            MirDataType::Mut(inner) => (**inner).clone(),
                            _ => data_type.clone(),
                        }
                        .unwrap_ffi();

                        let old = translator.convert_from_i64(old_payload, &pointee);

                        return Ok(CompiledValue::new(old, pointee));
                    }

                    let value = if data_type.is_dyn() {
                        translator.coerce_to_dyn(value)?
                    } else {
                        value
                    };

                    translator.root_gc_value_perm(&value);

                    let old = translator.builder.use_var(var);

                    let stored = translator.cast_to(var_ty, value.clone());
                    translator.builder.def_var(var, stored);

                    if data_type.is_null() && !value.data_type.is_null() {
                        translator
                            .variables
                            .insert(key, (value.data_type.clone(), var, var_ty));
                    }

                    Ok(CompiledValue::new(old, data_type))
                } else if let Some((data_type, data_id)) = translator.globals.get(&key).cloned() {
                    let value = self.value.translate(translator, Some(data_type.clone()))?;

                    if let Some(index) = translator.task_local_index(&key) {
                        let index_value = translator.int_const(index);

                        let old =
                            translator.runtime_call("calibre_task_local_get", &[index_value])?;
                        let old = translator.convert_from_i64(old, &data_type);

                        let value = translator.convert_to_i64(value)?;

                        translator
                            .runtime_call_void("calibre_task_local_set", &[index_value, value])?;

                        return Ok(CompiledValue::new(old, data_type));
                    }

                    let global = translator
                        .module
                        .declare_data_in_func(data_id, translator.builder.func);

                    let addr = translator
                        .builder
                        .ins()
                        .symbol_value(translator.types.ptr(), global);

                    let cl_type = translator.types.to_cranelift_type(&data_type);

                    let old = translator
                        .builder
                        .ins()
                        .load(cl_type, MachMemFlags::new(), addr, 0);

                    translator
                        .builder
                        .ins()
                        .store(MachMemFlags::new(), value.value, addr, 0);

                    if data_type.is_gc_pointer() {
                        translator.runtime_call_void("calibre_gc_remove_root", &[old])?;
                        translator.runtime_call_void("calibre_gc_add_root", &[value.value])?;
                    }

                    Ok(CompiledValue::new(old, data_type))
                } else {
                    Err(format!("Unable to find variable: {key}").into())
                }
            }
            LirLValue::Ptr(ptr) => {
                let is_index_lvalue = matches!(&*ptr, LirNodeType::Index(_));
                let value = self.value.translate(translator, None)?;
                let ptr = ptr.translate(translator, None)?;

                if is_index_lvalue && !ptr.data_type.is_mut() {
                    let old_data_type = ptr.data_type.unwrap_all_muts().clone().unwrap_ffi();
                    let old = translator.convert_from_i64(ptr.value, &old_data_type);

                    return Ok(CompiledValue::new(old, old_data_type));
                }

                let target = ptr.data_type.unwrap_all_muts().clone();
                let value = translator.unwrap_ref_value(value, &target)?;
                let value_type = value.data_type.clone();

                let tag = value_type.type_tag(translator.registry.enums()) as i64;
                let tag = translator.builder.ins().iconst(translator.types.int(), tag);

                let runtime_name = "calibre_set_ref";

                let func_id = translator
                    .runtime_functions
                    .get(runtime_name)
                    .ok_or(format!("{} not found in runtime_functions", runtime_name))?;

                let func_ref = translator
                    .module
                    .declare_func_in_func(*func_id, translator.builder.func);

                let payload = translator.convert_to_i64(value)?;

                let call = translator
                    .builder
                    .ins()
                    .call(func_ref, &[ptr.value, tag, payload]);
                let result = translator.builder.inst_results(call)[0];

                let old_data_type = match &ptr.data_type {
                    MirDataType::Mut(inner) => (**inner).clone(),
                    other if other.is_dyn() => value_type,
                    other => other.clone(),
                }
                .unwrap_ffi();

                let old = translator.convert_from_i64(result, &old_data_type);

                Ok(CompiledValue::new(old, old_data_type))
            }
        }
    }
}
