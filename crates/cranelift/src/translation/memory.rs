use crate::{
    translation::{CraneliftTranslation, FunctionTranslator},
    values::CompiledValue,
};
use calibre_lir::{Key, ast::LirClone};
use calibre_lir::{
    MirDataType, VariableKey,
    ast::{LirDrop, LirLoad, LirMove, LirSpawn},
};
use cranelift::codegen::ir::{InstBuilder, MachMemFlags};
use cranelift_module::Module;
use std::error::Error;

impl CraneliftTranslation for LirLoad {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        // TODO Find a way to handle this more gracefully
        if let Some(Key::VariableKey(_)) = translator.registry.natives.get(self.value.name()) {
            let name_str = self.value.name().as_str();

            match name_str {
                "none" => {
                    let func_id = translator
                        .runtime_functions
                        .get("calibre_option_none")
                        .ok_or("calibre_option_none not found in runtime functions")?;

                    let func_ref = translator
                        .module
                        .declare_func_in_func(*func_id, translator.builder.func);

                    let call = translator.builder.ins().call(func_ref, &[]);
                    let result = translator.builder.inst_results(call)[0];

                    Ok(CompiledValue::new(
                        result,
                        MirDataType::Option(Box::new(MirDataType::Dynamic)),
                    ))
                }
                "true" => {
                    let value = translator.builder.ins().iconst(translator.types.bool(), 1);

                    Ok(CompiledValue::new(value, MirDataType::Bool))
                }
                "false" => {
                    let value = translator.builder.ins().iconst(translator.types.bool(), 0);

                    Ok(CompiledValue::new(value, MirDataType::Bool))
                }
                "INT_MIN" => {
                    let value = translator
                        .builder
                        .ins()
                        .iconst(translator.types.int(), isize::MIN as i64);

                    Ok(CompiledValue::new(value, MirDataType::Int))
                }
                "INT_MAX" => {
                    let value = translator
                        .builder
                        .ins()
                        .iconst(translator.types.int(), isize::MAX as i64);

                    Ok(CompiledValue::new(value, MirDataType::Int))
                }
                _ => {
                    unreachable!()
                }
            }
        } else if let Some(value) = translator.boxed_vars.get(&self.value).cloned() {
            translator.translate_boxed_var(value)
        } else if let Some((ty, var, _)) = translator.variables.get(&self.value).cloned() {
            let value = translator.builder.use_var(var);

            Ok(CompiledValue::new(value, ty))
        } else if let Some((data_type, data_id)) = translator.globals.get(&self.value) {
            if let Some(index) = translator.task_local_index(&self.value) {
                let index_value = translator.int_const(index);
                let value = translator.runtime_call("calibre_task_local_get", &[index_value])?;
                let value = translator.convert_from_i64(value, data_type);

                return Ok(CompiledValue::new(value, data_type.clone()));
            }

            let global_handle = translator
                .module
                .declare_data_in_func(*data_id, translator.builder.func);

            let addr = translator
                .builder
                .ins()
                .symbol_value(translator.types.ptr(), global_handle);

            let cl_type = translator.types.to_cranelift_type(data_type);

            let value = translator
                .builder
                .ins()
                .load(cl_type, MachMemFlags::new(), addr, 0);

            Ok(CompiledValue::new(value, data_type.clone()))
        } else if translator.functions.contains_key(&self.value) {
            let func_id = translator
                .function_ids
                .get(&self.value)
                .copied()
                .ok_or(format!("no uniform entry for function {}", self.value))?;

            let func_ref = translator
                .module
                .declare_func_in_func(func_id, translator.builder.func);

            let func_ptr = translator
                .builder
                .ins()
                .func_addr(translator.types.ptr(), func_ref);

            let field_count = translator.int_const(1);
            let closure =
                translator.runtime_call("calibre_fn_closure_new", &[field_count, func_ptr])?;

            Ok(CompiledValue::new(closure, MirDataType::Dynamic))
        } else {
            Err(format!("Unable to find variable: {}", self.value).into())
        }
    }
}

impl CraneliftTranslation for LirMove {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        // TODO Dropping
        if let Some(value) = translator.boxed_vars.get(&self.value).cloned() {
            translator.translate_boxed_var(value)
        } else if let Some((data_type, var, _)) = translator.variables.get(&self.value) {
            let value = translator.builder.use_var(*var);
            Ok(CompiledValue::new(value, data_type.clone()))
        } else {
            Err(format!("Unable to find variable for move: {}", self.value).into())
        }
    }
}

impl CraneliftTranslation for LirClone {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let value = self.value.translate(translator, data_type)?;
        let data_type = value.data_type.clone();

        let func_id = translator
            .runtime_functions
            .get("calibre_deep_clone")
            .ok_or(String::from(
                "calibre_deep_clone not found in runtime_functions",
            ))?;

        let func_ref = translator
            .module
            .declare_func_in_func(*func_id, translator.builder.func);

        let tag = data_type.type_tag(translator.registry.enums()) as i64;
        let tag = translator.builder.ins().iconst(translator.types.int(), tag);

        let value = translator.convert_to_i64(value)?;

        let call = translator.builder.ins().call(func_ref, &[tag, value]);

        Ok(CompiledValue::new(
            translator.builder.inst_results(call)[0],
            data_type.unwrap_all_muts().clone(),
        ))
    }
}

impl CraneliftTranslation for LirSpawn {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let closure = self.value.translate(translator, None)?;
        let closure = translator.convert_to_i64(closure)?;

        let init = if translator.registry.task_locals.is_empty() {
            translator.int_const(0)
        } else {
            let init_key = VariableKey::from("calibre_init_task_locals");

            match translator.function_ids.get(&init_key).copied() {
                Some(entry_id) => {
                    let func_ref = translator
                        .module
                        .declare_func_in_func(entry_id, translator.builder.func);

                    translator
                        .builder
                        .ins()
                        .func_addr(translator.types.ptr(), func_ref)
                }
                None => translator.int_const(0),
            }
        };

        let waitgroup = translator.runtime_call("calibre_spawn_task", &[closure, init])?;

        Ok(CompiledValue::new(waitgroup, MirDataType::Host))
    }
}

impl CraneliftTranslation for LirDrop {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        // TODO Dropping
        let value = translator.builder.ins().iconst(translator.types.int(), 0);
        Ok(CompiledValue::new(value, MirDataType::Null))
    }
}
