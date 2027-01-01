use crate::{
    translation::{CraneliftTranslation, FunctionTranslator},
    values::CompiledValue,
};
use calibre_lir::{
    MirDataType, TemplateType,
    ast::{
        LirDeref, LirDiscriminant, LirIndex, LirLiteral, LirLoad, LirMember, LirNodeType, LirRef,
        LirRefLoad,
    },
    environment::LirType,
};
use calibre_mir::monomorphization::monomorphized_type_key;
use cranelift::codegen::ir::{InstBuilder, MachMemFlags};
use cranelift_module::Module;
use std::error::Error;
use ustr::Ustr;

impl CraneliftTranslation for LirMember {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        mut data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let base = self.base.translate(translator, None)?;
        let member = self.field.as_str();
        let mut index = 0;
        let mut member_found = true;

        if base.data_type.unwrap_all_muts().is_dyn() {
            let mut value = base.value;

            if matches!(base.data_type, MirDataType::Mut(_)) {
                value = translator.runtime_call("calibre_deref", &[value])?;
            }

            let name = LirLiteral::String(Ustr::from(member))
                .translate(translator, Some(MirDataType::Str))?;

            let result = translator.runtime_call("calibre_dyn_field", &[value, name.value])?;

            return Ok(CompiledValue::new(result, MirDataType::Dynamic));
        }

        let type_key = match base.data_type.unwrap_all_muts() {
            MirDataType::Struct { identifier } => Some(identifier.clone()),
            MirDataType::Template(template) => match template.as_ref() {
                TemplateType::Struct {
                    identifier,
                    generic_types,
                } => {
                    let args: Vec<MirDataType> =
                        generic_types.iter().map(MirDataType::from).collect();

                    if args.is_empty() {
                        Some(identifier.clone())
                    } else {
                        Some(
                            match monomorphized_type_key(
                                &MirDataType::Struct {
                                    identifier: identifier.clone(),
                                },
                                &args,
                            ) {
                                MirDataType::Struct { identifier } => identifier,
                                _ => identifier.clone(),
                            },
                        )
                    }
                }
                _ => None,
            },
            _ => None,
        };

        let is_enum = match base.data_type.unwrap_all_muts() {
            MirDataType::Struct { .. } | MirDataType::Template(_) => match type_key {
                Some(identifier) => {
                    if let Some(lir_type) = translator.registry.types.get(&identifier) {
                        match lir_type {
                            LirType::Enum(info) | LirType::ErrorSet(info) => {
                                data_type = info
                                    .member(member)
                                    .and_then(|m| m.data_type.clone())
                                    .map(|x| MirDataType::Mut(Box::new(x)))
                                    .or(data_type);

                                true
                            }
                            LirType::Struct(info) => {
                                let found = info
                                    .members
                                    .iter()
                                    .enumerate()
                                    .find(|(_, m)| m.name == member)
                                    .and_then(|(i, m)| {
                                        index = i;
                                        m.data_type.clone()
                                    });

                                if found.is_none() && !is_gen_type(&identifier) {
                                    member_found = false;
                                }

                                data_type =
                                    found.map(|x| MirDataType::Mut(Box::new(x))).or(data_type);

                                false
                            }
                        }
                    } else {
                        false
                    }
                }
                None => false,
            },
            MirDataType::Tuple(values) => {
                if let Ok(i) = member.parse::<usize>()
                    && let Some(ty) = values.get(i)
                {
                    index = i;
                    data_type = Some(MirDataType::Mut(Box::new(ty.clone())));
                } else {
                    member_found = false;
                }

                false
            }
            MirDataType::Ptr(inner) if member == "next" || member == "0" => {
                let pointer =
                    translator.unwrap_ref_value(base.clone(), &MirDataType::Ptr(inner.clone()))?;

                let result = translator.runtime_call("calibre_ptr_get", &[pointer.value])?;
                if inner.is_dyn() {
                    return Ok(CompiledValue::new(result, (**inner).clone()));
                }

                let result = translator.runtime_call("calibre_dyn_unbox", &[result])?;
                let result = translator.convert_from_i64(result, inner);

                return Ok(CompiledValue::new(result, (**inner).clone()));
            }
            MirDataType::Option(x) => {
                data_type = Some(MirDataType::Mut(x.clone()));

                false
            }
            MirDataType::Result { err, .. } if member == "Err" => {
                data_type = Some(MirDataType::Mut(err.clone()));

                false
            }
            MirDataType::Result { ok, .. } => {
                data_type = Some(MirDataType::Mut(ok.clone()));

                false
            }
            _ => false,
        };

        if matches!(&base.data_type.unwrap_all_muts(), MirDataType::Option(_) if member == "Some" || member == "None")
            || matches!(&base.data_type.unwrap_all_muts(), MirDataType::Result { .. } if member == "Ok" || member == "Err")
            || is_enum
        {
            let runtime_name = if matches!(base.data_type, MirDataType::Mut(_)) {
                "calibre_enum_ref_get"
            } else {
                "calibre_enum_get"
            };

            let result = translator.runtime_call(runtime_name, &[base.value])?;

            Ok(CompiledValue::new(result, member_ref_type(data_type)))
        } else if let MirDataType::Template(template) = base.data_type.unwrap_all_muts()
            && let TemplateType::Struct {
                identifier,
                generic_types,
            } = template.as_ref()
            && identifier.name() == "gen"
            && generic_types
                .first()
                .is_some_and(|x| matches!(x, TemplateType::Str))
            && (member == "gen_next" || member == "next")
        {
            match member {
                "gen_next" | "next" => {
                    let func_id = translator
                        .runtime_functions
                        .get("calibre_reader_next")
                        .ok_or(String::from(
                            "calibre_reader_next not found in runtime_functions",
                        ))?;

                    let func_ref = translator
                        .module
                        .declare_func_in_func(*func_id, translator.builder.func);

                    let base = if matches!(base.data_type, MirDataType::Mut(_)) {
                        translator.runtime_call("calibre_deref", &[base.value])?
                    } else {
                        base.value
                    };

                    let call = translator.builder.ins().call(func_ref, &[base]);
                    let result = translator.builder.inst_results(call)[0];

                    Ok(CompiledValue::new(
                        result,
                        MirDataType::Option(Box::new(MirDataType::Str)),
                    ))
                }
                _ => Ok(CompiledValue {
                    value: translator.builder.ins().iconst(translator.types.bool(), 0),
                    data_type: MirDataType::Bool,
                }),
            }
        } else {
            if !member_found {
                return Err(format!(
                    "unknown member {} on {}",
                    member,
                    base.data_type.unwrap_all_muts()
                )
                .into());
            }

            let runtime_name = if matches!(base.data_type, MirDataType::Mut(_)) {
                "calibre_aggregate_ref_get_field"
            } else {
                "calibre_aggregate_get_field"
            };

            let index = translator.int_const(index as i64);
            let result = translator.runtime_call(runtime_name, &[base.value, index])?;

            Ok(CompiledValue::new(result, member_ref_type(data_type)))
        }
    }
}

fn is_gen_type(identifier: &calibre_lir::TypeKey) -> bool {
    let name = identifier.name();
    name == "gen" || name.starts_with("gen_")
}

fn member_ref_type(data_type: Option<MirDataType>) -> MirDataType {
    match data_type {
        Some(t @ MirDataType::Mut(_)) => t,
        Some(t) => MirDataType::Mut(Box::new(t)),
        None => MirDataType::Mut(Box::new(MirDataType::Dynamic)),
    }
}

impl CraneliftTranslation for LirIndex {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        mut data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let base = self.base.translate(translator, None)?;
        let index = self.index.translate(translator, None)?;

        let is_slice = matches!(&index.data_type, MirDataType::Range);
        let is_ref = matches!(base.data_type, MirDataType::Mut(_));
        let base_type = base.data_type.unwrap_all_muts();

        let (base_type, option_base) = match base_type {
            MirDataType::Option(inner) => (inner.as_ref(), true),
            other => (other, false),
        };

        let result_type = match base_type {
            MirDataType::List(inner) if is_slice => Some(MirDataType::List(inner.clone())),
            MirDataType::List(inner) => Some((**inner).clone()),
            MirDataType::Array {
                element,
                dimensions,
            } if is_slice => Some(match data_type.as_ref() {
                Some(t) if matches!(t.unwrap_all_muts(), MirDataType::Array { .. }) => t.clone(),
                _ => MirDataType::Array {
                    element: element.clone(),
                    dimensions: dimensions.clone(),
                },
            }),
            MirDataType::Array {
                element,
                dimensions,
            } => Some(MirDataType::array_index_type(
                element,
                dimensions.get(1..).unwrap_or(&[]),
            )),
            MirDataType::Range if is_slice => Some(MirDataType::Range),
            MirDataType::Range => Some(MirDataType::Int),
            MirDataType::Str if is_slice => Some(MirDataType::Str),
            MirDataType::Str => Some(MirDataType::Char),
            _ => None,
        };

        data_type = match &result_type {
            Some(result_type)
                if self.panic
                    && matches!(base_type, MirDataType::List(_) | MirDataType::Array { .. })
                    && !is_slice =>
            {
                Some(MirDataType::Mut(Box::new(result_type.clone())))
            }
            Some(result_type) if !self.panic => {
                Some(MirDataType::Option(Box::new(result_type.clone())))
            }
            Some(result_type) => Some(result_type.clone()),
            None => data_type,
        };

        let runtime_name = match base_type {
            MirDataType::List(_) | MirDataType::Array { .. } if is_slice => {
                if self.panic {
                    "calibre_list_slice"
                } else {
                    "calibre_list_slice_option"
                }
            }
            MirDataType::List(_) | MirDataType::Array { .. } => {
                if self.panic {
                    "calibre_list_index"
                } else {
                    "calibre_list_index_option"
                }
            }
            MirDataType::Range if is_slice => {
                if self.panic {
                    "calibre_range_slice"
                } else {
                    "calibre_range_slice_option"
                }
            }
            MirDataType::Range => {
                if self.panic {
                    "calibre_range_index"
                } else {
                    "calibre_range_index_option"
                }
            }
            MirDataType::Str if is_slice => {
                if self.panic {
                    "calibre_string_slice"
                } else {
                    "calibre_string_slice_option"
                }
            }
            MirDataType::Str => {
                if self.panic {
                    "calibre_string_index"
                } else {
                    "calibre_string_index_option"
                }
            }
            x => unreachable!("slicing a {}", x),
        };

        let func_id = translator
            .runtime_functions
            .get(runtime_name)
            .ok_or(format!("{} not found in runtime_functions", runtime_name))?;

        let func_ref = translator
            .module
            .declare_func_in_func(*func_id, translator.builder.func);

        let index = translator.convert_to_i64(index)?;

        let mut base = if is_ref {
            translator.runtime_call("calibre_deref", &[base.value])?
        } else {
            base.value
        };

        if option_base {
            base = translator.runtime_call("calibre_enum_get", &[base])?;
            base = translator.runtime_call("calibre_deref", &[base])?;
        }

        let call = translator.builder.ins().call(func_ref, &[base, index]);

        let result = translator.builder.inst_results(call)[0];

        Ok(CompiledValue::new(
            result,
            data_type.unwrap_or(MirDataType::Mut(Box::new(MirDataType::Dynamic))),
        ))
    }
}

impl CraneliftTranslation for LirDiscriminant {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let value = self.value.translate(translator, None)?;

        let is_enum = if let MirDataType::Struct { identifier } = value.data_type.unwrap_all_muts()
            && let Some(lir_type) = translator.registry.types.get(identifier)
        {
            matches!(lir_type, LirType::Enum(_) | LirType::ErrorSet(_))
        } else {
            false
        };

        if matches!(
            value.data_type.unwrap_all_muts(),
            MirDataType::Option(_) | MirDataType::Result { .. }
        ) || is_enum
        {
            let runtime_name = "calibre_enum_discriminant";

            let func_id = translator
                .runtime_functions
                .get(runtime_name)
                .ok_or(format!("{} not found in runtime_functions", runtime_name))?;

            let func_ref = translator
                .module
                .declare_func_in_func(*func_id, translator.builder.func);

            let mut arg = value.value;
            if matches!(value.data_type, MirDataType::Mut(_)) {
                arg = translator.runtime_call("calibre_deref", &[arg])?;
            }

            let call = translator.builder.ins().call(func_ref, &[arg]);
            let result = translator.builder.inst_results(call)[0];

            Ok(CompiledValue::new(result, MirDataType::UInt))
        } else {
            let value = translator.builder.ins().iconst(translator.types.uint(), 0);
            Ok(CompiledValue::new(value, MirDataType::UInt))
        }
    }
}

impl CraneliftTranslation for LirRef {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let key = match &*self.value {
            LirNodeType::Load(LirLoad { value }) | LirNodeType::RefLoad(LirRefLoad { value }) => {
                Some(value.clone())
            }
            _ => None,
        };

        if let Some(key) = key
            && let Some(value) = translator.boxed_vars.get(&key).cloned()
        {
            return Ok(CompiledValue::new(
                value.value,
                MirDataType::Mut(Box::new(value.data_type.unwrap_all_muts().clone())),
            ));
        }

        let value = self.value.translate(
            translator,
            data_type.clone().map(|x| x.unwrap_all_muts().clone()),
        )?;

        if value.data_type.is_mut() {
            let inner = value.data_type.unwrap_all_muts().clone();

            return Ok(CompiledValue::new(
                value.value,
                MirDataType::Mut(Box::new(inner)),
            ));
        }

        let data_type = value.data_type.unwrap_all_muts().clone();
        let value = translator.box_value(&data_type, value)?;

        Ok(CompiledValue::new(
            value,
            MirDataType::Mut(Box::new(data_type)),
        ))
    }
}

impl CraneliftTranslation for LirRefLoad {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        _data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        // TODO Get a pointer
        if let Some(value) = translator.boxed_vars.get(&self.value).cloned() {
            return Ok(CompiledValue::new(
                value.value,
                MirDataType::Mut(Box::new(value.data_type.unwrap_all_muts().clone())),
            ));
        }

        if let Some((data_type, var, _)) = translator.variables.get(&self.value) {
            let value = translator.builder.use_var(*var);
            Ok(CompiledValue::new(value, data_type.clone()))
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
        } else {
            Err(format!("Unable to find variable for ref load: {}", self.value).into())
        }
    }
}

impl CraneliftTranslation for LirDeref {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        let ptr = self.value.translate(
            translator,
            data_type.clone().map(|x| x.unwrap_all_muts().clone()),
        )?;

        if matches!(&ptr.data_type, MirDataType::Mut(_)) {
            if let Some(expected) = data_type.clone().filter(|x| x.is_mut()) {
                let ptr_depth = ptr.data_type.mut_depth();
                let expected_depth = expected.mut_depth();
                let mut value = ptr.value;

                for _ in expected_depth..ptr_depth {
                    value = translator.runtime_call("calibre_deref_ref", &[value])?;
                }

                return Ok(CompiledValue::new(value, expected));
            }

            let runtime_name = "calibre_deref";

            let func_id = translator
                .runtime_functions
                .get(runtime_name)
                .ok_or(format!("{} not found in runtime_functions", runtime_name))?;

            let func_ref = translator
                .module
                .declare_func_in_func(*func_id, translator.builder.func);

            let call = translator.builder.ins().call(func_ref, &[ptr.value]);
            let result = translator.builder.inst_results(call)[0];

            let data_type = ptr.data_type.unwrap_all_muts().clone();

            let result = if data_type.is_dyn() {
                result
            } else {
                translator.runtime_call("calibre_dyn_unbox", &[result])?
            };

            let result = translator.convert_from_i64(result, &data_type);

            Ok(CompiledValue::new(result, data_type))
        } else {
            Ok(ptr)
        }
    }
}
