use crate::{
    translation::{CraneliftTranslation, FunctionTranslator},
    values::CompiledValue,
};
use calibre_lir::{
    MirDataType,
    ast::{
        LirDeref, LirDiscriminant, LirIndex, LirLiteral, LirLoad, LirMember, LirNodeType, LirRef,
        LirRefLoad,
    },
    environment::LirType,
};
use calibre_mir::monomorphization::monomorphized_type_key;
use calibre_parser::ast::RefMutability;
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

        if base.data_type.unwrap_all_refs().is_dyn() {
            let mut value = base.value;

            if matches!(base.data_type, MirDataType::Ref(_, _)) {
                value = translator.runtime_call("calibre_deref", &[value])?;
            }

            let name = LirLiteral::String(Ustr::from(member))
                .translate(translator, Some(MirDataType::Str))?;

            let result = translator.runtime_call("calibre_dyn_field", &[value, name.value])?;

            return Ok(CompiledValue::new(result, MirDataType::Dynamic));
        }

        let is_enum = match base.data_type.unwrap_all_refs() {
            MirDataType::Struct {
                identifier,
                generic_types,
            } => {
                let identifier = if generic_types.is_empty() {
                    identifier.clone()
                } else {
                    match monomorphized_type_key(
                        &MirDataType::Struct {
                            identifier: identifier.clone(),
                            generic_types: Vec::new(),
                        },
                        generic_types,
                    ) {
                        MirDataType::Struct { identifier, .. } => identifier,
                        _ => identifier.clone(),
                    }
                };

                if let Some(lir_type) = translator.registry.types.get(&identifier) {
                    match lir_type {
                        LirType::Enum(x) => {
                            data_type = x
                                .iter()
                                .find(|x| x.0 == member)
                                .and_then(|x| x.1.clone())
                                .map(|x| MirDataType::Ref(Box::new(x), RefMutability::MutRef))
                                .or(data_type);
                            true
                        }
                        LirType::Struct(x) => {
                            data_type = x
                                .iter()
                                .enumerate()
                                .find(|x| x.1.0 == member)
                                .map(|x| {
                                    index = x.0;
                                    MirDataType::Ref(Box::new(x.1.1.clone()), RefMutability::MutRef)
                                })
                                .or(data_type);
                            false
                        }
                    }
                } else {
                    false
                }
            }
            MirDataType::Tuple(values) => {
                if let Ok(i) = member.parse::<usize>()
                    && let Some(ty) = values.get(i)
                {
                    index = i;
                    data_type = Some(MirDataType::Ref(
                        Box::new(ty.clone()),
                        RefMutability::MutRef,
                    ));
                }

                false
            }
            MirDataType::Option(x) => {
                data_type = if x.is_dyn() {
                    data_type
                } else {
                    Some(MirDataType::Ref(x.clone(), RefMutability::MutRef))
                };

                false
            }
            MirDataType::Result { err, .. } if member == "Err" => {
                data_type = if err.is_dyn() {
                    data_type
                } else {
                    Some(MirDataType::Ref(err.clone(), RefMutability::MutRef))
                };

                false
            }
            MirDataType::Result { ok, .. } => {
                data_type = if ok.is_dyn() {
                    data_type
                } else {
                    Some(MirDataType::Ref(ok.clone(), RefMutability::MutRef))
                };

                false
            }
            _ => false,
        };

        if matches!(&base.data_type.unwrap_all_refs(), MirDataType::Option(_) if member == "Some" || member == "None")
            || matches!(&base.data_type.unwrap_all_refs(), MirDataType::Result { .. } if member == "Ok" || member == "Err")
            || is_enum
        {
            let runtime_name = if matches!(base.data_type, MirDataType::Ref(_, _)) {
                "calibre_enum_ref_get"
            } else {
                "calibre_enum_get"
            };

            let result = translator.runtime_call(runtime_name, &[base.value])?;

            Ok(CompiledValue::new(
                result,
                data_type.unwrap_or(MirDataType::Ref(
                    Box::new(MirDataType::Dynamic),
                    RefMutability::MutRef,
                )),
            ))
        } else if let MirDataType::Struct {
            identifier,
            generic_types,
        } = base.data_type.unwrap_all_refs()
            && identifier.name() == "gen"
            && generic_types
                .first()
                .is_some_and(|x| x == &MirDataType::Str)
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

                    let call = translator.builder.ins().call(func_ref, &[base.value]);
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
            let runtime_name = if matches!(base.data_type, MirDataType::Ref(_, _)) {
                "calibre_aggregate_ref_get_field"
            } else {
                "calibre_aggregate_get_field"
            };

            let index = translator.int_const(index as i64);
            let result = translator.runtime_call(runtime_name, &[base.value, index])?;

            Ok(CompiledValue::new(
                result,
                data_type.unwrap_or(MirDataType::Ref(
                    Box::new(MirDataType::Dynamic),
                    RefMutability::MutRef,
                )),
            ))
        }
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
        let is_ref = matches!(base.data_type, MirDataType::Ref(_, _));
        let base_type = base.data_type.unwrap_all_refs();

        let result_type = match base_type {
            MirDataType::List(inner) if is_slice => Some(MirDataType::List(inner.clone())),
            MirDataType::List(inner) => Some((**inner).clone()),
            MirDataType::Range if is_slice => Some(MirDataType::Range),
            MirDataType::Range => Some(MirDataType::Int),
            MirDataType::Str if is_slice => Some(MirDataType::Str),
            MirDataType::Str => Some(MirDataType::Char),
            _ => None,
        };

        data_type = match &result_type {
            Some(result_type)
                if self.panic && matches!(base_type, MirDataType::List(_)) && !is_slice =>
            {
                Some(MirDataType::Ref(
                    Box::new(result_type.clone()),
                    RefMutability::MutRef,
                ))
            }
            Some(result_type) if !self.panic => {
                Some(MirDataType::Option(Box::new(result_type.clone())))
            }
            Some(result_type) => Some(result_type.clone()),
            None => data_type,
        };

        let runtime_name = match base_type {
            MirDataType::List(_) if is_slice => {
                if self.panic {
                    "calibre_list_slice"
                } else {
                    "calibre_list_slice_option"
                }
            }
            MirDataType::List(_) => {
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
            x => unimplemented!("slicing a {}", x),
        };

        let func_id = translator
            .runtime_functions
            .get(runtime_name)
            .ok_or(format!("{} not found in runtime_functions", runtime_name))?;

        let func_ref = translator
            .module
            .declare_func_in_func(*func_id, translator.builder.func);

        let index = translator.convert_to_i64(index)?;

        let base = if is_ref {
            translator.runtime_call("calibre_deref", &[base.value])?
        } else {
            base.value
        };

        let call = translator.builder.ins().call(func_ref, &[base, index]);

        let result = translator.builder.inst_results(call)[0];

        Ok(CompiledValue::new(
            result,
            data_type.unwrap_or(MirDataType::Ref(
                Box::new(MirDataType::Dynamic),
                RefMutability::MutRef,
            )),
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

        let is_enum = if let MirDataType::Struct { identifier, .. } =
            value.data_type.unwrap_all_refs()
            && let Some(lir_type) = translator.registry.types.get(identifier)
        {
            matches!(lir_type, LirType::Enum(_))
        } else {
            false
        };

        if matches!(
            value.data_type.unwrap_all_refs(),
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
            if matches!(value.data_type, MirDataType::Ref(_, _)) {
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
            let mutability = match &data_type {
                Some(MirDataType::Ref(_, m)) => *m,
                _ => RefMutability::MutRef,
            };

            return Ok(CompiledValue::new(
                value.value,
                MirDataType::Ref(
                    Box::new(value.data_type.unwrap_all_refs().clone()),
                    mutability,
                ),
            ));
        }

        let value = self.value.translate(
            translator,
            data_type.clone().map(|x| x.unwrap_all_refs().clone()),
        )?;

        if value.data_type.is_ref() {
            let mutability = match &data_type {
                Some(MirDataType::Ref(_, m)) => *m,
                _ => RefMutability::MutRef,
            };

            let inner = value.data_type.unwrap_all_refs().clone();

            return Ok(CompiledValue::new(
                value.value,
                MirDataType::Ref(Box::new(inner), mutability),
            ));
        }

        let mutability = match &data_type {
            Some(MirDataType::Ref(_, m)) => *m,
            _ => RefMutability::MutRef,
        };

        let data_type = value.data_type.unwrap_all_refs().clone();
        let value = translator.box_value(&data_type, value)?;

        Ok(CompiledValue::new(
            value,
            MirDataType::Ref(Box::new(data_type), mutability),
        ))
    }
}

impl CraneliftTranslation for LirRefLoad {
    fn translate<'a, M: Module>(
        self,
        translator: &mut FunctionTranslator<'a, M>,
        data_type: Option<MirDataType>,
    ) -> Result<CompiledValue, Box<dyn Error>> {
        // TODO Get a pointer
        if let Some(value) = translator.boxed_vars.get(&self.value).cloned() {
            let mutability = match &data_type {
                Some(MirDataType::Ref(_, m)) => *m,
                _ => RefMutability::MutRef,
            };

            return Ok(CompiledValue::new(
                value.value,
                MirDataType::Ref(
                    Box::new(value.data_type.unwrap_all_refs().clone()),
                    mutability,
                ),
            ));
        }

        if let Some((data_type, var, _)) = translator.variables.get(&self.value) {
            let value = translator.builder.use_var(*var);
            Ok(CompiledValue::new(value, data_type.clone()))
        } else if let Some((data_type, data_id)) = translator.globals.get(&self.value) {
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
            data_type.clone().map(|x| x.unwrap_all_refs().clone()),
        )?;

        if matches!(&ptr.data_type, MirDataType::Ref(_, _)) {
            if data_type
                .as_ref()
                .is_some_and(|x| matches!(x, MirDataType::Ref(_, _)))
            {
                return Ok(CompiledValue::new(
                    ptr.value,
                    data_type.unwrap_or(ptr.data_type),
                ));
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

            let data_type = ptr.data_type.unwrap_all_refs().clone();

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
