use crate::{
    VM,
    error::RuntimeError,
    value::{BIG_PRECISION, GcVec, RuntimeValue, ValueSlot, json_tag_name, sql_tag_name},
};
use astro_float::BigFloat;
use calibre_bytecode::{VMMemberInfo, VMTypeInfo, VMTypeKind};
use calibre_lir::MirDataType;

impl RuntimeValue {
    pub fn convert(
        mut self,
        env: &mut VM,
        data_type: &MirDataType,
    ) -> Result<RuntimeValue, RuntimeError> {
        if matches!(data_type, MirDataType::Dynamic) {
            return Ok(self);
        }

        if matches!(data_type, MirDataType::Str) {
            return Ok(RuntimeValue::Str(self.display(env)));
        }

        self = env.resolve_value(self)?;

        if let MirDataType::Struct { .. } = data_type.unwrap_all_muts()
            && let Ok(value) = self.clone().convert_user_type(env, data_type)
        {
            return Ok(value);
        }

        if let MirDataType::Array {
            element,
            dimensions,
        } = data_type
            && matches!(self, RuntimeValue::List(_))
        {
            return self.list_to_array(env, element, dimensions, data_type);
        }

        match (self, data_type) {
            (RuntimeValue::Big(x), MirDataType::Int) => {
                Ok(RuntimeValue::Int((x.int().to_string()).parse::<isize>()?))
            }
            (RuntimeValue::Big(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(!x.is_zero())),
            (RuntimeValue::Big(x), MirDataType::UInt) => {
                Ok(RuntimeValue::UInt((x.int().to_string()).parse::<usize>()?))
            }
            (RuntimeValue::Big(x), MirDataType::Byte) => {
                Ok(RuntimeValue::Byte((x.int().to_string()).parse::<u8>()?))
            }
            (RuntimeValue::Big(x), MirDataType::Float) => {
                Ok(RuntimeValue::Float((x.to_string()).parse::<f64>()?))
            }
            (RuntimeValue::Big(x), MirDataType::Char) => Ok(RuntimeValue::Char(
                (x.int().to_string()).parse::<u8>()? as char,
            )),
            (RuntimeValue::Big(x), MirDataType::Str) => Ok(RuntimeValue::Str(x.to_string())),

            (RuntimeValue::UInt(x), MirDataType::Int) => Ok(RuntimeValue::Int(x as isize)),
            (RuntimeValue::UInt(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0)),
            (RuntimeValue::UInt(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x)),
            (RuntimeValue::UInt(x), MirDataType::Byte) => Ok(RuntimeValue::Byte(x as u8)),
            (RuntimeValue::UInt(x), MirDataType::Float) => Ok(RuntimeValue::Float(x as f64)),
            (RuntimeValue::UInt(x), MirDataType::Char) => Ok(RuntimeValue::Char((x as u8) as char)),
            (RuntimeValue::UInt(x), MirDataType::Str) => Ok(RuntimeValue::Str(x.to_string())),
            (RuntimeValue::UInt(x), MirDataType::Big) => Ok(RuntimeValue::Big(BigFloat::from_u64(
                x as u64,
                BIG_PRECISION,
            ))),
            (RuntimeValue::Int(x), MirDataType::Int) => Ok(RuntimeValue::Int(x)),
            (RuntimeValue::Int(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0)),
            (RuntimeValue::Int(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x.cast_unsigned())),
            (RuntimeValue::Int(x), MirDataType::Byte) => {
                Ok(RuntimeValue::Byte(x.cast_unsigned() as u8))
            }
            (RuntimeValue::Int(x), MirDataType::Float) => Ok(RuntimeValue::Float(x as f64)),
            (RuntimeValue::Int(x), MirDataType::Char) => {
                Ok(RuntimeValue::Char((x.cast_unsigned() as u8) as char))
            }
            (RuntimeValue::Int(x), MirDataType::Str) => Ok(RuntimeValue::Str(x.to_string())),
            (RuntimeValue::Int(x), MirDataType::Big) => Ok(RuntimeValue::Big(BigFloat::from_i64(
                x as i64,
                BIG_PRECISION,
            ))),
            (RuntimeValue::Float(x), MirDataType::Float) => Ok(RuntimeValue::Float(x)),
            (RuntimeValue::Float(x), MirDataType::Int) => Ok(RuntimeValue::Int(x as isize)),
            (RuntimeValue::Float(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0.0)),
            (RuntimeValue::Float(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x as usize)),
            (RuntimeValue::Float(x), MirDataType::Byte) => Ok(RuntimeValue::Byte(x as u8)),
            (RuntimeValue::Float(x), MirDataType::Char) => {
                Ok(RuntimeValue::Char((x as u8) as char))
            }
            (RuntimeValue::Float(x), MirDataType::Str) => Ok(RuntimeValue::Str(x.to_string())),
            (RuntimeValue::Float(x), MirDataType::Big) => {
                Ok(RuntimeValue::Big(BigFloat::from_f64(x, BIG_PRECISION)))
            }
            (RuntimeValue::Range(from, to), MirDataType::Range) => {
                Ok(RuntimeValue::Range(from, to))
            }
            (RuntimeValue::Range(_, x), MirDataType::Int) => Ok(RuntimeValue::Int(x)),
            (RuntimeValue::Range(_, x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0)),
            (RuntimeValue::Range(_, x), MirDataType::UInt) => {
                Ok(RuntimeValue::UInt(x.cast_unsigned()))
            }
            (RuntimeValue::Range(_, x), MirDataType::Byte) => {
                Ok(RuntimeValue::Byte(x.cast_unsigned() as u8))
            }
            (RuntimeValue::Range(_, x), MirDataType::Float) => Ok(RuntimeValue::Float(x as f64)),
            (RuntimeValue::Bool(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x)),
            (RuntimeValue::Bool(x), MirDataType::Int) => {
                Ok(RuntimeValue::Int(if x { 1 } else { 0 }))
            }
            (RuntimeValue::Bool(x), MirDataType::UInt) => {
                Ok(RuntimeValue::UInt(if x { 1 } else { 0 }))
            }
            (RuntimeValue::Bool(x), MirDataType::Byte) => {
                Ok(RuntimeValue::Byte(if x { 1 } else { 0 }))
            }
            (RuntimeValue::Bool(x), MirDataType::Big) => Ok(RuntimeValue::Big(BigFloat::from_u8(
                if x { 1 } else { 0 },
                BIG_PRECISION,
            ))),
            (RuntimeValue::Bool(x), MirDataType::Float) => {
                Ok(RuntimeValue::Float(if x { 1.0 } else { 0.0 }))
            }
            (RuntimeValue::Bool(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(String::from(if x {
                    "true"
                } else {
                    "false"
                })))
            }
            (RuntimeValue::Char(x), MirDataType::Char) => Ok(RuntimeValue::Char(x)),
            (RuntimeValue::Char(x), MirDataType::Bool) => Ok(RuntimeValue::Bool((x as u16) > 0)),
            (RuntimeValue::Char(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x as usize)),
            (RuntimeValue::Char(x), MirDataType::Byte) => Ok(RuntimeValue::Byte(x as u8)),
            (RuntimeValue::Char(x), MirDataType::Int) => Ok(RuntimeValue::Int(x as isize)),
            (RuntimeValue::Char(x), MirDataType::Float) => {
                Ok(RuntimeValue::Float((x as u8) as f64))
            }
            (RuntimeValue::Char(x), MirDataType::Big) => Ok(RuntimeValue::Big(BigFloat::from_u16(
                x as u16,
                BIG_PRECISION,
            ))),
            (RuntimeValue::Char(x), MirDataType::Str) => Ok(RuntimeValue::Str(x.to_string())),
            (RuntimeValue::Str(x), MirDataType::Str) => Ok(RuntimeValue::Str(x)),
            (RuntimeValue::Str(x), MirDataType::Float) => {
                Ok(RuntimeValue::Float(x.trim().parse()?))
            }
            (RuntimeValue::Str(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x.trim().parse()?)),
            (RuntimeValue::Str(x), MirDataType::Byte) => Ok(RuntimeValue::Byte(x.trim().parse()?)),
            (RuntimeValue::Str(x), MirDataType::Int) => Ok(RuntimeValue::Int(x.trim().parse()?)),
            (RuntimeValue::Byte(x), MirDataType::Byte) => Ok(RuntimeValue::Byte(x)),
            (RuntimeValue::Byte(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0)),
            (RuntimeValue::Byte(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x as usize)),
            (RuntimeValue::Byte(x), MirDataType::Int) => Ok(RuntimeValue::Int(x as isize)),
            (RuntimeValue::Byte(x), MirDataType::Float) => Ok(RuntimeValue::Float(x as f64)),
            (RuntimeValue::Byte(x), MirDataType::Char) => Ok(RuntimeValue::Char(x as char)),
            (RuntimeValue::Byte(x), MirDataType::Big) => {
                Ok(RuntimeValue::Big(BigFloat::from_u8(x, BIG_PRECISION)))
            }
            (RuntimeValue::Byte(x), MirDataType::Str) => Ok(RuntimeValue::Str(x.to_string())),
            (RuntimeValue::Str(x), MirDataType::Char) => {
                let ch = x.chars().next().ok_or_else(|| {
                    RuntimeError::CantConvert(Box::new(RuntimeValue::Str(x)), MirDataType::Char)
                })?;

                Ok(RuntimeValue::Char(ch))
            }
            (RuntimeValue::Str(x), MirDataType::List(t)) => match t.as_ref() {
                MirDataType::Byte => Ok(RuntimeValue::List(GcVec::new(
                    x.bytes()
                        .map(RuntimeValue::Byte)
                        .collect::<Vec<RuntimeValue>>(),
                ))),
                MirDataType::Int => Ok(RuntimeValue::List(GcVec::new(
                    x.chars()
                        .map(|c| RuntimeValue::Int(c as isize))
                        .collect::<Vec<RuntimeValue>>(),
                ))),
                MirDataType::UInt => Ok(RuntimeValue::List(GcVec::new(
                    x.chars()
                        .map(|c| RuntimeValue::UInt(c as usize))
                        .collect::<Vec<RuntimeValue>>(),
                ))),
                MirDataType::Char => Ok(RuntimeValue::List(GcVec::new(
                    x.chars()
                        .map(RuntimeValue::Char)
                        .collect::<Vec<RuntimeValue>>(),
                ))),
                MirDataType::Str => Ok(RuntimeValue::List(GcVec::new(
                    x.chars()
                        .map(|x| RuntimeValue::Str(x.to_string()))
                        .collect::<Vec<RuntimeValue>>(),
                ))),
                _ => {
                    let x = RuntimeValue::Str(x).convert(env, t)?;
                    Ok(RuntimeValue::List(GcVec::new(vec![x])))
                }
            },
            (RuntimeValue::Ptr(id), MirDataType::Ptr(_)) => Ok(RuntimeValue::Ptr(id)),
            (RuntimeValue::Ptr(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0)),
            (RuntimeValue::Null, MirDataType::Ptr(_)) => Ok(RuntimeValue::Ptr(0)),
            (value, MirDataType::Ptr(inner)) => {
                let converted = if **inner == MirDataType::Null
                    || matches!(value, RuntimeValue::List(_) | RuntimeValue::Str(_))
                {
                    value
                } else {
                    value.convert(env, inner)?
                };

                let id = env.get_ref_id();
                env.ptr_heap.insert(id, converted);
                Ok(RuntimeValue::Ptr(id))
            }
            (RuntimeValue::Null, MirDataType::Null) => Ok(RuntimeValue::Null),
            (RuntimeValue::Aggregate(Some(x), z), MirDataType::Struct { identifier: y, .. })
                if x == *y =>
            {
                Ok(RuntimeValue::Aggregate(Some(x), z))
            }
            (RuntimeValue::Enum(x, z, w), MirDataType::Struct { identifier: y, .. }) if x == *y => {
                Ok(RuntimeValue::Enum(x, z, w))
            }
            (RuntimeValue::Aggregate(None, x), MirDataType::Tuple(_)) => {
                Ok(RuntimeValue::Aggregate(None, x))
            }
            (RuntimeValue::List(data), MirDataType::List(t)) => {
                let mut lst = Vec::new();

                for d in data.iter() {
                    lst.push(RuntimeValue::from(d.clone()).convert(env, t)?);
                }

                Ok(RuntimeValue::List(GcVec::new(lst)))
            }
            (x, MirDataType::List(t)) => {
                let x = x.convert(env, t)?;
                Ok(RuntimeValue::List(GcVec::new(vec![x])))
            }
            (RuntimeValue::Option(x), MirDataType::Option(t)) => {
                if let Some(x) = x {
                    let x = x.get().clone().convert(env, t)?;
                    Ok(RuntimeValue::Option(Some(ValueSlot::new(x))))
                } else {
                    Ok(RuntimeValue::Option(None))
                }
            }
            (x, MirDataType::Option(t)) => {
                let x = x.convert(env, t)?;
                Ok(RuntimeValue::Option(Some(ValueSlot::new(x))))
            }
            (RuntimeValue::Result(x), MirDataType::Result { ok, err }) => match x {
                Ok(x) => {
                    let x = x.get().clone().convert(env, ok)?;
                    Ok(RuntimeValue::Result(Ok(ValueSlot::new(x))))
                }
                Err(x) => {
                    let x = x.get().clone().convert(env, err)?;
                    Ok(RuntimeValue::Result(Err(ValueSlot::new(x))))
                }
            },
            (x, MirDataType::Result { ok, err: _ }) => {
                let x = x.convert(env, ok)?;
                Ok(RuntimeValue::Result(Ok(ValueSlot::new(x))))
            }
            (RuntimeValue::Ptr(id), t) => {
                if let Some(value) = env.ptr_heap.get(&id).cloned() {
                    return value.convert(env, t);
                }
                Err(RuntimeError::CantConvert(
                    Box::new(RuntimeValue::Ptr(id)),
                    t.clone(),
                ))
            }
            (x, MirDataType::Str) => Ok(RuntimeValue::Str(x.display(env))),
            (x, t) => Err(RuntimeError::CantConvert(Box::new(x), t.clone())),
        }
    }

    fn convert_user_type(
        self,
        env: &mut VM,
        data_type: &MirDataType,
    ) -> Result<RuntimeValue, RuntimeError> {
        let MirDataType::Struct { identifier, .. } = data_type.unwrap_all_muts() else {
            return Err(RuntimeError::CantConvert(Box::new(self), data_type.clone()));
        };

        let error_source = self.clone();
        let cant_convert = || {
            RuntimeError::CantConvert(
                Box::new(error_source.clone()),
                MirDataType::Struct {
                    identifier: identifier.clone(),
                    generic_types: Vec::new(),
                },
            )
        };

        let Some(info) = env.registry.registered_type(identifier) else {
            return Err(cant_convert());
        };

        match info.kind {
            VMTypeKind::Struct => self.struct_convert_user(env, &info, &cant_convert),
            VMTypeKind::Enum | VMTypeKind::ErrorSet => {
                self.enum_convert_user(env, &info, &cant_convert)
            }
            _ => Err(cant_convert()),
        }
    }

    fn struct_convert_user(
        self,
        env: &mut VM,
        info: &VMTypeInfo,
        cant_convert: &dyn Fn() -> RuntimeError,
    ) -> Result<RuntimeValue, RuntimeError> {
        let RuntimeValue::Aggregate(source_key, map) = self else {
            return Err(cant_convert());
        };

        if source_key.as_ref().is_some_and(|key| *key == info.type_key) {
            return Err(cant_convert());
        }

        let source_info = source_key
            .as_ref()
            .and_then(|key| env.registry.registered_type(key));

        let find_field = |names: &[String]| -> Option<ValueSlot> {
            for name in names {
                if let Some(slot) = map.get(name.as_str()) {
                    return Some(slot.clone());
                }
            }

            source_info.as_ref().and_then(|info| {
                info.members.iter().find_map(|member| {
                    let member_names = member_lookup_names(member);
                    names
                        .iter()
                        .any(|name| member_names.contains(name))
                        .then(|| map.get(member.name.as_str()).cloned())
                        .flatten()
                })
            })
        };

        let mut fields = Vec::with_capacity(info.members.len());

        for member in &info.members {
            let names = member_lookup_names(member);

            let value = match find_field(&names) {
                Some(slot) => {
                    let field = RuntimeValue::from(slot);
                    match &member.data_type {
                        Some(data_type) => field.convert(env, data_type)?,
                        None => field,
                    }
                }
                None => RuntimeValue::init(env, &env.member_type_info(member))
                    .unwrap_or(RuntimeValue::Null),
            };

            fields.push((member.name.as_str(), value));
        }

        Ok(RuntimeValue::aggregate(Some(info.type_key.clone()), fields))
    }

    fn enum_convert_user(
        self,
        env: &mut VM,
        info: &VMTypeInfo,
        cant_convert: &dyn Fn() -> RuntimeError,
    ) -> Result<RuntimeValue, RuntimeError> {
        let source_info = source_type_info(env, self.clone());

        let (source_names, payload) = match self {
            RuntimeValue::Enum(source_key, index, payload) => {
                if source_key == info.type_key {
                    return Err(cant_convert());
                }

                let names = env
                    .registry
                    .registered_type(&source_key)
                    .and_then(|info| info.members.get(index).map(member_lookup_names))
                    .unwrap_or_default();

                (names, payload)
            }
            RuntimeValue::Aggregate(_, map) if map.len() == 1 => {
                let (name, slot) = map.0.first().expect("len checked");
                let mut names = vec![name.to_string()];

                if let Some(source_info) = &source_info
                    && let Some(member) = source_info
                        .members
                        .iter()
                        .find(|member| member.name == name.as_str())
                {
                    for alias in [json_tag_name(member), sql_tag_name(member)]
                        .into_iter()
                        .flatten()
                    {
                        if alias != "skip" {
                            names.push(alias);
                        }
                    }
                }

                (names, Some(slot.clone()))
            }
            _ => return Err(cant_convert()),
        };

        let Some(target_index) = info.members.iter().position(|member| {
            let names = member_lookup_names(member);
            names.iter().any(|name| source_names.contains(name))
        }) else {
            return Err(cant_convert());
        };

        let member = &info.members[target_index];

        let payload = match payload {
            Some(slot) if member_has_payload(member) => {
                let value = RuntimeValue::from(slot);
                match &member.data_type {
                    Some(data_type) => Some(value.convert(env, data_type)?),
                    None => Some(value),
                }
            }
            _ => None,
        };

        Ok(RuntimeValue::enum_value(
            info.type_key.clone(),
            target_index,
            payload,
        ))
    }

    fn list_to_array(
        self,
        env: &mut VM,
        element: &MirDataType,
        dimensions: &[MirDataType],
        data_type: &MirDataType,
    ) -> Result<RuntimeValue, RuntimeError> {
        let RuntimeValue::List(items) = self else {
            unreachable!("list_to_array called with non-list value")
        };

        let Some((dimension, rest)) = dimensions.split_first() else {
            let mut out = Vec::with_capacity(items.len());

            for item in items.iter() {
                out.push(item.get().clone().convert(env, element)?);
            }

            return Ok(RuntimeValue::List(GcVec::new(out)));
        };

        let inner = if rest.is_empty() {
            element.clone()
        } else {
            MirDataType::Array {
                element: Box::new(element.clone()),
                dimensions: rest.to_vec(),
            }
        };

        let mut out = Vec::with_capacity(items.len());

        if let Some(len) = dimension.get_int() {
            if items.len() < len {
                return Err(RuntimeError::CantConvert(
                    Box::new(RuntimeValue::List(items)),
                    data_type.clone(),
                ));
            }

            for slot in items.iter().take(len) {
                out.push(slot.get().clone().convert(env, &inner)?);
            }
        } else {
            for slot in items.iter() {
                out.push(slot.get().clone().convert(env, &inner)?);
            }
        }

        Ok(RuntimeValue::List(GcVec::new(out)))
    }
}

fn member_lookup_names(member: &VMMemberInfo) -> Vec<String> {
    let mut names = vec![member.name.clone()];

    for alias in [json_tag_name(member), sql_tag_name(member)]
        .into_iter()
        .flatten()
    {
        if alias != "skip" && alias != member.name {
            names.push(alias);
        }
    }

    names
}

fn member_has_payload(member: &VMMemberInfo) -> bool {
    member.data_type.is_some() || (!member.type_name.is_empty() && member.type_name != "null")
}

fn source_type_info(env: &VM, value: RuntimeValue) -> Option<VMTypeInfo> {
    if let RuntimeValue::Aggregate(Some(key), _) = value {
        return env.registry.registered_type(&key);
    }

    None
}
