use crate::{
    VM,
    error::RuntimeError,
    value::{BIG_PRECISION, GcVec, RuntimeValue, ValueSlot, json::target_type_info},
};
use astro_float::BigFloat;
use calibre_lir::MirDataType;
use ustr::Ustr;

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
            return Ok(RuntimeValue::Str(Ustr::from(&self.display(env))));
        }

        self = env.resolve_value(self)?;

        // TODO Remove
        if matches!(data_type, MirDataType::Struct { .. })
            && let Ok(json) = self.to_json(env)
            && let Some(info) = target_type_info(env, data_type)
        {
            return RuntimeValue::from_json(env, &json, &info);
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
            (RuntimeValue::Big(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(Ustr::from(&x.to_string())))
            }

            (RuntimeValue::UInt(x), MirDataType::Int) => Ok(RuntimeValue::Int(x as isize)),
            (RuntimeValue::UInt(x), MirDataType::Bool) => Ok(RuntimeValue::Bool(x > 0)),
            (RuntimeValue::UInt(x), MirDataType::UInt) => Ok(RuntimeValue::UInt(x)),
            (RuntimeValue::UInt(x), MirDataType::Byte) => Ok(RuntimeValue::Byte(x as u8)),
            (RuntimeValue::UInt(x), MirDataType::Float) => Ok(RuntimeValue::Float(x as f64)),
            (RuntimeValue::UInt(x), MirDataType::Char) => Ok(RuntimeValue::Char((x as u8) as char)),
            (RuntimeValue::UInt(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(Ustr::from(&x.to_string())))
            }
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
            (RuntimeValue::Int(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(Ustr::from(&x.to_string())))
            }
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
            (RuntimeValue::Float(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(Ustr::from(&x.to_string())))
            }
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
            (RuntimeValue::Bool(x), MirDataType::Str) => Ok(RuntimeValue::Str(Ustr::from(if x {
                "true"
            } else {
                "false"
            }))),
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
            (RuntimeValue::Char(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(Ustr::from(&x.to_string())))
            }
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
            (RuntimeValue::Byte(x), MirDataType::Str) => {
                Ok(RuntimeValue::Str(Ustr::from(&x.to_string())))
            }
            (RuntimeValue::Str(x), MirDataType::Char) => {
                let ch = x.chars().next().ok_or_else(|| {
                    RuntimeError::CantConvert(Box::new(RuntimeValue::Str(x)), MirDataType::Char)
                })?;

                Ok(RuntimeValue::Char(ch))
            }
            (RuntimeValue::Str(x), MirDataType::List(t)) if **t == MirDataType::Str => {
                Ok(RuntimeValue::List(GcVec::new(
                    x.chars()
                        .map(|x| RuntimeValue::Str(Ustr::from(&x.to_string())))
                        .collect::<Vec<RuntimeValue>>(),
                )))
            }
            (RuntimeValue::Str(x), MirDataType::List(t)) if **t == MirDataType::Char => {
                Ok(RuntimeValue::List(GcVec::new(
                    x.chars()
                        .map(RuntimeValue::Char)
                        .collect::<Vec<RuntimeValue>>(),
                )))
            }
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

                for d in data.0.iter() {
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
            (x, MirDataType::Str) => Ok(RuntimeValue::Str(Ustr::from(&x.display(env)))),
            (x, t) => Err(RuntimeError::CantConvert(Box::new(x), t.clone())),
        }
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
            let mut out = Vec::with_capacity(items.0.len());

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
