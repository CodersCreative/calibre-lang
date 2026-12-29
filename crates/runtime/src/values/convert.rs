use crate::{
    BIG_PRECISION,
    native::calibre_panic,
    registry::{RuntimeFieldInfo, RuntimeTypeInfo, RuntimeTypeKind},
    values::{
        Value, ValueTag, big::alloc_big, enums::calibre_option_none, json::typed_aggregate,
        string::GcString,
    },
};
use astro_float::BigFloat;
use calibre_backend::{
    tags::{json_tag_name, sql_tag_name},
    type_expr::{TypeExpr, TypeExprKind},
};
use rustc_hash::FxHashMap;
use std::{
    collections::VecDeque,
    sync::{
        LazyLock,
        atomic::{AtomicUsize, Ordering},
    },
};
use wasm_sync::Mutex;

#[allow(dead_code)]
#[derive(Debug, Clone)]
enum TargetType {
    Dynamic,
    Null,
    Bool,
    Int,
    UInt,
    Byte,
    Float,
    Big,
    Str,
    Char,
    Range,
    Host,
    List(Box<TargetType>),
    Array {
        element: Box<TargetType>,
        dimensions: Vec<Option<usize>>,
    },
    Option(Box<TargetType>),
    Result {
        ok: Box<TargetType>,
        err: Box<TargetType>,
    },
    Ptr(Box<TargetType>),
    Tuple(Vec<TargetType>),
    Unsupported(String),
}

impl TargetType {
    pub fn parse(input: &str) -> Option<TargetType> {
        TypeExpr::parse(input).map(|expr| TargetType::from(&expr))
    }
}

impl<'a> From<&'a TypeExpr> for TargetType {
    fn from(value: &'a TypeExpr) -> Self {
        match &value.kind {
            TypeExprKind::Optional(inner) => {
                TargetType::Option(Box::new(TargetType::from(inner.as_ref())))
            }
            TypeExprKind::Result { left, right } => TargetType::Result {
                ok: Box::new(TargetType::from(right.as_ref())),
                err: Box::new(TargetType::from(left.as_ref())),
            },
            TypeExprKind::Applied { name, args } => match name.as_str() {
                "list" if args.len() == 1 => TargetType::List(Box::new(TargetType::from(&args[0]))),
                "option" if args.len() == 1 => {
                    TargetType::Option(Box::new(TargetType::from(&args[0])))
                }
                "result" if args.len() == 2 => TargetType::Result {
                    ok: Box::new(TargetType::from(&args[1])),
                    err: Box::new(TargetType::from(&args[0])),
                },
                "ptr" if args.len() == 1 => TargetType::Ptr(Box::new(TargetType::from(&args[0]))),
                "tuple" => TargetType::Tuple(args.iter().map(TargetType::from).collect()),
                "array" if !args.is_empty() => TargetType::Array {
                    element: Box::new(TargetType::from(&args[0])),
                    dimensions: args[1..]
                        .iter()
                        .map(|d| {
                            if d.text == "dyn" {
                                None
                            } else {
                                d.text.parse().ok()
                            }
                        })
                        .collect(),
                },
                _ => TargetType::Unsupported(value.text.clone()),
            },
            TypeExprKind::Name => match value.text.as_str() {
                "null" => TargetType::Null,
                "bool" => TargetType::Bool,
                "int" => TargetType::Int,
                "uint" => TargetType::UInt,
                "byte" => TargetType::Byte,
                "float" => TargetType::Float,
                "big" => TargetType::Big,
                "str" => TargetType::Str,
                "char" => TargetType::Char,
                "range" => TargetType::Range,
                "dyn" => TargetType::Dynamic,
                "host" => TargetType::Host,
                _ => TargetType::Unsupported(value.text.clone()),
            },
        }
    }
}

static PTR_HEAP: LazyLock<Mutex<FxHashMap<usize, (ValueTag, i64)>>> =
    LazyLock::new(|| Mutex::new(FxHashMap::default()));

static PTR_ID: AtomicUsize = AtomicUsize::new(1);

pub(crate) fn ptr_heap_get(id: usize) -> Option<(ValueTag, i64)> {
    PTR_HEAP.lock().ok()?.get(&id).copied()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_ptr_get(id: usize) -> i64 {
    let value = ptr_heap_get(id)
        .map(|(tag, payload)| Value::from_tag(tag, payload))
        .unwrap_or(Value::Null);

    i64::from(value.dyn_value())
}

impl Value {
    fn cannot_convert(&self, target: &TargetType) -> String {
        format!("Cannot convert {self} to {target:?}")
    }

    fn convert_value(self, target: &TargetType) -> Result<Value, String> {
        if matches!(target, TargetType::Dynamic) {
            return Ok(self);
        }

        if matches!(target, TargetType::Str) {
            return Ok(Value::string(self.to_string()));
        }

        match (self.clone(), target) {
            (Value::Big(x), TargetType::Int) if !x.is_null() => {
                let x = unsafe { &*x };

                x.int()
                    .to_string()
                    .parse::<i64>()
                    .map(Value::Int)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::Big(x), TargetType::Bool) if !x.is_null() => {
                Ok(Value::Bool(!unsafe { &*x }.is_zero()))
            }
            (Value::Big(x), TargetType::UInt) if !x.is_null() => {
                let x = unsafe { &*x };

                x.int()
                    .to_string()
                    .parse::<u64>()
                    .map(Value::UInt)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::Big(x), TargetType::Byte) if !x.is_null() => {
                let x = unsafe { &*x };

                x.int()
                    .to_string()
                    .parse::<u8>()
                    .map(Value::Byte)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::Big(x), TargetType::Float) if !x.is_null() => {
                let x = unsafe { &*x };

                x.to_string()
                    .parse::<f64>()
                    .map(Value::Float)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::Big(x), TargetType::Char) if !x.is_null() => {
                let x = unsafe { &*x };

                x.int()
                    .to_string()
                    .parse::<u8>()
                    .map(|x| Value::Char(x as u32))
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::UInt(x), TargetType::Int) => Ok(Value::Int(x as i64)),
            (Value::UInt(x), TargetType::Bool) => Ok(Value::Bool(x > 0)),
            (Value::UInt(x), TargetType::UInt) => Ok(Value::UInt(x)),
            (Value::UInt(x), TargetType::Byte) => Ok(Value::Byte(x as u8)),
            (Value::UInt(x), TargetType::Float) => Ok(Value::Float(x as f64)),
            (Value::UInt(x), TargetType::Char) => Ok(Value::Char(char::from(x as u8) as u32)),
            (Value::UInt(x), TargetType::Big) => {
                Ok(Value::Big(alloc_big(BigFloat::from_u64(x, BIG_PRECISION))))
            }
            (Value::Int(x), TargetType::Int) => Ok(Value::Int(x)),
            (Value::Int(x), TargetType::Bool) => Ok(Value::Bool(x > 0)),
            (Value::Int(x), TargetType::UInt) => Ok(Value::UInt(x.cast_unsigned())),
            (Value::Int(x), TargetType::Byte) => Ok(Value::Byte(x.cast_unsigned() as u8)),
            (Value::Int(x), TargetType::Float) => Ok(Value::Float(x as f64)),
            (Value::Int(x), TargetType::Char) => {
                Ok(Value::Char(char::from(x.cast_unsigned() as u8) as u32))
            }
            (Value::Int(x), TargetType::Big) => {
                Ok(Value::Big(alloc_big(BigFloat::from_i64(x, BIG_PRECISION))))
            }
            (Value::Float(x), TargetType::Float) => Ok(Value::Float(x)),
            (Value::Float(x), TargetType::Int) => Ok(Value::Int(x as i64)),
            (Value::Float(x), TargetType::Bool) => Ok(Value::Bool(x > 0.0)),
            (Value::Float(x), TargetType::UInt) => Ok(Value::UInt(x as u64)),
            (Value::Float(x), TargetType::Byte) => Ok(Value::Byte(x as u8)),
            (Value::Float(x), TargetType::Char) => Ok(Value::Char(char::from(x as u8) as u32)),
            (Value::Float(x), TargetType::Big) => {
                Ok(Value::Big(alloc_big(BigFloat::from_f64(x, BIG_PRECISION))))
            }
            (Value::Range(x), TargetType::Range) => Ok(Value::Range(x)),
            (Value::Range(x), TargetType::Int) => Ok(Value::Int(Value::range_bounds(x).1)),
            (Value::Range(x), TargetType::Bool) => Ok(Value::Bool(Value::range_bounds(x).1 > 0)),
            (Value::Range(x), TargetType::UInt) => {
                Ok(Value::UInt(Value::range_bounds(x).1.cast_unsigned()))
            }
            (Value::Range(x), TargetType::Byte) => {
                Ok(Value::Byte(Value::range_bounds(x).1.cast_unsigned() as u8))
            }
            (Value::Range(x), TargetType::Float) => {
                Ok(Value::Float(Value::range_bounds(x).1 as f64))
            }
            (Value::Bool(x), TargetType::Bool) => Ok(Value::Bool(x)),
            (Value::Bool(x), TargetType::Int) => Ok(Value::Int(if x { 1 } else { 0 })),
            (Value::Bool(x), TargetType::UInt) => Ok(Value::UInt(if x { 1 } else { 0 })),
            (Value::Bool(x), TargetType::Byte) => Ok(Value::Byte(if x { 1 } else { 0 })),
            (Value::Bool(x), TargetType::Big) => Ok(Value::Big(alloc_big(BigFloat::from_u8(
                if x { 1 } else { 0 },
                BIG_PRECISION,
            )))),
            (Value::Bool(x), TargetType::Float) => Ok(Value::Float(if x { 1.0 } else { 0.0 })),
            (Value::Char(x), TargetType::Char) => Ok(Value::Char(x)),
            (Value::Char(x), TargetType::Bool) => Ok(Value::Bool((x as u16) > 0)),
            (Value::Char(x), TargetType::UInt) => Ok(Value::UInt(x as u64)),
            (Value::Char(x), TargetType::Byte) => Ok(Value::Byte(x as u8)),
            (Value::Char(x), TargetType::Int) => Ok(Value::Int(x as i64)),
            (Value::Char(x), TargetType::Float) => Ok(Value::Float((x as u8) as f64)),
            (Value::Char(x), TargetType::Big) => Ok(Value::Big(alloc_big(BigFloat::from_u16(
                x as u16,
                BIG_PRECISION,
            )))),
            (Value::String(x), TargetType::Float) if !x.is_null() => {
                unsafe { (*x).data.trim().parse::<f64>() }
                    .map(Value::Float)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::String(x), TargetType::UInt) if !x.is_null() => {
                unsafe { (*x).data.trim().parse::<u64>() }
                    .map(Value::UInt)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::String(x), TargetType::Byte) if !x.is_null() => {
                unsafe { (*x).data.trim().parse::<u8>() }
                    .map(Value::Byte)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::String(x), TargetType::Int) if !x.is_null() => {
                unsafe { (*x).data.trim().parse::<i64>() }
                    .map(Value::Int)
                    .map_err(|_| self.cannot_convert(target))
            }
            (Value::String(x), TargetType::Char) if !x.is_null() => {
                unsafe { (*x).data.chars().next() }
                    .map(|x| Value::Char(x as u32))
                    .ok_or_else(|| self.cannot_convert(target))
            }
            (Value::Byte(x), TargetType::Byte) => Ok(Value::Byte(x)),
            (Value::Byte(x), TargetType::Bool) => Ok(Value::Bool(x > 0)),
            (Value::Byte(x), TargetType::UInt) => Ok(Value::UInt(x as u64)),
            (Value::Byte(x), TargetType::Int) => Ok(Value::Int(x as i64)),
            (Value::Byte(x), TargetType::Float) => Ok(Value::Float(x as f64)),
            (Value::Byte(x), TargetType::Char) => Ok(Value::Char(char::from(x) as u32)),
            (Value::Byte(x), TargetType::Big) => {
                Ok(Value::Big(alloc_big(BigFloat::from_u8(x, BIG_PRECISION))))
            }
            (Value::Null, TargetType::Null) => Ok(Value::Null),
            (Value::Null, TargetType::Ptr(_)) => Ok(Value::Ptr(0)),
            (Value::Ptr(id), TargetType::Ptr(_)) => Ok(Value::Ptr(id)),
            (Value::Ptr(id), TargetType::Bool) => Ok(Value::Bool(id > 0)),
            (value, TargetType::Ptr(inner)) => {
                let value = if matches!(inner.as_ref(), TargetType::Null)
                    || matches!(value, Value::List(_) | Value::String(_))
                {
                    value
                } else {
                    value.convert_value(inner)?
                };

                let (tag, payload) = value.to_tag_and_payload();
                let id = PTR_ID.fetch_add(1, Ordering::Relaxed);

                if let Ok(mut heap) = PTR_HEAP.lock() {
                    heap.insert(id, (tag, payload));
                }

                Ok(Value::Ptr(id))
            }
            (
                Value::List(ptr),
                TargetType::Array {
                    element,
                    dimensions,
                },
            ) => {
                let mut data = if ptr.is_null() {
                    VecDeque::new()
                } else {
                    unsafe { (*ptr).data.clone() }
                };

                if let Some(Some(len)) = dimensions.first() {
                    if data.len() < *len {
                        return Err(self.cannot_convert(target));
                    }

                    data.truncate(*len);
                }

                let child = if dimensions.len() <= 1 {
                    element.as_ref().clone()
                } else {
                    TargetType::Array {
                        element: element.clone(),
                        dimensions: dimensions[1..].to_vec(),
                    }
                };

                let mut out = Vec::with_capacity(data.len());

                for item in data {
                    out.push(item.convert_value(&child)?);
                }

                Ok(Value::list(out))
            }
            (Value::List(ptr), TargetType::List(inner)) => {
                let data = if ptr.is_null() {
                    VecDeque::new()
                } else {
                    unsafe { (*ptr).data.clone() }
                };

                let mut out = Vec::with_capacity(data.len());

                for item in data {
                    out.push(item.convert_value(inner)?);
                }

                Ok(Value::list(out))
            }
            (Value::String(x), TargetType::List(inner))
                if !x.is_null()
                    && matches!(
                        inner.as_ref(),
                        TargetType::Str
                            | TargetType::Char
                            | TargetType::Byte
                            | TargetType::Int
                            | TargetType::UInt
                    ) =>
            {
                let data: Vec<Value> = match inner.as_ref() {
                    TargetType::Byte => unsafe { &*x }.data.bytes().map(Value::Byte).collect(),
                    TargetType::Int => unsafe { &*x }
                        .data
                        .chars()
                        .map(|c| Value::Int(c as i64))
                        .collect(),
                    TargetType::UInt => unsafe { &*x }
                        .data
                        .chars()
                        .map(|c| Value::UInt(c as u64))
                        .collect(),
                    TargetType::Char => unsafe { &*x }
                        .data
                        .chars()
                        .map(|c| Value::Char(c as u32))
                        .collect(),
                    _ => unsafe { &*x }
                        .data
                        .chars()
                        .map(|c| Value::string(c.to_string()))
                        .collect(),
                };

                Ok(Value::list(data))
            }
            (value, TargetType::List(inner)) => {
                let value = value.convert_value(inner)?;
                Ok(Value::list(vec![value]))
            }
            (Value::Option(ptr), TargetType::Option(inner)) => {
                if ptr.is_null() {
                    return Ok(Value::Option(calibre_option_none()));
                }

                let data = unsafe { &*ptr }.data.clone();
                let discriminant = i64::from(data.first().cloned().unwrap_or(Value::Null));

                if discriminant == 0 {
                    let value = data.get(1).cloned().unwrap_or(Value::Null);
                    let value = value.convert_value(inner)?;

                    Ok(Value::Option(value.some()))
                } else {
                    Ok(Value::Option(calibre_option_none()))
                }
            }
            (v, TargetType::Option(inner)) => {
                let converted = v.convert_value(inner)?;
                Ok(Value::Option(converted.some()))
            }
            (Value::Result(ptr), TargetType::Result { ok, err }) => {
                if ptr.is_null() {
                    return Err(self.cannot_convert(target));
                }

                let data = unsafe { &*ptr }.data.clone();
                let discriminant = i64::from(data.first().cloned().unwrap_or(Value::Null));
                let payload = data.get(1).cloned().unwrap_or(Value::Null);

                if discriminant == 0 {
                    let value = payload.convert_value(ok)?;
                    Ok(Value::Result(value.ok()))
                } else {
                    let value = payload.convert_value(err)?;
                    Ok(Value::Result(value.err()))
                }
            }
            (value, TargetType::Result { ok, .. }) => {
                let value = value.convert_value(ok)?;
                Ok(Value::Result(value.ok()))
            }
            (Value::Tuple(_), TargetType::Tuple(_)) => Ok(self),
            (Value::Ptr(id), target_ty) => {
                let value = PTR_HEAP
                    .lock()
                    .ok()
                    .and_then(|heap| heap.get(&id).copied())
                    .map(|(tag, payload)| Value::from_tag(tag, payload));

                if let Some(value) = value {
                    value.convert_value(target_ty)
                } else {
                    Err(Value::Ptr(id).cannot_convert(target_ty))
                }
            }
            (value, TargetType::Unsupported(name)) => value.convert_named(name),
            _ => Err(self.cannot_convert(target)),
        }
    }

    fn convert_named(self, name: &str) -> Result<Value, String> {
        match self.try_convert_user_type(name) {
            Some(result) => result,
            None => match TargetType::parse(name) {
                Some(target) if !matches!(target, TargetType::Unsupported(_)) => {
                    self.convert_value(&target)
                }
                _ => match self {
                    Value::Struct(_)
                    | Value::Tuple(_)
                    | Value::Enum(_)
                    | Value::Option(_)
                    | Value::Result(_)
                    | Value::List(_)
                    | Value::Range(_)
                    | Value::Host(_) => Ok(self),
                    _ => Err(format!("cannot convert {self} to {name}")),
                },
            },
        }
    }

    fn try_convert_user_type(&self, name: &str) -> Option<Result<Value, String>> {
        let (id, info) = RuntimeTypeInfo::parse_with_id(name)?;

        if !matches!(
            info.kind,
            RuntimeTypeKind::Struct | RuntimeTypeKind::Enum | RuntimeTypeKind::ErrorSet
        ) || (info.members.is_empty() && id == 0)
        {
            return None;
        }

        Some(self.clone().convert_user_type(id, &info))
    }

    fn convert_user_type(self, id: u64, info: &RuntimeTypeInfo) -> Result<Value, String> {
        let value = self.resolve_key();

        match info.kind {
            RuntimeTypeKind::Struct => struct_convert(value, id, info),
            RuntimeTypeKind::Enum | RuntimeTypeKind::ErrorSet => enum_convert(value, id, info),
            _ => Err(format!("cannot convert {value} to {}", info.name)),
        }
    }
}

fn member_names(member: &RuntimeFieldInfo, include_skip: bool) -> Vec<String> {
    let mut names = vec![member.name.clone()];

    let tags = || {
        member
            .tags
            .iter()
            .map(|tag| (tag.name.as_str(), tag.args.as_slice()))
    };

    for alias in [json_tag_name(tags()), sql_tag_name(tags())]
        .into_iter()
        .flatten()
    {
        if (include_skip || alias != "skip") && alias != member.name {
            names.push(alias);
        }
    }

    names
}

fn names_match(left: &[String], right: &[String]) -> bool {
    left.iter().any(|name| right.contains(name))
}

fn convert_member(field: Value, member: &RuntimeFieldInfo) -> Result<Value, String> {
    let field = field.resolve_key();

    if member.type_name.is_empty() {
        return Ok(field);
    }

    field.convert_named(&member.type_name)
}

fn aggregate_data(value: &Value) -> Option<(*mut crate::values::aggregate::GcAggregate, u64)> {
    match value {
        Value::Struct(ptr) | Value::Tuple(ptr) if !ptr.is_null() => {
            Some((*ptr, value.get_type_id().unwrap_or(0)))
        }
        _ => None,
    }
}

fn struct_convert(value: Value, id: u64, info: &RuntimeTypeInfo) -> Result<Value, String> {
    let Some((agg, _)) = aggregate_data(&value) else {
        return Err(format!("cannot convert {value} to {}", info.name));
    };

    let (_, source_info) = value.info();
    let source_members: &[RuntimeFieldInfo] = if source_info.kind == RuntimeTypeKind::Struct {
        &source_info.members
    } else {
        &[]
    };
    let data = unsafe { &(*agg).data };

    let mut fields = Vec::with_capacity(info.members.len());

    for (index, member) in info.members.iter().enumerate() {
        let target_names = member_names(member, false);

        let source_index = if source_members.is_empty() {
            (index < data.len()).then_some(index)
        } else {
            source_members
                .iter()
                .position(|source| names_match(&member_names(source, false), &target_names))
        };

        let field = match source_index.and_then(|index| data.get(index)) {
            Some(field) => convert_member(field.clone(), member)?,
            None => Value::default_value(&member.type_name),
        };

        fields.push(field);
    }

    Ok(typed_aggregate(id, ValueTag::Struct, fields))
}

fn enum_convert(value: Value, id: u64, info: &RuntimeTypeInfo) -> Result<Value, String> {
    if let Value::Enum(agg) = value
        && !agg.is_null()
    {
        let data = unsafe { &(*agg).data };
        let index = match data.first() {
            Some(Value::Int(index)) => *index,
            Some(Value::UInt(index)) => *index as i64,
            _ => return Err(format!("cannot convert {value} to {}", info.name)),
        };

        let (_, source_info) = value.info();
        let source_names = usize::try_from(index)
            .ok()
            .and_then(|index| source_info.members.get(index))
            .map(|member| member_names(member, true))
            .unwrap_or_default();

        let target_index = info
            .members
            .iter()
            .position(|member| names_match(&member_names(member, true), &source_names));

        let Some(target_index) = target_index else {
            return Err(format!("cannot convert {value} to {}", info.name));
        };

        let member = &info.members[target_index];
        let payload = match data.get(1) {
            Some(payload) if !member.type_name.is_empty() => {
                convert_member(payload.clone(), member)?
            }
            _ => Value::Null,
        };

        return Ok(typed_aggregate(
            id,
            ValueTag::Enum,
            vec![Value::Int(target_index as i64), payload],
        ));
    }

    let Some((agg, _)) = aggregate_data(&value) else {
        return Err(format!("cannot convert {value} to {}", info.name));
    };

    let data = unsafe { &(*agg).data };
    if data.len() != 1 {
        return Err(format!("cannot convert {value} to {}", info.name));
    }

    let (_, source_info) = value.info();
    let Some(source_member) = source_info.members.first() else {
        return Err(format!("cannot convert {value} to {}", info.name));
    };

    let source_names = member_names(source_member, true);

    let Some(target_index) = info
        .members
        .iter()
        .position(|member| names_match(&member_names(member, true), &source_names))
    else {
        return Err(format!("cannot convert {value} to {}", info.name));
    };

    let member = &info.members[target_index];
    let payload = if member.type_name.is_empty() {
        Value::Null
    } else {
        convert_member(data[0].clone(), member)?
    };

    Ok(typed_aggregate(
        id,
        ValueTag::Enum,
        vec![Value::Int(target_index as i64), payload],
    ))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_as(
    tag: ValueTag,
    payload: i64,
    descriptor: *mut GcString,
    failure_mode: i64,
) -> i64 {
    let value = Value::from_tag(tag, payload).unbox_dyn();

    let descriptor = if descriptor.is_null() {
        "unsupported".to_string()
    } else {
        unsafe { (*descriptor).data.clone() }
    };

    let target =
        TargetType::parse(&descriptor).unwrap_or(TargetType::Unsupported(descriptor.clone()));

    match value.convert_value(&target) {
        Ok(value) => match failure_mode {
            0 => value.ok() as i64,
            2 => value.some() as i64,
            _ => i64::from(value),
        },
        Err(message) => match failure_mode {
            0 => {
                let message = Value::String(GcString { data: message }.alloc());
                message.err() as i64
            }
            1 => {
                let message = GcString { data: message }.alloc();
                calibre_panic(message);
            }
            2 => calibre_option_none() as i64,
            _ => 0,
        },
    }
}
