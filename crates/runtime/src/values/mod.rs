use crate::{
    gc::{GC_ALLOC_COUNTER, GC_HEAP, GC_STATS, GcHeader, SendPtr, gc_header_at, gc_index_insert},
    native::{
        calibre_panic, collections::HostHashMap, json::HostJsonValue, reflect::HostReflectType,
    },
    registry::{RuntimeTypeInfo, RuntimeTypeKind, ensure_type_name},
    values::{
        aggregate::{GcAggregate, calibre_dyn_box},
        convert::ptr_heap_get,
        enums::{calibre_option_some, calibre_result_err, calibre_result_ok},
        host::GcHost,
        json::typed_struct_json,
        list::GcList,
        reader::GcReader,
        string::GcString,
    },
};
use astro_float::{BigFloat, Consts};
use serde_json::Value as JsonValue;
use std::{
    fmt::Display,
    sync::{LazyLock, atomic::Ordering},
};
use wasm_sync::Mutex;

pub mod aggregate;
pub mod big;
pub mod clone;
pub mod closure;
pub mod convert;
pub mod enums;
#[cfg(all(feature = "ffi", not(target_arch = "wasm32")))]
pub mod ffi;
pub mod hasher;
pub mod host;
pub mod json;
pub mod list;
pub mod operation;
pub mod range;
pub mod reader;
pub mod string;

pub static BIG_CONSTS: LazyLock<Mutex<Consts>> =
    LazyLock::new(|| Mutex::new(Consts::new().expect("Big floats failed to load")));

pub enum GcObject {
    Reader(GcReader),
    Host(GcHost),
    Big(BigFloat),
    List(GcList),
    String(GcString),
    Aggregate(GcAggregate),
    Cell(Value),
}

impl GcObject {
    pub fn register(self) -> *mut GcHeader {
        let epoch = GC_ALLOC_COUNTER.fetch_add(1, Ordering::Relaxed);

        let header = Box::into_raw(Box::new(GcHeader {
            inner: self,
            marked: false,
            epoch,
            type_id: None,
            type_tag: None,
        }));

        if let Ok(mut heap) = GC_HEAP.lock() {
            heap.push(SendPtr(header));
        }

        gc_index_insert(header);

        if let Ok(mut stats) = GC_STATS.lock() {
            stats.total_allocations += 1;
            stats.heap_size += 1;
        }

        header
    }
}

#[inline]
fn normalize_index(len: u64, index: i64) -> Option<usize> {
    let len_i64 = len as i64;
    let actual = if index < 0 { len_i64 + index } else { index };

    if actual >= 0 && actual < len_i64 {
        Some(actual as usize)
    } else {
        None
    }
}

#[inline]
pub(crate) fn invalid_index_panic() -> ! {
    let message = GcString {
        data: "Invalid index access when using panic".to_string(),
    }
    .alloc();

    calibre_panic(message)
}

#[inline]
pub(crate) fn resolve_slice_range(len: usize, start: i64, end: i64) -> Option<(usize, usize)> {
    let mut s = start;
    let mut e = end;
    if s < 0 {
        s += len as i64;
    }

    if e < 0 {
        e += len as i64;
    }

    if s < 0 {
        s = 0;
    }

    if e < 0 {
        e = 0;
    }

    if s > len as i64 || e > len as i64 {
        return None;
    }

    Some(if e < s {
        (e as usize, s as usize)
    } else {
        (s as usize, e as usize)
    })
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_deref(val: *mut Value) -> i64 {
    if val.is_null() {
        return 0;
    }
    unsafe { i64::from((*val).clone()) }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_deref_dyn(val: i64) -> i64 {
    if val != 0 && gc_header_at(val as usize).is_some() {
        return val;
    }

    calibre_deref(val as *mut Value)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_deref_ref(val: *mut Value) -> i64 {
    if val.is_null() {
        return 0;
    }

    let value = unsafe { &*val };
    let ptr = match value {
        Value::Ptr(id) if *id > 4096 => Some(*id),
        Value::Dynamic(payload) => match dyn_box_inner(*payload) {
            Some(Value::Ptr(id)) if id > 4096 => Some(id),
            _ => None,
        },
        _ => None,
    };

    ptr.map_or(val as i64, |id| id as i64)
}

// TODO Remove, eventually implemented a proper system for is expressions
#[unsafe(no_mangle)]
pub extern "C" fn calibre_is_host(val: *mut Value) -> bool {
    if val.is_null() {
        return false;
    }

    let value = unsafe { &*val };

    if matches!(value, Value::Host(_) | Value::Reader(_)) {
        return true;
    }

    gc_header_at(i64::from(value.clone()) as usize).is_some_and(|header| {
        matches!(
            unsafe { &(*header).inner },
            GcObject::Reader(_) | GcObject::Host(_)
        )
    })
}

// TODO Eventually remove the name param
#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_set_type(
    ptr: i64,
    type_id: i64,
    tag: ValueTag,
    name: *mut GcString,
) -> i64 {
    if let Some(header) = gc_header_at(ptr as usize) {
        unsafe {
            (*header).type_id = (type_id != 0).then_some(type_id as u64);
            (*header).type_tag = Some(tag);
        }
    }

    if type_id != 0 && !name.is_null() {
        ensure_type_name(type_id as u64, unsafe { &*name }.data.clone());
    }

    ptr
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_dyn_unbox(payload: i64) -> i64 {
    dyn_box_inner(payload.cast_unsigned() as usize).map_or(payload, i64::from)
}

pub(crate) fn dyn_box_inner(payload: usize) -> Option<Value> {
    let header = gc_header_at(payload)?;

    if !unsafe { (*header).type_tag }
        .as_ref()
        .is_some_and(|x| x == &ValueTag::Dynamic)
    {
        return None;
    }

    if let GcObject::Aggregate(agg) = unsafe { &(*header).inner } {
        return agg.data.first().cloned();
    }

    None
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_set_ref(val: *mut Value, tag: ValueTag, payload: i64) -> i64 {
    if val.is_null() {
        return payload;
    }

    unsafe { i64::from(std::ptr::replace(val, Value::from_tag(tag, payload))) }
}

#[repr(C)]
#[derive(Clone)]
pub enum Value {
    Null,
    Bool(bool),
    Int(i64),
    UInt(u64),
    Byte(u8),
    Float(f64),
    Big(*mut BigFloat),
    String(*mut GcString),
    Char(u32),
    Struct(*mut GcAggregate),
    Tuple(*mut GcAggregate),
    Enum(*mut GcAggregate),
    Result(*mut GcAggregate),
    Option(*mut GcAggregate),
    List(*mut GcList),
    Range(*mut GcAggregate),
    Host(*mut GcHost),
    Func(i64),
    Reader(*mut GcReader),
    Dynamic(usize),
    Ptr(usize),
}

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Value::Null, Value::Null) => true,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::String(a), Value::String(b)) => {
                if a.is_null() || b.is_null() {
                    return a.is_null() && b.is_null();
                }

                (unsafe { &**a }) == (unsafe { &**b })
            }
            (Value::Big(a), Value::Big(b)) => {
                if a.is_null() || b.is_null() {
                    return a.is_null() && b.is_null();
                }

                (unsafe { &**a }) == (unsafe { &**b })
            }
            (Value::Int(a), Value::Int(b)) => a == b,
            (Value::UInt(a), Value::UInt(b)) => a == b,
            (Value::Byte(a), Value::Byte(b)) => a == b,
            (Value::Int(a), Value::UInt(b)) => *a >= 0 && a.cast_unsigned() == *b,
            (Value::UInt(a), Value::Int(b)) => *b >= 0 && *a == b.cast_unsigned(),
            (Value::UInt(a), Value::Byte(b)) => *a == *b as u64,
            (Value::Byte(a), Value::UInt(b)) => *a as u64 == *b,
            (Value::Int(a), Value::Byte(b)) => *a >= 0 && (a.cast_unsigned() as u8) == *b,
            (Value::Byte(a), Value::Int(b)) => *b >= 0 && *a == (b.cast_unsigned() as u8),
            (Value::Float(a), Value::Float(b)) => a == b,
            (Value::Char(a), Value::Char(b)) => a == b,
            (Value::Enum(a), Value::Enum(b))
            | (Value::Option(a), Value::Option(b))
            | (Value::Result(a), Value::Result(b))
            | (Value::Struct(a), Value::Struct(b))
            | (Value::Tuple(a), Value::Tuple(b))
            | (Value::Range(a), Value::Range(b)) => {
                if a.is_null() || b.is_null() {
                    return a.is_null() && b.is_null();
                }

                let a = unsafe { &(**a).data };
                let b = unsafe { &(**b).data };

                a.len() == b.len()
                    && a.iter()
                        .zip(b.iter())
                        .all(|(x, y)| x.clone().resolve_key() == y.clone().resolve_key())
            }
            (Value::List(a), Value::List(b)) => {
                let a = unsafe { &**a };
                let b = unsafe { &**b };

                if a.data.len() != b.data.len() {
                    return false;
                }

                for (left, right) in a.data.iter().zip(b.data.iter()) {
                    if left != right {
                        return false;
                    }
                }

                true
            }
            _ => false,
        }
    }
}

impl Eq for Value {}

impl From<&Value> for ValueTag {
    fn from(value: &Value) -> Self {
        match value {
            Value::Null => Self::Null,
            Value::Bool(_) => Self::Bool,
            Value::Int(_) => Self::Int,
            Value::UInt(_) => Self::UInt,
            Value::Byte(_) => Self::Byte,
            Value::Float(_) => Self::Float,
            Value::Big(_) => Self::Big,
            Value::String(_) => Self::String,
            Value::Char(_) => Self::Char,
            Value::Struct(_) => Self::Struct,
            Value::Tuple(_) => Self::Tuple,
            Value::Enum(_) => Self::Enum,
            Value::Result(_) => Self::Result,
            Value::Option(_) => Self::Option,
            Value::List(_) => Self::List,
            Value::Range(_) => Self::Range,
            Value::Host(_) => Self::Host,
            Value::Reader(_) => Self::Reader,
            Value::Func(_) => Self::Func,
            Value::Dynamic(_) => Self::Dynamic,
            Value::Ptr(_) => Self::Ptr,
        }
    }
}

impl Value {
    pub fn default_value(type_name: &str) -> Value {
        if type_name.is_empty() {
            return Value::Null;
        }

        RuntimeTypeInfo::parse_with_id(type_name)
            .and_then(|(id, info)| HostReflectType::new(id, info).default_value())
            .unwrap_or(Value::Null)
    }

    pub fn info(&self) -> (u64, RuntimeTypeInfo) {
        if let Some(id) = self.get_type_id()
            && let Some(info) = RuntimeTypeInfo::get(id)
        {
            return (id, info);
        }

        self.synthetic_info()
    }

    pub fn synthetic_info(&self) -> (u64, RuntimeTypeInfo) {
        let (name, kind) = match self {
            Value::Bool(_) => ("bool", RuntimeTypeKind::Other),
            Value::Int(_) => ("int", RuntimeTypeKind::Other),
            Value::UInt(_) => ("uint", RuntimeTypeKind::Other),
            Value::Byte(_) => ("byte", RuntimeTypeKind::Other),
            Value::Float(_) => ("float", RuntimeTypeKind::Other),
            Value::Big(_) => ("big", RuntimeTypeKind::Other),
            Value::String(_) => ("str", RuntimeTypeKind::Other),
            Value::Char(_) => ("char", RuntimeTypeKind::Other),
            Value::Struct(_) => ("struct", RuntimeTypeKind::Struct),
            Value::Tuple(_) => ("tuple", RuntimeTypeKind::Other),
            Value::Enum(_) => ("enum", RuntimeTypeKind::Enum),
            Value::Result(_) => ("result", RuntimeTypeKind::Other),
            Value::Option(_) => ("option", RuntimeTypeKind::Other),
            Value::List(_) => ("list", RuntimeTypeKind::Other),
            Value::Range(_) => ("range", RuntimeTypeKind::Other),
            Value::Host(_) => ("host", RuntimeTypeKind::Other),
            Value::Func(_) => ("function", RuntimeTypeKind::Other),
            Value::Reader(_) => ("reader", RuntimeTypeKind::Other),
            Value::Dynamic(_) => ("dynamic", RuntimeTypeKind::Other),
            Value::Ptr(_) | Value::Null => ("null", RuntimeTypeKind::Other),
        };

        (
            0,
            RuntimeTypeInfo {
                name: name.to_string(),
                kind,
                members: Vec::new(),
                type_args: Vec::new(),
            },
        )
    }

    pub fn get_enum_ptr(&self) -> Option<*mut GcAggregate> {
        match self {
            Value::Enum(ptr) if !ptr.is_null() => Some(*ptr),
            _ => None,
        }
    }

    pub fn get_aggregate_ptr(&self) -> Option<*mut GcAggregate> {
        match self {
            Value::Struct(ptr) | Value::Tuple(ptr) | Value::Range(ptr) => {
                (!ptr.is_null()).then_some(*ptr)
            }
            _ => None,
        }
    }

    pub fn get_aggregate_ptr_typed(&self) -> Option<(*mut GcAggregate, u64)> {
        self.get_aggregate_ptr()
            .map(|agg| (agg, self.get_type_id().unwrap_or(0)))
    }

    pub fn get_address(&self) -> Option<usize> {
        Some(match self {
            Value::Big(ptr) => *ptr as usize,
            Value::String(ptr) => *ptr as usize,
            Value::Struct(ptr) => *ptr as usize,
            Value::Tuple(ptr) => *ptr as usize,
            Value::Enum(ptr) => *ptr as usize,
            Value::Result(ptr) => *ptr as usize,
            Value::Option(ptr) => *ptr as usize,
            Value::List(ptr) => *ptr as usize,
            Value::Range(ptr) => *ptr as usize,
            Value::Host(ptr) => *ptr as usize,
            Value::Reader(ptr) => *ptr as usize,
            _ => return None,
        })
    }

    pub fn get_string(&self) -> Option<String> {
        match self.clone() {
            Value::String(ptr) if !ptr.is_null() => Some(unsafe { &(*ptr).data }.clone()),
            _ => None,
        }
    }

    pub fn get_bytes(&self) -> Option<Vec<u8>> {
        let Value::List(list) = self.clone() else {
            return None;
        };

        if list.is_null() {
            return Some(Vec::new());
        }

        unsafe { (*list).get_bytes().ok() }
    }

    pub fn to_list(&self) -> Option<&GcList> {
        match self {
            Value::List(x) if !x.is_null() => Some(unsafe { &**x }),
            _ => None,
        }
    }

    pub fn dyn_value(self) -> Value {
        if matches!(self, Value::Dynamic(_)) {
            return self;
        }

        if let Some(addr) = self.get_address()
            && ValueTag::from_dyn(addr).is_some_and(|tag| tag != ValueTag::Dynamic)
        {
            return self;
        }

        let (tag, payload) = self.to_tag_and_payload();
        Value::Dynamic(calibre_dyn_box(tag, payload) as usize)
    }

    pub fn unbox_dyn(self) -> Self {
        if let Value::Dynamic(p) = self
            && let Some(inner) = dyn_box_inner(p)
        {
            return inner;
        }

        self
    }

    pub fn from_tag(tag: ValueTag, value: i64) -> Self {
        match tag {
            ValueTag::Null => Self::Null,
            ValueTag::Bool => Self::Bool(value != 0),
            ValueTag::Int => Self::Int(value),
            ValueTag::UInt => Self::UInt(value.cast_unsigned()),
            ValueTag::Byte => Self::Byte(value.cast_unsigned() as u8),
            ValueTag::Float => Self::Float(f64::from_bits(value.cast_unsigned())),
            ValueTag::Big => Self::Big(value.cast_unsigned() as *mut BigFloat),
            ValueTag::String => Self::String(value.cast_unsigned() as *mut GcString),
            ValueTag::Char => Self::Char(value.cast_unsigned() as u32),
            ValueTag::Struct => Self::Struct(value.cast_unsigned() as *mut GcAggregate),
            ValueTag::Tuple => Self::Tuple(value.cast_unsigned() as *mut GcAggregate),
            ValueTag::Enum => Self::Enum(value.cast_unsigned() as *mut GcAggregate),
            ValueTag::Result => Self::Result(value.cast_unsigned() as *mut GcAggregate),
            ValueTag::Option => Self::Option(value.cast_unsigned() as *mut GcAggregate),
            ValueTag::List => Self::List(value.cast_unsigned() as *mut GcList),
            ValueTag::Range => Self::Range(value.cast_unsigned() as *mut GcAggregate),
            ValueTag::Host => Self::Host(value.cast_unsigned() as *mut GcHost),
            ValueTag::Reader => Self::Reader(value.cast_unsigned() as *mut GcReader),
            ValueTag::Func => Self::Func(value),
            ValueTag::Dynamic => {
                let payload = value.cast_unsigned() as usize;

                if let Some(tag) = ValueTag::from_dyn(payload)
                    && tag != ValueTag::Dynamic
                {
                    return Self::from_tag(tag, value);
                }

                Self::Dynamic(payload)
            }
            ValueTag::Ptr => Self::Ptr(value.cast_unsigned() as usize),
        }
    }

    pub fn to_tag_and_payload(self) -> (ValueTag, i64) {
        let tag = ValueTag::from(&self);
        let payload = i64::from(self);
        (tag, payload)
    }

    pub fn enum_value(variant: i64, payload: Value) -> Value {
        Value::Enum(GcAggregate::new(vec![Value::Int(variant), payload]).alloc())
    }

    pub fn string(data: impl ToString) -> Value {
        Value::String(
            GcString {
                data: data.to_string(),
            }
            .alloc(),
        )
    }

    pub fn list(data: Vec<Value>) -> Value {
        Value::List(GcList { data: data.into() }.alloc())
    }

    pub fn range(from: i64, to: i64) -> Value {
        Value::Range(GcAggregate::new(vec![Value::Int(from), Value::Int(to)]).alloc())
    }

    pub fn range_bounds(ptr: *mut GcAggregate) -> (i64, i64) {
        if ptr.is_null() {
            return (0, 0);
        }

        unsafe {
            let data = &(*ptr).data;
            let bound = |index: usize| match data.get(index) {
                Some(Value::Int(x)) => *x,
                Some(Value::UInt(x)) => *x as i64,
                _ => 0,
            };

            (bound(0), bound(1))
        }
    }

    pub fn ok(self) -> *mut GcAggregate {
        let (tag, payload) = self.to_tag_and_payload();
        calibre_result_ok(tag, payload)
    }

    pub fn err(self) -> *mut GcAggregate {
        let (tag, payload) = self.to_tag_and_payload();
        calibre_result_err(tag, payload)
    }

    pub fn some(self) -> *mut GcAggregate {
        let (tag, payload) = self.to_tag_and_payload();
        calibre_option_some(tag, payload)
    }

    pub fn resolve_key(self) -> Value {
        let mut value = self.unbox_dyn();

        for _ in 0..64 {
            let Value::Ptr(id) = value else {
                return value;
            };

            if let Some((tag, payload)) = ptr_heap_get(id) {
                value = Value::from_tag(tag, payload).unbox_dyn();
                continue;
            }

            if id > 4096 {
                value = unsafe { (*(id as *const Value)).clone() }.unbox_dyn();
                continue;
            }

            return Value::Ptr(id);
        }

        value
    }
}

impl TryFrom<Value> for JsonValue {
    type Error = ();

    fn try_from(value: Value) -> Result<Self, Self::Error> {
        let value = value.resolve_key();

        Ok(match value {
            Value::Null => JsonValue::Null,
            Value::Bool(b) => JsonValue::Bool(b),
            Value::Int(i) => JsonValue::from(i),
            Value::UInt(i) => JsonValue::from(i),
            Value::Byte(b) => JsonValue::from(b),
            Value::Float(f) => match serde_json::Number::from_f64(f) {
                Some(n) => JsonValue::Number(n),
                None => return Err(()),
            },
            Value::Char(c) => {
                JsonValue::String(char::from_u32(c).unwrap_or('\u{FFFD}').to_string())
            }
            Value::String(s) => {
                if s.is_null() {
                    JsonValue::Null
                } else {
                    JsonValue::String(unsafe { &*s }.data.clone())
                }
            }
            Value::Big(b) => {
                if b.is_null() {
                    JsonValue::Null
                } else {
                    match unsafe { &*b }
                        .to_string()
                        .parse::<f64>()
                        .ok()
                        .and_then(serde_json::Number::from_f64)
                    {
                        Some(n) => JsonValue::Number(n),
                        None => return Err(()),
                    }
                }
            }
            Value::List(list) => {
                if list.is_null() {
                    JsonValue::Array(Vec::new())
                } else {
                    let mut items = Vec::with_capacity(unsafe { &*list }.data.len());
                    for item in unsafe { &*list }.data.iter() {
                        items.push(JsonValue::try_from(item.clone())?);
                    }
                    JsonValue::Array(items)
                }
            }
            Value::Option(agg) | Value::Result(agg) => {
                if agg.is_null() {
                    JsonValue::Null
                } else {
                    let data = unsafe { &*agg }.data.as_slice();
                    match data.first() {
                        Some(Value::Int(0)) => match data.get(1) {
                            Some(inner) => JsonValue::try_from(inner.clone())?,
                            None => JsonValue::Null,
                        },
                        _ => JsonValue::Null,
                    }
                }
            }
            Value::Enum(agg) => {
                if agg.is_null() {
                    return Err(());
                }

                let data = unsafe { &*agg }.data.as_slice();

                let index = match data.first() {
                    Some(Value::Int(i)) => usize::try_from(*i).map_err(|_| ())?,
                    Some(Value::UInt(i)) => usize::try_from(*i).map_err(|_| ())?,
                    _ => return Err(()),
                };

                let type_id = gc_header_at(agg as usize)
                    .and_then(|header| unsafe { (*header).type_id })
                    .ok_or(())?;

                let info = RuntimeTypeInfo::get(type_id).ok_or(())?;
                let member = info.members.get(index).ok_or(())?;

                let name = member
                    .tagged_json_name()
                    .unwrap_or_else(|| member.name.clone());

                let payload = data.get(1).cloned().unwrap_or(Value::Null);

                let mut obj = serde_json::Map::new();
                obj.insert(name, JsonValue::try_from(payload)?);
                JsonValue::Object(obj)
            }
            Value::Tuple(agg) => {
                if agg.is_null() {
                    JsonValue::Array(Vec::new())
                } else {
                    let data = unsafe { &*agg }.data.as_slice();

                    let items = data
                        .iter()
                        .map(|field| JsonValue::try_from(field.clone()))
                        .collect::<Result<Vec<_>, _>>()?;

                    JsonValue::Array(items)
                }
            }
            Value::Struct(agg) => {
                if agg.is_null() {
                    JsonValue::Array(Vec::new())
                } else {
                    let data = unsafe { &*agg }.data.as_slice();
                    if let [field] = data
                        && let Value::Host(h) = field.clone().resolve_key()
                        && !h.is_null()
                        && HostHashMap::from_ptr(h).is_some()
                    {
                        JsonValue::try_from(field.clone())?
                    } else if let Some(obj) = typed_struct_json(agg)? {
                        obj
                    } else {
                        let mut items = Vec::with_capacity(data.len());
                        for field in data.iter() {
                            items.push(JsonValue::try_from(field.clone())?);
                        }
                        JsonValue::Array(items)
                    }
                }
            }
            Value::Host(host) => {
                if host.is_null() {
                    JsonValue::Null
                } else if let Some(json) = HostJsonValue::from_ptr(host) {
                    json.value.clone()
                } else if let Some(map) = HostHashMap::from_ptr(host) {
                    let mut obj = serde_json::Map::new();
                    for (key, val) in map.map.iter() {
                        let Value::String(s) = key.clone().resolve_key() else {
                            return Err(());
                        };

                        if s.is_null() {
                            return Err(());
                        }

                        obj.insert(
                            unsafe { &*s }.data.clone(),
                            JsonValue::try_from(val.clone())?,
                        );
                    }

                    JsonValue::Object(obj)
                } else {
                    return Err(());
                }
            }
            _ => return Err(()),
        })
    }
}

impl From<Value> for i64 {
    fn from(value: Value) -> Self {
        match value {
            Value::Null => 0,
            Value::Bool(x) => x as i64,
            Value::Int(x) => x,
            Value::UInt(x) => x as i64,
            Value::Byte(x) => x as i64,
            Value::Float(x) => x.to_bits() as i64,
            Value::Big(x) => x as i64,
            Value::Ptr(x) => x as i64,
            Value::Dynamic(x) => x as i64,
            Value::String(x) => x as i64,
            Value::Char(x) => x as i64,
            Value::Struct(x) => x as i64,
            Value::Tuple(x) => x as i64,
            Value::Enum(x) => x as i64,
            Value::Result(x) => x as i64,
            Value::Option(x) => x as i64,
            Value::List(x) => x as i64,
            Value::Host(x) => x as i64,
            Value::Range(x) => x as i64,
            Value::Func(x) => x,
            Value::Reader(x) => x as i64,
        }
    }
}

impl Display for Value {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Value::Null => write!(f, "null"),
            Value::Bool(x) => write!(f, "{}", x),
            Value::Int(x) => write!(f, "{}", x),
            Value::UInt(x) => write!(f, "{}", x),
            Value::Byte(x) => write!(f, "{}", x),
            Value::Float(x) => write!(f, "{}", x),
            Value::Big(x) => {
                if x.is_null() {
                    write!(f, "null")
                } else {
                    let flt = unsafe { &**x };
                    write!(f, "{}", flt)
                }
            }
            Value::Ptr(x) => write!(f, "0x{:x}", x),
            Value::Dynamic(x) => {
                if let Some(inner) = dyn_box_inner(*x) {
                    write!(f, "{}", inner)
                } else {
                    write!(f, "0x{:x}", x)
                }
            }
            Value::String(s) => {
                if s.is_null() {
                    write!(f, "null")
                } else {
                    let string = unsafe { &**s };
                    write!(f, "{}", string.data)
                }
            }
            Value::Char(c) => {
                write!(f, "{}", char::from_u32(*c).unwrap_or('\u{FFFD}'))
            }
            Value::Struct(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let value = unsafe { &**ptr };

                    let info = gc_header_at(*ptr as usize)
                        .and_then(|header| unsafe { (*header).type_id })
                        .and_then(RuntimeTypeInfo::get);

                    let name = info
                        .as_ref()
                        .map(|info| info.name.clone())
                        .or_else(|| GcHeader::type_name(*ptr as usize));

                    if value.data.is_empty()
                        && let Some(name) = name.as_ref()
                    {
                        return write!(f, "{} {{}}", name);
                    }

                    if let Some(info) = info
                        && !info.members.is_empty()
                        && let Some(name) = name.as_ref()
                    {
                        let mut txt = format!("{} {{\n", name);

                        for (idx, field_value) in value.data.iter().enumerate() {
                            txt.push('\t');

                            txt.push_str(
                                info.members
                                    .get(idx)
                                    .map_or("", |member| member.name.as_str()),
                            );

                            txt.push_str(" : ");

                            txt.push_str(
                                &field_value
                                    .to_string()
                                    .lines()
                                    .enumerate()
                                    .map(|(i, line)| {
                                        if i == 0 {
                                            line.to_string()
                                        } else {
                                            format!("\n\t\t{}", line)
                                        }
                                    })
                                    .collect::<String>(),
                            );

                            if idx + 1 < value.data.len() {
                                txt.push(',');
                            }

                            txt.push('\n');
                        }

                        txt.push('}');
                        return write!(f, "{}", txt);
                    }

                    write!(
                        f,
                        "{{ {} }}",
                        value
                            .data
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Box<[_]>>()
                            .join(", ")
                    )
                }
            }
            Value::Tuple(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let value = unsafe { &**ptr };

                    write!(
                        f,
                        "({})",
                        value
                            .data
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Box<[_]>>()
                            .join(", ")
                    )
                }
            }
            Value::Enum(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let name = GcHeader::type_name(*ptr as usize);
                    let value = unsafe { &**ptr };

                    if value.data.len() < 2 {
                        if value.data.is_empty() {
                            return write!(f, "{}", name.unwrap_or(String::from("null")));
                        }

                        return write!(
                            f,
                            "{}[{}]",
                            name.unwrap_or(String::from("")),
                            value.data[0]
                        );
                    }

                    write!(
                        f,
                        "{}[{}] : {}",
                        name.unwrap_or(String::from("")),
                        value.data[0],
                        value.data[1],
                    )
                }
            }
            Value::Result(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let value = unsafe { &**ptr };

                    if value.data.len() < 2 {
                        return write!(f, "null");
                    }

                    if value
                        .data
                        .first()
                        .is_some_and(|x| i64::from(x.clone()) == 0)
                    {
                        write!(f, "Ok : {}", value.data[1])
                    } else {
                        write!(f, "Err : {}", value.data[1])
                    }
                }
            }
            Value::Option(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let value = unsafe { &**ptr };

                    if value.data.len() < 2 {
                        return write!(f, "None");
                    }

                    if value
                        .data
                        .first()
                        .is_some_and(|x| i64::from(x.clone()) == 0)
                    {
                        write!(f, "Some : {}", value.data[1])
                    } else {
                        write!(f, "None")
                    }
                }
            }
            Value::List(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let value = unsafe { &**ptr };

                    write!(
                        f,
                        "[{}]",
                        value
                            .data
                            .iter()
                            .map(|x| x.to_string())
                            .collect::<Box<[_]>>()
                            .join(", ")
                    )
                }
            }
            Value::Host(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let value = unsafe { &**ptr };

                    write!(f, "{:?}", value.data)
                }
            }
            Value::Range(ptr) => {
                if ptr.is_null() {
                    write!(f, "null")
                } else {
                    let (from, to) = Self::range_bounds(*ptr);
                    write!(f, "{}..{}", from, to)
                }
            }
            Value::Func(_) => write!(f, "Func"),
            Value::Reader(_) => write!(f, "Reader"),
        }
    }
}

#[repr(C)]
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum ValueTag {
    Null,
    Bool,
    Int,
    UInt,
    Byte,
    Float,
    Big,
    String,
    Char,
    Struct,
    Tuple,
    Enum,
    Result,
    Option,
    List,
    Range,
    Host,
    Reader,
    Func,
    Dynamic,
    Ptr,
}

impl ValueTag {
    pub fn from_dyn(addr: usize) -> Option<ValueTag> {
        let header = gc_header_at(addr)?;
        unsafe { (*header).type_tag }
    }
}

#[cfg(any(not(feature = "ffi"), target_arch = "wasm32"))]
#[unsafe(no_mangle)]
pub extern "C" fn calibre_ffi_call(
    _library: i64,
    _symbol: i64,
    _params: i64,
    _param_count: i64,
    _return_kind: i64,
) -> i64 {
    0
}
