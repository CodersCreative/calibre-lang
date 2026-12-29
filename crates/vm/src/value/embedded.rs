use crate::error::RuntimeError;
use crate::value::hashable::{HashKey, HashMapStore, HashSetStore, RuntimeHashMap, RuntimeHashSet};
use crate::value::{BIG_PRECISION, GcVec, RuntimeValue, ValueSlot};
use astro_float::BigFloat;
use calibre_parser::ast::types::ParserInnerType;
use dumpster::sync::Gc;
use std::collections::{HashMap, HashSet};
use ustr::Ustr;
use wasm_sync::Mutex;

// Into HashKey

impl From<i64> for HashKey {
    fn from(value: i64) -> Self {
        Self::Int(value as isize)
    }
}

impl From<u64> for HashKey {
    fn from(value: u64) -> Self {
        Self::UInt(value as usize)
    }
}

impl From<isize> for HashKey {
    fn from(value: isize) -> Self {
        Self::Int(value)
    }
}

impl From<usize> for HashKey {
    fn from(value: usize) -> Self {
        Self::UInt(value)
    }
}

impl From<bool> for HashKey {
    fn from(value: bool) -> Self {
        Self::Bool(value)
    }
}

impl From<char> for HashKey {
    fn from(value: char) -> Self {
        Self::Char(value)
    }
}

impl From<Ustr> for HashKey {
    fn from(value: Ustr) -> Self {
        Self::Str(value.to_string())
    }
}

impl From<String> for HashKey {
    fn from(value: String) -> Self {
        Self::Str(value)
    }
}

impl From<&str> for HashKey {
    fn from(value: &str) -> Self {
        Self::Str(String::from(value))
    }
}

// TryFrom HashKey

impl TryFrom<HashKey> for isize {
    type Error = RuntimeError;

    fn try_from(value: HashKey) -> Result<Self, Self::Error> {
        match value {
            HashKey::Int(n) => Ok(n),
            HashKey::UInt(n) if n <= i64::MAX as usize => Ok(n as isize),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(RuntimeValue::Null),
            }),
        }
    }
}

impl TryFrom<HashKey> for usize {
    type Error = RuntimeError;

    fn try_from(value: HashKey) -> Result<Self, Self::Error> {
        match value {
            HashKey::UInt(n) => Ok(n),
            HashKey::Int(n) if n >= 0 => Ok(n.cast_unsigned()),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(RuntimeValue::Null),
            }),
        }
    }
}

impl TryFrom<HashKey> for bool {
    type Error = RuntimeError;

    fn try_from(value: HashKey) -> Result<Self, Self::Error> {
        match value {
            HashKey::Bool(b) => Ok(b),
            _ => Err(RuntimeError::ExpectedBoolFound {
                found: Box::new(RuntimeValue::Null),
            }),
        }
    }
}

impl TryFrom<HashKey> for char {
    type Error = RuntimeError;

    fn try_from(value: HashKey) -> Result<Self, Self::Error> {
        match value {
            HashKey::Char(c) => Ok(c),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Char,
            }),
        }
    }
}

impl TryFrom<HashKey> for String {
    type Error = RuntimeError;

    fn try_from(value: HashKey) -> Result<Self, Self::Error> {
        match value {
            HashKey::Str(s) => Ok(s.to_string()),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl TryFrom<HashKey> for Ustr {
    type Error = RuntimeError;

    fn try_from(value: HashKey) -> Result<Self, Self::Error> {
        match value {
            HashKey::Str(s) => Ok(Ustr::from(&s)),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

// Into RuntimeValue

impl From<i8> for RuntimeValue {
    fn from(value: i8) -> Self {
        Self::Int(value as isize)
    }
}

impl From<i16> for RuntimeValue {
    fn from(value: i16) -> Self {
        Self::Int(value as isize)
    }
}

impl From<i32> for RuntimeValue {
    fn from(value: i32) -> Self {
        Self::Int(value as isize)
    }
}

impl From<i64> for RuntimeValue {
    fn from(value: i64) -> Self {
        Self::Int(value as isize)
    }
}

impl From<isize> for RuntimeValue {
    fn from(value: isize) -> Self {
        Self::Int(value)
    }
}

impl From<i128> for RuntimeValue {
    fn from(value: i128) -> Self {
        Self::Big(BigFloat::from_i128(value, BIG_PRECISION))
    }
}

impl From<u8> for RuntimeValue {
    fn from(value: u8) -> Self {
        Self::Byte(value)
    }
}

impl From<u16> for RuntimeValue {
    fn from(value: u16) -> Self {
        Self::UInt(value as usize)
    }
}

impl From<u32> for RuntimeValue {
    fn from(value: u32) -> Self {
        Self::UInt(value as usize)
    }
}

impl From<u64> for RuntimeValue {
    fn from(value: u64) -> Self {
        Self::UInt(value as usize)
    }
}

impl From<usize> for RuntimeValue {
    fn from(value: usize) -> Self {
        Self::UInt(value)
    }
}

impl From<u128> for RuntimeValue {
    fn from(value: u128) -> Self {
        Self::Big(BigFloat::from_u128(value, BIG_PRECISION))
    }
}

impl From<f32> for RuntimeValue {
    fn from(value: f32) -> Self {
        Self::Float(value as f64)
    }
}

impl From<f64> for RuntimeValue {
    fn from(value: f64) -> Self {
        Self::Float(value)
    }
}

impl From<bool> for RuntimeValue {
    fn from(value: bool) -> Self {
        Self::Bool(value)
    }
}

impl From<char> for RuntimeValue {
    fn from(value: char) -> Self {
        Self::Char(value)
    }
}

impl From<String> for RuntimeValue {
    fn from(value: String) -> Self {
        Self::Str(value)
    }
}

impl From<Ustr> for RuntimeValue {
    fn from(value: Ustr) -> Self {
        Self::Str(value.to_string())
    }
}

impl From<&str> for RuntimeValue {
    fn from(value: &str) -> Self {
        Self::Str(String::from(value))
    }
}

impl<T: Into<RuntimeValue>> From<Vec<T>> for RuntimeValue {
    fn from(value: Vec<T>) -> Self {
        let vec = value.into_iter().map(|v| v.into()).collect();
        Self::List(GcVec::new(vec))
    }
}

impl<K: Into<HashKey>, V: Into<RuntimeValue>> From<HashMap<K, V>> for RuntimeValue {
    fn from(value: HashMap<K, V>) -> Self {
        #[allow(clippy::mutable_key_type)]
        let map = value
            .into_iter()
            .map(|(k, v)| (k.into(), v.into().into()))
            .collect();

        Self::HashMap(RuntimeHashMap {
            map: Gc::new(Mutex::new(HashMapStore(map))),
        })
    }
}

impl<K: Into<HashKey>> From<HashSet<K>> for RuntimeValue {
    fn from(value: HashSet<K>) -> Self {
        #[allow(clippy::mutable_key_type)]
        let set = value.into_iter().map(|k| k.into()).collect();

        Self::HashSet(RuntimeHashSet {
            set: Gc::new(Mutex::new(HashSetStore(set))),
        })
    }
}

impl<T: Into<RuntimeValue>> From<Option<T>> for RuntimeValue {
    fn from(value: Option<T>) -> Self {
        match value {
            Some(v) => Self::Option(Some(ValueSlot::new(v.into()))),
            None => Self::Option(None),
        }
    }
}

impl<T: Into<RuntimeValue>, E: Into<RuntimeValue>> From<Result<T, E>> for RuntimeValue {
    fn from(value: Result<T, E>) -> Self {
        match value {
            Ok(v) => Self::Result(Ok(ValueSlot::new(v.into()))),
            Err(e) => Self::Result(Err(ValueSlot::new(e.into()))),
        }
    }
}

// TryFrom RuntimeValue

impl TryFrom<RuntimeValue> for i8 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Int(n) if n >= i8::MIN as isize && n <= i8::MAX as isize => Ok(n as i8),
            RuntimeValue::UInt(n) if n <= i8::MAX as usize => Ok(n as i8),
            RuntimeValue::Byte(n) if n <= i8::MAX as u8 => Ok(n as i8),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for i16 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Int(n) if n >= i16::MIN as isize && n <= i16::MAX as isize => {
                Ok(n as i16)
            }
            RuntimeValue::UInt(n) if n <= i16::MAX as usize => Ok(n as i16),
            RuntimeValue::Byte(n) => Ok(n as i16),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for i32 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Int(n) if n >= i32::MIN as isize && n <= i32::MAX as isize => {
                Ok(n as i32)
            }
            RuntimeValue::UInt(n) if n <= i32::MAX as usize => Ok(n as i32),
            RuntimeValue::Byte(n) => Ok(n as i32),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for isize {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Int(n) => Ok(n),
            RuntimeValue::UInt(n) if n <= isize::MAX as usize => Ok(n as isize),
            RuntimeValue::Byte(n) => Ok(n as isize),
            RuntimeValue::Float(f) => Ok(f as isize),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for i128 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Int(n) => Ok(n as i128),
            RuntimeValue::UInt(n) => Ok(n as i128),
            RuntimeValue::Byte(n) => Ok(n as i128),
            RuntimeValue::Float(f) => Ok(f as i128),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for u8 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Byte(n) => Ok(n),
            RuntimeValue::UInt(n) if n <= u8::MAX as usize => Ok(n as u8),
            RuntimeValue::Int(n) if n >= 0 && n <= u8::MAX as isize => Ok(n.cast_unsigned() as u8),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for u16 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Byte(n) => Ok(n as u16),
            RuntimeValue::UInt(n) if n <= u16::MAX as usize => Ok(n as u16),
            RuntimeValue::Int(n) if n >= 0 && n <= u16::MAX as isize => {
                Ok(n.cast_unsigned() as u16)
            }
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for u32 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Byte(n) => Ok(n as u32),
            RuntimeValue::UInt(n) if n <= u32::MAX as usize => Ok(n as u32),
            RuntimeValue::Int(n) if n >= 0 && n <= u32::MAX as isize => {
                Ok(n.cast_unsigned() as u32)
            }
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for usize {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::UInt(n) => Ok(n),
            RuntimeValue::Byte(n) => Ok(n as usize),
            RuntimeValue::Int(n) if n >= 0 => Ok(n.cast_unsigned()),
            RuntimeValue::Float(f) => Ok(f as usize),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for u128 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::UInt(n) => Ok(n as u128),
            RuntimeValue::Byte(n) => Ok(n as u128),
            RuntimeValue::Int(n) if n >= 0 => Ok(n.cast_unsigned() as u128),
            RuntimeValue::Float(f) => Ok(f as u128),
            _ => Err(RuntimeError::ExpectedIntFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for f32 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Float(f) => Ok(f as f32),
            RuntimeValue::Int(n) => Ok(n as f32),
            RuntimeValue::UInt(n) => Ok(n as f32),
            RuntimeValue::Byte(n) => Ok(n as f32),
            _ => Err(RuntimeError::ExpectedFloatFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for f64 {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Float(f) => Ok(f),
            RuntimeValue::Int(n) => Ok(n as f64),
            RuntimeValue::UInt(n) => Ok(n as f64),
            RuntimeValue::Byte(n) => Ok(n as f64),
            _ => Err(RuntimeError::ExpectedFloatFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for bool {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Bool(b) => Ok(b),
            _ => Err(RuntimeError::ExpectedBoolFound {
                found: Box::new(value),
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for char {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Char(c) => Ok(c),
            RuntimeValue::Byte(n) if n <= 0x7F => Ok(n as char),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Char,
            }),
        }
    }
}

impl TryFrom<RuntimeValue> for String {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Str(s) => Ok(s.to_string()),
            RuntimeValue::Char(c) => Ok(c.to_string()),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl<T: TryFrom<RuntimeValue, Error = RuntimeError>> TryFrom<RuntimeValue> for Vec<T> {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::List(vec) => vec
                .0
                .iter()
                .map(|v| T::try_from(RuntimeValue::from(v.clone())))
                .collect(),
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl<
    K: TryFrom<HashKey, Error = RuntimeError> + std::hash::Hash + Eq,
    V: TryFrom<RuntimeValue, Error = RuntimeError>,
> TryFrom<RuntimeValue> for HashMap<K, V>
{
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::HashMap(arc_map) => {
                let map = arc_map
                    .map
                    .lock()
                    .map_err(|_| RuntimeError::Io(String::from("hashmap lock poisoned")))?;

                map.iter()
                    .map(|(k, v)| {
                        Ok((
                            K::try_from(k.clone())?,
                            V::try_from(RuntimeValue::from(v.clone()))?,
                        ))
                    })
                    .collect()
            }
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl<K: TryFrom<HashKey, Error = RuntimeError> + std::hash::Hash + Eq> TryFrom<RuntimeValue>
    for HashSet<K>
{
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::HashSet(arc_set) => {
                let set = arc_set
                    .set
                    .lock()
                    .map_err(|_| RuntimeError::Io(String::from("hashset lock poisoned")))?;

                set.iter().cloned().map(|k| K::try_from(k)).collect()
            }
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl<T: TryFrom<RuntimeValue, Error = RuntimeError>> TryFrom<RuntimeValue> for Option<T> {
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Option(opt) => match opt {
                Some(gc_val) => Ok(Some(T::try_from(gc_val.get().clone())?)),
                None => Ok(None),
            },
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}

impl<T: TryFrom<RuntimeValue, Error = RuntimeError>, E: TryFrom<RuntimeValue, Error = RuntimeError>>
    TryFrom<RuntimeValue> for Result<T, E>
{
    type Error = RuntimeError;

    fn try_from(value: RuntimeValue) -> Result<Self, Self::Error> {
        match value {
            RuntimeValue::Result(res) => match res {
                Ok(gc_val) => Ok(Ok(T::try_from(gc_val.get().clone())?)),
                Err(gc_val) => Ok(Err(E::try_from(gc_val.get().clone())?)),
            },
            _ => Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Str,
            }),
        }
    }
}
