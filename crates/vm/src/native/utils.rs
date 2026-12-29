use crate::value::host_lock;
use crate::{
    VM,
    error::RuntimeError,
    value::{
        GcVec, Host, RuntimeValue, ValueSlot,
        context::ContextState,
        hashable::{HashKey, RuntimeHashMap, RuntimeHashSet},
        spawn::{ChannelInner, CondInner, CondState, MutexInner, WaitGroupInner},
    },
};
use calibre_parser::{
    Span,
    ast::types::{ParserDataType, ParserInnerType},
};
use dumpster::sync::Gc;
use std::{collections::VecDeque, ops::Range};
use std::{
    sync::Arc,
    time::{SystemTime, UNIX_EPOCH},
};

pub fn now_unix_ms() -> u64 {
    SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0)
}

pub fn panic_message_arg(value: &RuntimeValue) -> String {
    match value {
        RuntimeValue::Str(s) => s.to_string(),
        other => format!("{other:?}"),
    }
}

#[inline]
pub fn expect_num_args(args: &[RuntimeValue], valid: &[usize]) -> Result<(), RuntimeError> {
    if valid.contains(&args.len()) {
        Ok(())
    } else {
        Err(RuntimeError::InvalidNativeFunctionCall(format!(
            "Native function called with incorrect arguments : expected {} arguments found {}",
            valid
                .iter()
                .map(|x| x.to_string())
                .collect::<Vec<_>>()
                .join(", "),
            args.len()
        )))
    }
}

#[inline]
pub fn pop_or_null(args: &mut Vec<RuntimeValue>) -> RuntimeValue {
    args.pop().unwrap_or(RuntimeValue::Null)
}

#[inline]
pub fn first_or_null(args: &mut Vec<RuntimeValue>) -> RuntimeValue {
    if args.is_empty() {
        return RuntimeValue::Null;
    }

    args.remove(0)
}

#[inline]
pub fn resolve_bool(env: &VM, value: RuntimeValue) -> Result<bool, RuntimeError> {
    let value = env.resolve_value(value)?;
    if let RuntimeValue::Bool(s) = value {
        Ok(s)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Bool,
        })
    }
}

#[inline]
pub fn resolve_str(env: &VM, value: RuntimeValue) -> Result<String, RuntimeError> {
    let value = env.resolve_value(value)?;
    if let RuntimeValue::Str(s) = value {
        Ok(s)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Str,
        })
    }
}

#[inline]
pub fn resolve_host(env: &VM, value: RuntimeValue) -> Result<Host, RuntimeError> {
    let value = env.resolve_value(value)?;
    if let RuntimeValue::Host(v) = value {
        Ok(v)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Host,
        })
    }
}

#[inline]
pub fn resolve_int(env: &VM, value: RuntimeValue) -> Result<isize, RuntimeError> {
    Ok(match env.resolve_value(value)? {
        RuntimeValue::Int(v) => v,
        RuntimeValue::Char(c) => c as isize,
        RuntimeValue::UInt(v) => v as isize,
        RuntimeValue::Byte(v) => v as isize,
        RuntimeValue::Float(v) => v as isize,
        v => return Err(RuntimeError::ExpectedIntFound { found: Box::new(v) }),
    })
}

#[inline]
pub fn resolve_uint(env: &VM, value: RuntimeValue) -> Result<usize, RuntimeError> {
    Ok(match env.resolve_value(value)? {
        RuntimeValue::Int(v) => v as usize,
        RuntimeValue::Char(c) => c as usize,
        RuntimeValue::UInt(v) => v,
        RuntimeValue::Byte(v) => v as usize,
        RuntimeValue::Float(v) => v as usize,
        v => return Err(RuntimeError::ExpectedIntFound { found: Box::new(v) }),
    })
}

#[inline]
pub fn resolve_float(env: &VM, value: RuntimeValue) -> Result<f64, RuntimeError> {
    Ok(match env.resolve_value(value)? {
        RuntimeValue::Int(v) => v as f64,
        RuntimeValue::Char(c) => c as i64 as f64,
        RuntimeValue::UInt(v) => v as f64,
        RuntimeValue::Byte(v) => v as f64,
        RuntimeValue::Float(v) => v,
        v => return Err(RuntimeError::ExpectedIntFound { found: Box::new(v) }),
    })
}

#[inline]
pub fn resolve_range(env: &VM, value: RuntimeValue) -> Result<Range<isize>, RuntimeError> {
    Ok(match env.resolve_value(value)? {
        RuntimeValue::Range(from, to) => {
            if to > from {
                from..to
            } else {
                (to + 1)..(from + 1)
            }
        }
        v => {
            return Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(v),
                target_type: ParserInnerType::Range,
            });
        }
    })
}

#[inline]
pub fn resolve_char(env: &VM, value: RuntimeValue) -> Result<char, RuntimeError> {
    let value = env.resolve_value(value)?;
    if let RuntimeValue::Char(v) = value {
        Ok(v)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Char,
        })
    }
}

// Async
#[inline]
pub fn resolve_channel(env: &VM, value: RuntimeValue) -> Result<Gc<ChannelInner>, RuntimeError> {
    let value = env.resolve_value(value)?;
    if let RuntimeValue::Channel(ch) = value {
        Ok(ch)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Struct(String::from("Channel")),
        })
    }
}

#[inline]
pub fn resolve_waitgroup(
    env: &VM,
    value: RuntimeValue,
) -> Result<Arc<WaitGroupInner>, RuntimeError> {
    let value = env.resolve_value(value)?;
    match value {
        RuntimeValue::WaitGroup(wg) => Ok(wg),
        RuntimeValue::Task(task) => Ok(task.wait_group.clone()),
        _ => Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Struct(String::from("WaitGroup")),
        }),
    }
}

#[inline]
pub fn resolve_context(env: &VM, value: RuntimeValue) -> Result<Arc<ContextState>, RuntimeError> {
    let value = env.resolve_value(value)?;

    if let RuntimeValue::Host(ref host) = value {
        let guard = host_lock(host).map_err(|e| RuntimeError::Io(e.to_string()))?;

        if let Some(inner) = guard
            .as_any()
            .downcast_ref::<crate::value::context::ContextInner>()
        {
            return Ok(inner.state.clone());
        }
    }

    Err(RuntimeError::UnexpectedTypeInConversion {
        value: Box::new(value),
        target_type: ParserInnerType::Host,
    })
}

#[inline]
pub fn resolve_cond(env: &VM, value: RuntimeValue) -> Result<Arc<CondState>, RuntimeError> {
    let value = env.resolve_value(value)?;

    if let RuntimeValue::Host(ref host) = value {
        let guard = host_lock(host).map_err(|e| RuntimeError::Io(e.to_string()))?;

        if let Some(inner) = guard.as_any().downcast_ref::<CondInner>() {
            return Ok(inner.state.clone());
        }
    }

    Err(RuntimeError::UnexpectedTypeInConversion {
        value: Box::new(value),
        target_type: ParserInnerType::Host,
    })
}

#[inline]
pub fn resolve_mutex(env: &VM, value: RuntimeValue) -> Result<Gc<MutexInner>, RuntimeError> {
    let value = env.resolve_value(value)?;
    if let RuntimeValue::Mutex(mutex) = value {
        Ok(mutex)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value),
            target_type: ParserInnerType::Struct(String::from("Mutex")),
        })
    }
}

// Collections

#[inline]
pub fn resolve_list(env: &mut VM, value: RuntimeValue) -> Result<GcVec, RuntimeError> {
    let resolved = env.resolve_value(value)?;
    if let RuntimeValue::List(lst) = resolved {
        Ok(lst)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(resolved),
            target_type: ParserInnerType::List(Box::new(ParserDataType::auto(Span::default()))),
        })
    }
}

#[inline]
pub fn update_list_mut<'a, T, F>(
    env: &'a mut VM,
    value: &'a mut RuntimeValue,
    func: F,
) -> Result<T, RuntimeError>
where
    F: FnOnce(&mut VecDeque<ValueSlot>) -> Result<T, RuntimeError>,
{
    env.update_value(value, |value| match value {
        RuntimeValue::List(x) => func(x),
        value => Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(value.clone()),
            target_type: ParserInnerType::List(Box::new(ParserDataType::auto(Span::default()))),
        }),
    })
}

pub fn resolve_hash_key(env: &VM, value: RuntimeValue) -> Result<HashKey, RuntimeError> {
    let resolved = env.resolve_value(value)?;
    HashKey::try_from(resolved)
}

pub fn resolve_hash_key_ref(env: &VM, value: &RuntimeValue) -> Result<HashKey, RuntimeError> {
    let resolved = env.resolve_value_from_ref(value)?;
    HashKey::try_from(resolved)
}

#[inline]
pub fn resolve_hashmap(env: &mut VM, value: RuntimeValue) -> Result<RuntimeHashMap, RuntimeError> {
    let resolved = env.resolve_value(value)?;
    if let RuntimeValue::HashMap(map) = resolved {
        Ok(map)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(resolved),
            target_type: ParserInnerType::Str,
        })
    }
}

#[inline]
pub fn resolve_hashset(env: &mut VM, value: RuntimeValue) -> Result<RuntimeHashSet, RuntimeError> {
    let resolved = env.resolve_value(value)?;
    if let RuntimeValue::HashSet(set) = resolved {
        Ok(set)
    } else {
        Err(RuntimeError::UnexpectedTypeInConversion {
            value: Box::new(resolved),
            target_type: ParserInnerType::Str,
        })
    }
}
