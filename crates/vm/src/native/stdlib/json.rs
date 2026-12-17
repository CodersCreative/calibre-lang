use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{
            expect_num_args, pop_or_null, resolve_bool, resolve_host, resolve_int, resolve_str,
        },
    },
    value::{GcVec, RuntimeValue, ValueSlot, json::json_dynamic},
};
use serde_json::Value as JsonValue;
use std::hash::{Hash, Hasher};
use ustr::Ustr;

#[derive(Debug)]
pub struct JsonHost {
    pub value: JsonValue,
}

impl Hash for JsonHost {
    fn hash<H: Hasher>(&self, state: &mut H) {
        serde_json::to_string(&self.value)
            .unwrap_or_default()
            .hash(state);
    }
}

fn resolve_json(env: &VM, value: RuntimeValue) -> Result<JsonValue, RuntimeError> {
    let host = resolve_host(env, value)?;
    let guard = host.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;
    Ok(guard
        .as_any()
        .downcast_ref::<JsonHost>()
        .ok_or_else(|| RuntimeError::unsupported(RuntimeValue::Null))?
        .value
        .clone())
}

pub struct JsonParseValue;

impl NativeFunction for JsonParseValue {
    fn name(&self) -> String {
        String::from("json.parse_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let text = resolve_str(env, pop_or_null(&mut args))?;

        match serde_json::from_str::<JsonValue>(text.as_str()) {
            Ok(value) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::json(value),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct JsonStringifyValue;

impl NativeFunction for JsonStringifyValue {
    fn name(&self) -> String {
        String::from("json.stringify_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let pretty = resolve_bool(env, pop_or_null(&mut args))?;
        let value = resolve_json(env, pop_or_null(&mut args))?;

        let text = if pretty {
            serde_json::to_string_pretty(&value)
        } else {
            serde_json::to_string(&value)
        };

        match text {
            Ok(text) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(RuntimeValue::Str(
                Ustr::from(&text),
            ))))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

pub struct JsonKindValue;

impl NativeFunction for JsonKindValue {
    fn name(&self) -> String {
        String::from("json.kind_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Str(Ustr::from(match value {
            JsonValue::Null => "null",
            JsonValue::Bool(_) => "bool",
            JsonValue::Number(_) => "number",
            JsonValue::String(_) => "string",
            JsonValue::Array(_) => "array",
            JsonValue::Object(_) => "object",
        })))
    }
}

pub struct JsonGetValue;

impl NativeFunction for JsonGetValue {
    fn name(&self) -> String {
        String::from("json.get_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let key = resolve_str(env, pop_or_null(&mut args))?;
        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::Object(map) => match map.get(key.as_str()) {
                Some(child) => RuntimeValue::json(child.clone()).some(),
                None => RuntimeValue::Option(None),
            },
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonGetIndexValue;

impl NativeFunction for JsonGetIndexValue {
    fn name(&self) -> String {
        String::from("json.get_index_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let index = resolve_int(env, pop_or_null(&mut args))?;
        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::Array(items) => match usize::try_from(index).ok().and_then(|i| items.get(i))
            {
                Some(child) => RuntimeValue::json(child.clone()).some(),
                None => RuntimeValue::Option(None),
            },
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonLenValue;

impl NativeFunction for JsonLenValue {
    fn name(&self) -> String {
        String::from("json.len_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::Array(items) => RuntimeValue::Option(Some(ValueSlot::new(
                RuntimeValue::Int(items.len() as isize),
            ))),
            JsonValue::Object(map) => {
                RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::Int(map.len() as isize))))
            }
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonAsBoolValue;

impl NativeFunction for JsonAsBoolValue {
    fn name(&self) -> String {
        String::from("json.as_bool_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::Bool(b) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::Bool(b)))),
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonAsNumberValue;

impl NativeFunction for JsonAsNumberValue {
    fn name(&self) -> String {
        String::from("json.as_number_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::Number(n) => match n.as_f64() {
                Some(f) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::Float(f)))),
                None => RuntimeValue::Option(None),
            },
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonAsStringValue;

impl NativeFunction for JsonAsStringValue {
    fn name(&self) -> String {
        String::from("json.as_string_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::String(s) => {
                RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::Str(Ustr::from(&s)))))
            }
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonKeysValue;

impl NativeFunction for JsonKeysValue {
    fn name(&self) -> String {
        String::from("json.keys_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        Ok(match value {
            JsonValue::Object(map) => {
                RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::List(GcVec::new(
                    map.keys()
                        .map(|k| RuntimeValue::Str(Ustr::from(k)))
                        .collect(),
                )))))
            }
            _ => RuntimeValue::Option(None),
        })
    }
}

pub struct JsonValueFrom;

impl NativeFunction for JsonValueFrom {
    fn name(&self) -> String {
        String::from("json.value_from")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = pop_or_null(&mut args);

        match value.to_json(env) {
            Ok(json) => Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                RuntimeValue::json(json),
            )))),
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

fn with_json_mut<R>(
    env: &VM,
    value: RuntimeValue,
    f: impl FnOnce(&mut JsonValue) -> Result<R, RuntimeError>,
) -> Result<R, RuntimeError> {
    let host = resolve_host(env, value)?;
    let mut guard = host.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;
    let json = guard
        .as_any_mut()
        .downcast_mut::<JsonHost>()
        .ok_or_else(|| RuntimeError::unsupported(RuntimeValue::Null))?;
    f(&mut json.value)
}

pub struct JsonObjectNew;

impl NativeFunction for JsonObjectNew {
    fn name(&self) -> String {
        String::from("json.object_new")
    }

    fn run(&self, _env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[0])?;

        Ok(RuntimeValue::json(
            JsonValue::Object(serde_json::Map::new()),
        ))
    }
}

pub struct JsonObjectSet;

impl NativeFunction for JsonObjectSet {
    fn name(&self) -> String {
        String::from("json.object_set")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;
        let key = resolve_str(env, pop_or_null(&mut args))?;

        with_json_mut(env, pop_or_null(&mut args), |json| match json {
            JsonValue::Object(map) => {
                map.insert(key.to_string(), value);
                Ok(())
            }
            _ => Err(RuntimeError::unsupported(RuntimeValue::Null)),
        })?;

        Ok(RuntimeValue::Null)
    }
}

pub struct JsonArrayNew;

impl NativeFunction for JsonArrayNew {
    fn name(&self) -> String {
        String::from("json.array_new")
    }

    fn run(&self, _env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[0])?;

        Ok(RuntimeValue::json(JsonValue::Array(Vec::new())))
    }
}

pub struct JsonArrayPush;

impl NativeFunction for JsonArrayPush {
    fn name(&self) -> String {
        String::from("json.array_push")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        with_json_mut(env, pop_or_null(&mut args), |json| match json {
            JsonValue::Array(items) => {
                items.push(value);
                Ok(())
            }
            _ => Err(RuntimeError::unsupported(RuntimeValue::Null)),
        })?;

        Ok(RuntimeValue::Null)
    }
}

pub struct JsonArraySet;

impl NativeFunction for JsonArraySet {
    fn name(&self) -> String {
        String::from("json.array_set")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;
        let index = resolve_int(env, pop_or_null(&mut args))?;

        with_json_mut(env, pop_or_null(&mut args), |json| match json {
            JsonValue::Array(items) => {
                let Ok(index) = usize::try_from(index) else {
                    return Err(RuntimeError::unsupported(RuntimeValue::Null));
                };
                if index < items.len() {
                    items[index] = value;
                } else if index == items.len() {
                    items.push(value);
                } else {
                    return Err(RuntimeError::unsupported(RuntimeValue::Null));
                }
                Ok(())
            }
            _ => Err(RuntimeError::unsupported(RuntimeValue::Null)),
        })?;

        Ok(RuntimeValue::Null)
    }
}

pub struct JsonAsValue;

impl NativeFunction for JsonAsValue {
    fn name(&self) -> String {
        String::from("json.as_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let host = resolve_host(env, pop_or_null(&mut args))?;
        let guard = host.lock().map_err(|e| RuntimeError::Io(e.to_string()))?;
        let json = guard
            .as_any()
            .downcast_ref::<JsonHost>()
            .ok_or_else(|| RuntimeError::unsupported(RuntimeValue::Null))?;

        json_dynamic(&json.value)
    }
}

pub struct JsonValuesValue;

impl NativeFunction for JsonValuesValue {
    fn name(&self) -> String {
        String::from("json.values_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = resolve_json(env, pop_or_null(&mut args))?;

        let children: Vec<JsonValue> = match &value {
            JsonValue::Array(items) => items.clone(),
            JsonValue::Object(map) => map.values().cloned().collect(),
            _ => return Ok(RuntimeValue::Option(None)),
        };

        Ok(RuntimeValue::Option(Some(ValueSlot::new(
            RuntimeValue::List(GcVec::new(
                children.into_iter().map(RuntimeValue::json).collect(),
            )),
        ))))
    }
}
