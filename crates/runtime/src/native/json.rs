use crate::values::{
    Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none, host::GcHost,
    string::GcString,
};
use serde_json::Value as JsonValue;
use std::{
    fmt::{self, Debug},
    hash::{Hash, Hasher},
};

pub struct HostJsonValue {
    pub value: JsonValue,
}

unsafe impl Send for HostJsonValue {}
unsafe impl Sync for HostJsonValue {}

impl Debug for HostJsonValue {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "JsonValue : {}", self.value)
    }
}

impl Hash for HostJsonValue {
    fn hash<H: Hasher>(&self, state: &mut H) {
        serde_json::to_string(&self.value)
            .unwrap_or_default()
            .hash(state);
    }
}

impl HostJsonValue {
    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<HostJsonValue>(ptr)
    }

    pub fn from_ptr_mut(ptr: *mut GcHost) -> Option<&'static mut Self> {
        GcHost::downcast_mut::<HostJsonValue>(ptr)
    }
}

fn alloc_json(value: JsonValue) -> *mut GcHost {
    GcHost::new(HostJsonValue { value }).alloc()
}

impl Value {
    pub fn json(value: JsonValue) -> Self {
        Value::Host(alloc_json(value))
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_parse_value(text: *mut GcString) -> *mut GcAggregate {
    if text.is_null() {
        return Value::string("").err();
    }

    match serde_json::from_str::<JsonValue>(unsafe { &(*text).data }) {
        Ok(value) => Value::Host(alloc_json(value)).ok(),
        Err(e) => Value::string(e.to_string()).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_stringify_value(
    host: *mut GcHost,
    pretty: bool,
) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return Value::string("").err();
    };

    let text = if pretty {
        serde_json::to_string_pretty(&json.value)
    } else {
        serde_json::to_string(&json.value)
    };

    match text {
        Ok(text) => Value::string(text).ok(),
        Err(e) => Value::string(e.to_string()).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_kind_value(host: *mut GcHost) -> *mut GcString {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return GcString {
            data: "null".to_string(),
        }
        .alloc();
    };

    GcString {
        data: match &json.value {
            JsonValue::Null => "null",
            JsonValue::Bool(_) => "bool",
            JsonValue::Number(_) => "number",
            JsonValue::String(_) => "string",
            JsonValue::Array(_) => "array",
            JsonValue::Object(_) => "object",
        }
        .to_string(),
    }
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_get_value(
    host: *mut GcHost,
    key: *mut GcString,
) -> *mut GcAggregate {
    let (Some(json), true) = (HostJsonValue::from_ptr(host), !key.is_null()) else {
        return calibre_option_none();
    };

    let key = unsafe { &(*key).data };

    match &json.value {
        JsonValue::Object(map) => match map.get(key.as_str()) {
            Some(child) => Value::json(child.clone()).some(),
            None => calibre_option_none(),
        },
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_get_index_value(host: *mut GcHost, index: i64) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    match &json.value {
        JsonValue::Array(items) => match usize::try_from(index).ok().and_then(|i| items.get(i)) {
            Some(child) => Value::json(child.clone()).some(),
            None => calibre_option_none(),
        },
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_len_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    match &json.value {
        JsonValue::Array(items) => Value::Int(items.len() as i64).some(),
        JsonValue::Object(map) => Value::Int(map.len() as i64).some(),
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_as_bool_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    match &json.value {
        JsonValue::Bool(b) => Value::Bool(*b).some(),
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_as_number_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    match &json.value {
        JsonValue::Number(n) => match n.as_f64() {
            Some(f) => Value::Float(f).some(),
            None => calibre_option_none(),
        },
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_as_string_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    match &json.value {
        JsonValue::String(s) => Value::string(s.clone()).some(),
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_keys_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    match &json.value {
        JsonValue::Object(map) => {
            Value::list(map.keys().map(|k| Value::string(k.clone())).collect()).some()
        }
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_values_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(json) = HostJsonValue::from_ptr(host) else {
        return calibre_option_none();
    };

    let children: Vec<JsonValue> = match &json.value {
        JsonValue::Array(items) => items.clone(),
        JsonValue::Object(map) => map.values().cloned().collect(),
        _ => return calibre_option_none(),
    };

    Value::list(
        children
            .into_iter()
            .map(|v| Value::Host(alloc_json(v)))
            .collect(),
    )
    .some()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_value_from(tag: ValueTag, payload: i64) -> *mut GcAggregate {
    match JsonValue::try_from(Value::from_tag(tag, payload)) {
        Ok(value) => Value::Host(alloc_json(value)).ok(),
        Err(()) => Value::string("unsupported type for json conversion").err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_object_new() -> *mut GcHost {
    alloc_json(JsonValue::Object(serde_json::Map::new()))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_object_set(
    host: *mut GcHost,
    key: *mut GcString,
    value_tag: ValueTag,
    value_payload: i64,
) {
    let (Some(json), false) = (HostJsonValue::from_ptr_mut(host), key.is_null()) else {
        return;
    };

    let Ok(value) = JsonValue::try_from(Value::from_tag(value_tag, value_payload)) else {
        return;
    };

    if let JsonValue::Object(map) = &mut json.value {
        map.insert(unsafe { &*key }.data.clone(), value);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_array_new() -> *mut GcHost {
    alloc_json(JsonValue::Array(Vec::new()))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_array_push(
    host: *mut GcHost,
    value_tag: ValueTag,
    value_payload: i64,
) {
    let Some(json) = HostJsonValue::from_ptr_mut(host) else {
        return;
    };

    let Ok(value) = JsonValue::try_from(Value::from_tag(value_tag, value_payload)) else {
        return;
    };

    if let JsonValue::Array(items) = &mut json.value {
        items.push(value);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_json_array_set(
    host: *mut GcHost,
    index: i64,
    value_tag: ValueTag,
    value_payload: i64,
) {
    let Some(json) = HostJsonValue::from_ptr_mut(host) else {
        return;
    };

    let Ok(value) = JsonValue::try_from(Value::from_tag(value_tag, value_payload)) else {
        return;
    };

    let Ok(index) = usize::try_from(index) else {
        return;
    };

    if let JsonValue::Array(items) = &mut json.value {
        if index < items.len() {
            items[index] = value;
        } else if index == items.len() {
            items.push(value);
        }
    }
}
