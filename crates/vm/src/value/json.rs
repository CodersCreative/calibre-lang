use crate::{
    error::RuntimeError,
    value::{GcVec, RuntimeValue},
};
use serde_json::Value as JsonValue;
use ustr::Ustr;

pub(crate) fn json_dynamic(json: &JsonValue) -> Result<RuntimeValue, RuntimeError> {
    Ok(match json {
        JsonValue::Null => RuntimeValue::Null,
        JsonValue::Bool(b) => RuntimeValue::Bool(*b),
        JsonValue::Number(n) => {
            if let Some(i) = n.as_i64() {
                RuntimeValue::Int(i as isize)
            } else if let Some(u) = n.as_u64() {
                RuntimeValue::UInt(u as usize)
            } else if let Some(f) = n.as_f64() {
                RuntimeValue::Float(f)
            } else {
                return Err(RuntimeError::Json(format!("unsupported json number {n}")));
            }
        }
        JsonValue::String(s) => RuntimeValue::Str(Ustr::from(s.as_str())),
        JsonValue::Array(items) => RuntimeValue::List(GcVec::new(
            items
                .iter()
                .map(json_dynamic)
                .collect::<Result<Vec<_>, _>>()?,
        )),
        JsonValue::Object(map) => RuntimeValue::aggregate(
            None,
            map.iter()
                .map(|(key, value)| Ok((key.as_str(), json_dynamic(value)?)))
                .collect::<Result<Vec<_>, RuntimeError>>()?,
        ),
    })
}
