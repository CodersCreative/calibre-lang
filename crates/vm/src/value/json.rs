use crate::{
    VM,
    error::RuntimeError,
    value::{BIG_PRECISION, GcVec, RuntimeValue, ValueSlot, json_tag_name},
};
use calibre_bytecode::{VMMemberInfo, VMTypeInfo, VMTypeKind};
use calibre_lir::MirDataType;
use serde_json::Value as JsonValue;
use ustr::Ustr;

impl RuntimeValue {
    pub(crate) fn from_json(
        env: &VM,
        json: &JsonValue,
        info: &VMTypeInfo,
    ) -> Result<RuntimeValue, RuntimeError> {
        match info.kind {
            VMTypeKind::Primitive => Self::primitive_from_json(json, &info.name),
            VMTypeKind::List => {
                let JsonValue::Array(items) = json else {
                    return Err(RuntimeError::Json(format!(
                        "expected a json array, found {json}"
                    )));
                };

                let element = info.type_args.first();

                let mut out = Vec::with_capacity(items.len());
                for item in items {
                    let value = match element {
                        Some(element) => Self::from_json(env, item, element)?,
                        None => json_dynamic(item)?,
                    };
                    out.push(value);
                }

                Ok(RuntimeValue::List(GcVec::new(out)))
            }
            VMTypeKind::Option => {
                if json.is_null() {
                    return Ok(RuntimeValue::Option(None));
                }

                let inner = info.type_args.first();
                let value = match inner {
                    Some(inner) => Self::from_json(env, json, inner)?,
                    None => json_dynamic(json)?,
                };

                Ok(RuntimeValue::Option(Some(ValueSlot::new(value))))
            }
            VMTypeKind::Result => {
                let ok = info.type_args.first();
                let value = match ok {
                    Some(ok) => Self::from_json(env, json, ok)?,
                    None => json_dynamic(json)?,
                };

                Ok(RuntimeValue::Result(Ok(ValueSlot::new(value))))
            }
            VMTypeKind::Struct => Self::struct_from_json(env, json, info),
            VMTypeKind::Enum | VMTypeKind::ErrorSet => Self::enum_from_json(env, json, info),
            _ => json_dynamic(json),
        }
    }

    pub fn primitive_from_json(json: &JsonValue, name: &str) -> Result<RuntimeValue, RuntimeError> {
        let value =
            match name {
                "null" => RuntimeValue::Null,
                "bool" => {
                    RuntimeValue::Bool(json.as_bool().ok_or_else(|| {
                        RuntimeError::Json(format!("expected a bool, found {json}"))
                    })?)
                }
                "int" => {
                    RuntimeValue::Int(json.as_i64().ok_or_else(|| {
                        RuntimeError::Json(format!("expected an int, found {json}"))
                    })? as isize)
                }
                "uint" => {
                    RuntimeValue::UInt(json.as_u64().ok_or_else(|| {
                        RuntimeError::Json(format!("expected a uint, found {json}"))
                    })? as usize)
                }
                "byte" => RuntimeValue::Byte(
                    u8::try_from(json.as_u64().ok_or_else(|| {
                        RuntimeError::Json(format!("expected a byte, found {json}"))
                    })?)
                    .map_err(|_| RuntimeError::Json(format!("expected a byte, found {json}")))?,
                ),
                "float" => RuntimeValue::Float(json.as_f64().ok_or_else(|| {
                    RuntimeError::Json(format!("expected a float, found {json}"))
                })?),
                "big" => RuntimeValue::Big(astro_float::BigFloat::from_f64(
                    json.as_f64().ok_or_else(|| {
                        RuntimeError::Json(format!("expected a big, found {json}"))
                    })?,
                    BIG_PRECISION,
                )),
                "char" => {
                    let text = json.as_str().ok_or_else(|| {
                        RuntimeError::Json(format!("expected a char, found {json}"))
                    })?;

                    let mut chars = text.chars();

                    match (chars.next(), chars.next()) {
                        (Some(c), None) => RuntimeValue::Char(c),
                        _ => {
                            return Err(RuntimeError::Json(format!(
                                "expected a single char, found {json}"
                            )));
                        }
                    }
                }
                "str" => RuntimeValue::Str(Ustr::from(json.as_str().ok_or_else(|| {
                    RuntimeError::Json(format!("expected a string, found {json}"))
                })?)),
                "host" => RuntimeValue::json(json.clone()),
                _ => return json_dynamic(json),
            };

        Ok(value)
    }

    pub fn struct_from_json(
        env: &VM,
        json: &JsonValue,
        info: &VMTypeInfo,
    ) -> Result<RuntimeValue, RuntimeError> {
        let JsonValue::Object(map) = json else {
            return Err(RuntimeError::Json(format!(
                "expected a json object for {}, found {json}",
                info.name
            )));
        };

        let mut fields = Vec::with_capacity(info.members.len());

        for member in info.members.iter() {
            let member_info = env.member_type_info(member);

            let value = match member_field(map, member) {
                Some(child) => RuntimeValue::from_json(env, child, &member_info)?,
                None => RuntimeValue::init(env, &member_info).unwrap_or(RuntimeValue::Null),
            };

            fields.push((member.name.as_str(), value));
        }

        Ok(RuntimeValue::aggregate(Some(info.type_key.clone()), fields))
    }

    pub fn enum_from_json(
        env: &VM,
        json: &JsonValue,
        info: &VMTypeInfo,
    ) -> Result<RuntimeValue, RuntimeError> {
        let JsonValue::Object(map) = json else {
            return Err(RuntimeError::Json(format!(
                "expected a json object for {}, found {json}",
                info.name
            )));
        };

        let Some((key, payload)) = map.iter().next() else {
            return Err(RuntimeError::Json(format!(
                "expected a json object for {}",
                info.name
            )));
        };

        let member = info
            .members
            .iter()
            .position(|member| {
                json_tag_name(member).as_deref() == Some(key.as_str())
                    || member.name == key.as_str()
            })
            .and_then(|index| info.members.get(index).map(|member| (index, member)));

        let Some((index, member)) = member else {
            return Err(RuntimeError::Json(format!(
                "unknown variant \"{key}\" for {}",
                info.name
            )));
        };

        let has_payload = member.data_type.is_some()
            || (!member.type_name.is_empty() && member.type_name != "null");

        let payload = if has_payload {
            let member_info = env.member_type_info(member);
            Some(ValueSlot::new(RuntimeValue::from_json(
                env,
                payload,
                &member_info,
            )?))
        } else {
            None
        };

        Ok(RuntimeValue::Enum(info.type_key.clone(), index, payload))
    }
}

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

fn member_field<'a>(
    map: &'a serde_json::Map<String, JsonValue>,
    member: &VMMemberInfo,
) -> Option<&'a JsonValue> {
    if let Some(name) = json_tag_name(member)
        && name != "skip"
        && let Some(value) = map.get(&name)
    {
        return Some(value);
    }

    map.get(&member.name)
}

pub(crate) fn target_type_info(env: &VM, data_type: &MirDataType) -> Option<VMTypeInfo> {
    match data_type.unwrap_all_muts() {
        MirDataType::Struct { identifier, .. } => {
            Some(env.registry.registered_type(identifier).unwrap_or_else(|| {
                VMTypeInfo::synthetic(
                    &identifier.to_string(),
                    VMTypeKind::Struct,
                    identifier.clone(),
                    Vec::new(),
                )
            }))
        }
        _ => None,
    }
}
