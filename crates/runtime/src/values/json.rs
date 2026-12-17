use crate::{
    BIG_PRECISION,
    gc::gc_header_at,
    native::json::HostJsonValue,
    registry::{RuntimeFieldInfo, RuntimeTypeInfo, RuntimeTypeKind},
    values::{Value, ValueTag, aggregate::GcAggregate, big::alloc_big, enums::calibre_option_none},
};
use astro_float::BigFloat;
use serde_json::Value as JsonValue;

impl Value {
    pub fn from_json(json: &JsonValue, id: u64, info: &RuntimeTypeInfo) -> Result<Value, String> {
        Ok(match info.kind {
            RuntimeTypeKind::Primitive => Self::primitive_from_json(json, &info.name)?,
            RuntimeTypeKind::List => {
                let JsonValue::Array(items) = json else {
                    return Err(format!("expected a json array, found {json}"));
                };

                let element = info.type_args.first();
                let mut out = Vec::with_capacity(items.len());

                for item in items {
                    let value = match element {
                        Some(element) => Value::from_json(item, 0, element)?,
                        None => Value::json(item.clone()),
                    };
                    out.push(value);
                }

                Value::list(out)
            }
            RuntimeTypeKind::Option => {
                if json.is_null() {
                    Value::Option(calibre_option_none())
                } else {
                    let inner = info.type_args.first();
                    let value = match inner {
                        Some(inner) => Value::from_json(json, 0, inner)?,
                        None => Value::json(json.clone()),
                    };
                    Value::Option(value.some())
                }
            }
            RuntimeTypeKind::Result => {
                let ok = info.type_args.first();
                let value = match ok {
                    Some(ok) => Value::from_json(json, 0, ok)?,
                    None => Value::json(json.clone()),
                };
                Value::Result(value.ok())
            }
            RuntimeTypeKind::Struct => Self::struct_from_json(json, id, info)?,
            RuntimeTypeKind::Enum | RuntimeTypeKind::ErrorSet => {
                Self::enum_from_json(json, id, info)?
            }
            _ => Value::json(json.clone()),
        })
    }

    pub fn primitive_from_json(json: &JsonValue, name: &str) -> Result<Value, String> {
        Ok(match name {
            "null" => Value::Null,
            "bool" => Value::Bool(
                json.as_bool()
                    .ok_or_else(|| format!("expected a bool, found {json}"))?,
            ),
            "int" => Value::Int(
                json.as_i64()
                    .ok_or_else(|| format!("expected an int, found {json}"))?,
            ),
            "uint" => Value::UInt(
                json.as_u64()
                    .ok_or_else(|| format!("expected a uint, found {json}"))?,
            ),
            "byte" => Value::Byte(
                u8::try_from(
                    json.as_u64()
                        .ok_or_else(|| format!("expected a byte, found {json}"))?,
                )
                .map_err(|_| format!("expected a byte, found {json}"))?,
            ),
            "float" => Value::Float(
                json.as_f64()
                    .ok_or_else(|| format!("expected a float, found {json}"))?,
            ),
            "big" => Value::Big(alloc_big(BigFloat::from_f64(
                json.as_f64()
                    .ok_or_else(|| format!("expected a big, found {json}"))?,
                BIG_PRECISION,
            ))),
            "char" => {
                let text = json
                    .as_str()
                    .ok_or_else(|| format!("expected a char, found {json}"))?;

                let mut chars = text.chars();

                match (chars.next(), chars.next()) {
                    (Some(c), None) => Value::Char(c as u32),
                    _ => return Err(format!("expected a single char, found {json}")),
                }
            }
            "str" => Value::string(
                json.as_str()
                    .ok_or_else(|| format!("expected a string, found {json}"))?,
            ),
            "host" => Value::json(json.clone()),
            _ => Value::json(json.clone()),
        })
    }

    pub fn to_json(&self) -> Option<JsonValue> {
        match self.clone().resolve_key() {
            Value::Host(host) if !host.is_null() => {
                HostJsonValue::from_ptr(host).map(|json| json.value.clone())
            }
            Value::Struct(agg) if !agg.is_null() => {
                let data = unsafe { &*agg }.data.as_slice();
                if let [Value::Host(host)] = data
                    && !host.is_null()
                {
                    HostJsonValue::from_ptr(*host).map(|json| json.value.clone())
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    pub fn struct_from_json(
        json: &JsonValue,
        id: u64,
        info: &RuntimeTypeInfo,
    ) -> Result<Value, String> {
        let JsonValue::Object(map) = json else {
            return Err(format!(
                "expected a json object for {}, found {json}",
                info.name
            ));
        };

        let mut fields = Vec::with_capacity(info.members.len());

        for member in info.members.iter() {
            let value = match member_json_lookup(map, member) {
                Some(child) => json_to_value_named(child, &member.type_name)?,
                None => Value::default_value(&member.type_name),
            };

            fields.push(value);
        }

        Ok(typed_aggregate(id, ValueTag::Struct, fields))
    }

    pub fn enum_from_json(
        json: &JsonValue,
        id: u64,
        info: &RuntimeTypeInfo,
    ) -> Result<Value, String> {
        let JsonValue::Object(map) = json else {
            return Err(format!(
                "expected a json object for {}, found {json}",
                info.name
            ));
        };

        let Some((key, payload)) = map.iter().next() else {
            return Err(format!("expected a json object for {}", info.name));
        };

        let member = info
            .members
            .iter()
            .position(|member| {
                member.tagged_json_name().as_deref() == Some(key.as_str())
                    || member.name == key.as_str()
            })
            .and_then(|index| info.members.get(index));

        let Some(member) = member else {
            return Err(format!("unknown variant \"{key}\" for {}", info.name));
        };

        let index = info
            .members
            .iter()
            .position(|m| std::ptr::eq(m, member))
            .unwrap_or(0);

        let payload = if member.type_name.is_empty() {
            Value::Null
        } else {
            json_to_value_named(payload, &member.type_name)?
        };

        Ok(typed_aggregate(
            id,
            ValueTag::Enum,
            vec![Value::Int(index as i64), payload],
        ))
    }
}

fn json_to_value_named(json: &JsonValue, type_name: &str) -> Result<Value, String> {
    let registered = RuntimeTypeInfo::parse_with_id(type_name);
    let parsed = RuntimeTypeInfo::parse(type_name);

    let (id, info) = match (registered, parsed) {
        (Some((id, info)), _) if info.kind != RuntimeTypeKind::Other => (id, info),
        (_, Some(info)) => (0, info),
        (Some(pair), None) => pair,
        (None, None) => return Ok(Value::json(json.clone())),
    };

    Value::from_json(json, id, &info)
}

fn member_json_lookup<'a>(
    map: &'a serde_json::Map<String, JsonValue>,
    member: &RuntimeFieldInfo,
) -> Option<&'a JsonValue> {
    match member.tagged_json_name() {
        Some(name) => map.get(&name).or_else(|| {
            (name != member.name)
                .then(|| map.get(&member.name))
                .flatten()
        }),
        None => None,
    }
}

fn typed_aggregate(id: u64, tag: ValueTag, fields: Vec<Value>) -> Value {
    let agg = GcAggregate::new(fields).alloc();

    if !agg.is_null() {
        crate::values::calibre_gc_set_type(agg as i64, id as i64, tag, std::ptr::null_mut());
    }

    match tag {
        ValueTag::Enum => Value::Enum(agg),
        _ => Value::Struct(agg),
    }
}

pub(crate) fn typed_struct_json(agg: *mut GcAggregate) -> Result<Option<JsonValue>, ()> {
    let Some(type_id) = gc_header_at(agg as usize).and_then(|header| unsafe { (*header).type_id })
    else {
        return Ok(None);
    };

    let Some(info) = RuntimeTypeInfo::get(type_id) else {
        return Ok(None);
    };

    let data = unsafe { &*agg }.data.as_slice();

    if info.members.is_empty() || info.members.len() != data.len() {
        return Ok(None);
    }

    let mut obj = serde_json::Map::new();
    for (member, field) in info.members.iter().zip(data.iter()) {
        if let Some(name) = member.tagged_json_name() {
            obj.insert(name, JsonValue::try_from(field.clone())?);
        }
    }

    Ok(Some(JsonValue::Object(obj)))
}
