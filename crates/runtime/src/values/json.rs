use crate::{
    BIG_PRECISION,
    gc::gc_header_at,
    native::json::HostJsonValue,
    registry::{RuntimeFieldInfo, RuntimeTypeInfo, RuntimeTypeKind},
    values::{Value, ValueTag, aggregate::GcAggregate, big::alloc_big, enums::calibre_option_none},
};
use astro_float::BigFloat;
use calibre_backend::{
    json::{self, JsonBackend, JsonKind},
    tags::json_tag_name,
};
use serde_json::Value as JsonValue;

#[derive(Clone)]
pub struct RuntimeTypeRef {
    pub id: u64,
    pub info: RuntimeTypeInfo,
}

fn resolve_type_ref(type_name: &str) -> Option<RuntimeTypeRef> {
    let registered = RuntimeTypeInfo::parse_with_id(type_name);
    let parsed = RuntimeTypeInfo::parse(type_name);

    match (registered, parsed) {
        (Some((id, info)), _) if info.kind != RuntimeTypeKind::Other => {
            Some(RuntimeTypeRef { id, info })
        }
        (_, Some(info)) => Some(RuntimeTypeRef { id: 0, info }),
        (Some((id, info)), None) => Some(RuntimeTypeRef { id, info }),
        (None, None) => None,
    }
}

pub struct RuntimeJson;

impl JsonBackend for RuntimeJson {
    type Value = Value;
    type TypeInfo = RuntimeTypeRef;
    type MemberInfo = RuntimeFieldInfo;
    type Error = String;

    fn kind(info: &Self::TypeInfo) -> JsonKind {
        match info.info.kind {
            RuntimeTypeKind::Primitive => JsonKind::Primitive,
            RuntimeTypeKind::List => JsonKind::List,
            RuntimeTypeKind::Option => JsonKind::Option,
            RuntimeTypeKind::Result => JsonKind::Result,
            RuntimeTypeKind::Struct => JsonKind::Struct,
            RuntimeTypeKind::Enum | RuntimeTypeKind::ErrorSet => JsonKind::Enum,
            RuntimeTypeKind::Other => JsonKind::Other,
        }
    }

    fn info_name(info: &Self::TypeInfo) -> &str {
        &info.info.name
    }

    fn info_type_args(info: &Self::TypeInfo) -> Vec<Self::TypeInfo> {
        info.info
            .type_args
            .iter()
            .map(|arg| resolve_type_ref(&arg.name).unwrap_or(RuntimeTypeRef {
                id: 0,
                info: arg.clone(),
            }))
            .collect()
    }

    fn info_members(info: &Self::TypeInfo) -> &[Self::MemberInfo] {
        &info.info.members
    }

    fn member_name(member: &Self::MemberInfo) -> &str {
        &member.name
    }

    fn member_json_name(member: &Self::MemberInfo) -> Option<String> {
        json_tag_name(member.tags.iter().map(|tag| {
            (tag.name.as_str(), tag.args.as_slice())
        }))
    }

    fn member_has_payload(member: &Self::MemberInfo) -> bool {
        !member.type_name.is_empty()
    }

    fn member_info(&self, member: &Self::MemberInfo) -> Self::TypeInfo {
        resolve_type_ref(&member.type_name).unwrap_or(RuntimeTypeRef {
            id: 0,
            info: RuntimeTypeInfo::parse(&member.type_name).unwrap_or_else(|| {
                RuntimeTypeInfo::new(&member.type_name, RuntimeTypeKind::Other, Vec::new())
            }),
        })
    }

    fn member_default(&self, member: &Self::MemberInfo) -> Self::Value {
        Value::default_value(&member.type_name)
    }

    fn primitive(&self, json: &JsonValue, name: &str) -> Result<Self::Value, Self::Error> {
        Value::primitive_from_json(json, name)
    }

    fn dynamic(&self, json: &JsonValue) -> Result<Self::Value, Self::Error> {
        Ok(Value::json(json.clone()))
    }

    fn list(&self, items: Vec<Self::Value>) -> Self::Value {
        Value::list(items)
    }

    fn none(&self) -> Self::Value {
        Value::Option(calibre_option_none())
    }

    fn some(&self, value: Self::Value) -> Self::Value {
        Value::Option(value.some())
    }

    fn ok(&self, value: Self::Value) -> Self::Value {
        Value::Result(value.ok())
    }

    fn struct_value(
        &self,
        info: &Self::TypeInfo,
        fields: Vec<(&str, Self::Value)>,
    ) -> Self::Value {
        typed_aggregate(
            info.id,
            ValueTag::Struct,
            fields.into_iter().map(|(_, v)| v).collect(),
        )
    }

    fn enum_value(
        &self,
        info: &Self::TypeInfo,
        index: usize,
        payload: Option<Self::Value>,
    ) -> Self::Value {
        typed_aggregate(
            info.id,
            ValueTag::Enum,
            vec![Value::Int(index as i64), payload.unwrap_or(Value::Null)],
        )
    }
}

impl Value {
    pub fn from_json_named(json: &JsonValue, type_name: &str) -> Result<Value, String> {
        let Some(target) = resolve_type_ref(type_name) else {
            return Ok(Value::json(json.clone()));
        };

        json::from_json(&RuntimeJson, json, &target)
    }

    pub fn from_json(json: &JsonValue, id: u64, info: &RuntimeTypeInfo) -> Result<Value, String> {
        json::from_json(
            &RuntimeJson,
            json,
            &RuntimeTypeRef {
                id,
                info: info.clone(),
            },
        )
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
