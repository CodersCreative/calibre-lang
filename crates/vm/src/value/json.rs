use crate::{
    VM,
    error::RuntimeError,
    value::{BIG_PRECISION, GcVec, RuntimeValue, ValueSlot},
};
use calibre_backend::{
    json::{self, JsonBackend, JsonKind},
    tags::json_tag_name,
};
use calibre_bytecode::{VMMemberInfo, VMTypeInfo, VMTypeKind};
use calibre_lir::MirDataType;
use serde_json::Value as JsonValue;
use ustr::Ustr;

impl JsonBackend for VM {
    type Value = RuntimeValue;
    type TypeInfo = VMTypeInfo;
    type MemberInfo = VMMemberInfo;
    type Error = RuntimeError;

    fn kind(info: &Self::TypeInfo) -> JsonKind {
        match info.kind {
            VMTypeKind::Primitive => JsonKind::Primitive,
            VMTypeKind::List => JsonKind::List,
            VMTypeKind::Option => JsonKind::Option,
            VMTypeKind::Result => JsonKind::Result,
            VMTypeKind::Struct => JsonKind::Struct,
            VMTypeKind::Enum | VMTypeKind::ErrorSet => JsonKind::Enum,
            VMTypeKind::Other => JsonKind::Other,
        }
    }

    fn info_name(info: &Self::TypeInfo) -> &str {
        &info.name
    }

    fn info_type_args(info: &Self::TypeInfo) -> Vec<Self::TypeInfo> {
        info.type_args.clone()
    }

    fn info_members(info: &Self::TypeInfo) -> &[Self::MemberInfo] {
        &info.members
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
        member.data_type.is_some()
            || (!member.type_name.is_empty() && member.type_name != "null")
    }

    fn member_info(&self, member: &Self::MemberInfo) -> Self::TypeInfo {
        self.member_type_info(member)
    }

    fn member_default(&self, member: &Self::MemberInfo) -> Self::Value {
        let info = self.member_type_info(member);
        RuntimeValue::init(self, &info).unwrap_or(RuntimeValue::Null)
    }

    fn primitive(&self, json: &JsonValue, name: &str) -> Result<Self::Value, Self::Error> {
        RuntimeValue::primitive_from_json(json, name)
    }

    fn dynamic(&self, json: &JsonValue) -> Result<Self::Value, Self::Error> {
        json_dynamic(json)
    }

    fn list(&self, items: Vec<Self::Value>) -> Self::Value {
        RuntimeValue::List(GcVec::new(items))
    }

    fn none(&self) -> Self::Value {
        RuntimeValue::Option(None)
    }

    fn some(&self, value: Self::Value) -> Self::Value {
        RuntimeValue::Option(Some(ValueSlot::new(value)))
    }

    fn ok(&self, value: Self::Value) -> Self::Value {
        RuntimeValue::Result(Ok(ValueSlot::new(value)))
    }

    fn struct_value(
        &self,
        info: &Self::TypeInfo,
        fields: Vec<(&str, Self::Value)>,
    ) -> Self::Value {
        RuntimeValue::aggregate(Some(info.type_key.clone()), fields)
    }

    fn enum_value(
        &self,
        info: &Self::TypeInfo,
        index: usize,
        payload: Option<Self::Value>,
    ) -> Self::Value {
        RuntimeValue::Enum(info.type_key.clone(), index, payload.map(ValueSlot::new))
    }
}

impl RuntimeValue {
    pub(crate) fn from_json(
        env: &VM,
        json: &JsonValue,
        info: &VMTypeInfo,
    ) -> Result<RuntimeValue, RuntimeError> {
        json::from_json(env, json, info)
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
