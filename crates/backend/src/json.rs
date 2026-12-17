use serde_json::Value as JsonValue;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum JsonKind {
    Primitive,
    List,
    Option,
    Result,
    Struct,
    Enum,
    Other,
}

pub trait JsonBackend {
    type Value;
    type TypeInfo;
    type MemberInfo;
    type Error: From<String>;

    fn kind(info: &Self::TypeInfo) -> JsonKind;

    fn info_name(info: &Self::TypeInfo) -> &str;
    fn info_type_args(info: &Self::TypeInfo) -> Vec<Self::TypeInfo>;
    fn info_members(info: &Self::TypeInfo) -> &[Self::MemberInfo];

    fn member_name(member: &Self::MemberInfo) -> &str;
    fn member_json_name(member: &Self::MemberInfo) -> Option<String>;
    fn member_has_payload(member: &Self::MemberInfo) -> bool;
    fn member_info(&self, member: &Self::MemberInfo) -> Self::TypeInfo;
    fn member_default(&self, member: &Self::MemberInfo) -> Self::Value;

    fn primitive(&self, json: &JsonValue, name: &str) -> Result<Self::Value, Self::Error>;
    fn dynamic(&self, json: &JsonValue) -> Result<Self::Value, Self::Error>;
    fn list(&self, items: Vec<Self::Value>) -> Self::Value;
    fn none(&self) -> Self::Value;
    fn some(&self, value: Self::Value) -> Self::Value;
    fn ok(&self, value: Self::Value) -> Self::Value;
    
    fn struct_value(
        &self,
        info: &Self::TypeInfo,
        fields: Vec<(&str, Self::Value)>,
    ) -> Self::Value;

    fn enum_value(
        &self,
        info: &Self::TypeInfo,
        index: usize,
        payload: Option<Self::Value>,
    ) -> Self::Value;
}

fn err<B: JsonBackend>(message: impl ToString) -> B::Error {
    B::Error::from(message.to_string())
}

pub fn member_lookup<'a>(
    map: &'a serde_json::Map<String, JsonValue>,
    json_name: Option<&str>,
    member_name: &str,
) -> Option<&'a JsonValue> {
    if let Some(name) = json_name
        && name != "skip"
        && let Some(value) = map.get(name)
    {
        return Some(value);
    }

    map.get(member_name)
}

pub fn variant_index<B: JsonBackend>(
    info: &B::TypeInfo,
    key: &str,
) -> Option<usize> {
    B::info_members(info).iter().position(|member| {
        B::member_json_name(member).as_deref() == Some(key) || B::member_name(member) == key
    })
}

fn struct_from_json<B: JsonBackend>(
    backend: &B,
    json: &JsonValue,
    info: &B::TypeInfo,
) -> Result<B::Value, B::Error> {
    let JsonValue::Object(map) = json else {
        return Err(err::<B>(format!(
            "expected a json object for {}, found {json}",
            B::info_name(info)
        )));
    };

    let mut fields = Vec::with_capacity(B::info_members(info).len());

    for member in B::info_members(info) {
        let member_info = backend.member_info(member);

        let value = match member_lookup(
            map,
            B::member_json_name(member).as_deref(),
            B::member_name(member),
        ) {
            Some(child) => from_json(backend, child, &member_info)?,
            None => backend.member_default(member),
        };

        fields.push((B::member_name(member), value));
    }

    Ok(backend.struct_value(info, fields))
}

fn enum_from_json<B: JsonBackend>(
    backend: &B,
    json: &JsonValue,
    info: &B::TypeInfo,
) -> Result<B::Value, B::Error> {
    let JsonValue::Object(map) = json else {
        return Err(err::<B>(format!(
            "expected a json object for {}, found {json}",
            B::info_name(info)
        )));
    };

    let Some((key, payload)) = map.iter().next() else {
        return Err(err::<B>(format!(
            "expected a json object for {}",
            B::info_name(info)
        )));
    };

    let Some(index) = variant_index::<B>(info, key) else {
        return Err(err::<B>(format!(
            "unknown variant \"{key}\" for {}",
            B::info_name(info)
        )));
    };

    let member = &B::info_members(info)[index];

    let payload = if B::member_has_payload(member) {
        let member_info = backend.member_info(member);
        Some(from_json(backend, payload, &member_info)?)
    } else {
        None
    };

    Ok(backend.enum_value(info, index, payload))
}

pub fn from_json<B: JsonBackend>(
    backend: &B,
    json: &JsonValue,
    info: &B::TypeInfo,
) -> Result<B::Value, B::Error> {
    Ok(match B::kind(info) {
        JsonKind::Primitive => backend.primitive(json, B::info_name(info))?,
        JsonKind::List => {
            let JsonValue::Array(items) = json else {
                return Err(err::<B>(format!("expected a json array, found {json}")));
            };

            let args = B::info_type_args(info);
            let element = args.first();
            let mut out = Vec::with_capacity(items.len());

            for item in items {
                let value = match element {
                    Some(element) => from_json(backend, item, element)?,
                    None => backend.dynamic(item)?,
                };
                out.push(value);
            }

            backend.list(out)
        }
        JsonKind::Option => {
            if json.is_null() {
                backend.none()
            } else {
                let args = B::info_type_args(info);
                let inner = args.first();
                let value = match inner {
                    Some(inner) => from_json(backend, json, inner)?,
                    None => backend.dynamic(json)?,
                };
                backend.some(value)
            }
        }
        JsonKind::Result => {
            let args = B::info_type_args(info);
            let ok = args.first();
            let value = match ok {
                Some(ok) => from_json(backend, json, ok)?,
                None => backend.dynamic(json)?,
            };
            backend.ok(value)
        }
        JsonKind::Struct => struct_from_json(backend, json, info)?,
        JsonKind::Enum => enum_from_json(backend, json, info)?,
        JsonKind::Other => backend.dynamic(json)?,
    })
}
