use crate::{
    gc::gc_header_at,
    registry::RuntimeTypeInfo,
    values::{Value, ValueTag, aggregate::GcAggregate},
};
use serde_json::Value as JsonValue;

pub(crate) fn typed_aggregate(id: u64, tag: ValueTag, fields: Vec<Value>) -> Value {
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
