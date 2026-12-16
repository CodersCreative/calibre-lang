use crate::{
    gc::gc_header_at,
    registry::{RuntimeFieldInfo, RuntimeTypeInfo, RuntimeTypeKind},
    values::{
        GcObject, Value, ValueTag, aggregate::GcAggregate, calibre_gc_set_type,
        enums::calibre_option_none, host::GcHost, string::GcString,
    },
};
use rustc_hash::FxHashMap;
use std::sync::LazyLock;
use std::{
    collections::hash_map::DefaultHasher,
    fmt::Debug,
    hash::{Hash, Hasher},
};
use wasm_sync::Mutex;

#[derive(Debug)]
pub struct HostReflectType {
    pub id: u64,
    pub info: RuntimeTypeInfo,
}

impl HostReflectType {
    pub fn new(id: u64, info: RuntimeTypeInfo) -> Self {
        HostReflectType { id, info }
    }

    pub fn alloc(self) -> *mut GcHost {
        GcHost::new(self).alloc()
    }

    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<HostReflectType>(ptr)
    }

    pub fn default_value(&self) -> Option<Value> {
        match self.info.kind {
            RuntimeTypeKind::Struct => Some(typed_aggregate(
                self.id,
                self.info
                    .members
                    .iter()
                    .map(|member| Value::default_value(&member.type_name))
                    .collect(),
            )),
            RuntimeTypeKind::List => Some(Value::list(Vec::new())),
            RuntimeTypeKind::Option => Some(Value::Option(calibre_option_none())),
            RuntimeTypeKind::Result => {
                let ok = self
                    .info
                    .type_args
                    .first()
                    .map(|arg| {
                        Self::new(0, arg.clone())
                            .default_value()
                            .unwrap_or(Value::Null)
                    })
                    .unwrap_or(Value::Null);
                Some(Value::Result(ok.ok()))
            }
            RuntimeTypeKind::Primitive => Some(match self.info.name.as_str() {
                "bool" => Value::Bool(false),
                "byte" => Value::Byte(0),
                "char" => Value::Char('\0' as u32),
                "float" => Value::Float(0.0),
                "int" => Value::Int(0),
                "uint" => Value::UInt(0),
                "str" => Value::string(""),
                _ => Value::Null,
            }),
            _ => None,
        }
    }
}

impl Hash for HostReflectType {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.id.hash(state);
        self.info.name.hash(state);
        self.info.kind.hash(state);

        for arg in &self.info.type_args {
            arg.name.hash(state);
            arg.kind.hash(state);
        }

        for member in &self.info.members {
            member.name.hash(state);
            member.type_name.hash(state);

            for tag in &member.tags {
                tag.name.hash(state);
                tag.args.hash(state);
            }
        }
    }
}

fn type_id_for(path: &str) -> u64 {
    let mut hasher = DefaultHasher::new();
    path.hash(&mut hasher);
    hasher.finish()
}

fn type_handle(id: u64, info: RuntimeTypeInfo) -> Value {
    reflect_struct(
        "std::reflect::Type",
        vec![Value::Host(HostReflectType::new(id, info).alloc())],
    )
}

fn member_type_handle(type_name: &str) -> Value {
    let (id, info) = RuntimeTypeInfo::parse_with_id(type_name).unwrap_or_else(|| {
        (
            0,
            RuntimeTypeInfo {
                name: type_name.to_string(),
                kind: RuntimeTypeKind::Other,
                members: Vec::new(),
                type_args: Vec::new(),
            },
        )
    });

    type_handle(id, info)
}

fn field_value(member: &RuntimeFieldInfo) -> Value {
    let tags = Value::list(member.tags.iter().map(Value::from).collect());

    reflect_struct(
        "std::reflect::Field",
        vec![
            Value::string(&member.name),
            member_type_handle(&member.type_name),
            Value::string(&member.type_name),
            tags,
        ],
    )
}

fn variant_value(member: &RuntimeFieldInfo) -> Value {
    let tags = Value::list(member.tags.iter().map(Value::from).collect());

    let payload_type = if member.type_name.is_empty() {
        "null"
    } else {
        member.type_name.as_str()
    };

    reflect_struct(
        "std::reflect::Variant",
        vec![
            Value::string(&member.name),
            member_type_handle(payload_type),
            Value::string(payload_type),
            tags,
        ],
    )
}

pub fn reflect_struct(path: &str, fields: Vec<Value>) -> Value {
    let agg = GcAggregate::new(fields).alloc();

    if !agg.is_null() {
        calibre_gc_set_type(
            agg as i64,
            type_id_for(path) as i64,
            ValueTag::Struct,
            std::ptr::null_mut(),
        );
    }

    Value::Struct(agg)
}

fn members_value(info: &RuntimeTypeInfo, variant: bool) -> Value {
    Value::list(
        info.members
            .iter()
            .map(|member| {
                if variant {
                    variant_value(member)
                } else {
                    field_value(member)
                }
            })
            .collect(),
    )
}

fn aggregate_and_type_id(value: &Value, payload: i64) -> Option<(*mut GcAggregate, u64)> {
    if let Some(typed) = value.get_aggregate_ptr_typed() {
        return Some(typed);
    }

    if let Value::Dynamic(dynamic) = value
        && let Some(header) = gc_header_at(*dynamic)
    {
        let type_id = unsafe { (*header).type_id }.unwrap_or(0);

        if let GcObject::Aggregate(agg) = unsafe { &mut (*header).inner } {
            if type_id == 0 && agg.data.len() == 1 {
                return agg.data[0].clone().resolve_key().get_aggregate_ptr_typed();
            }

            return Some((agg as *mut GcAggregate, type_id));
        }
    }

    let Some(header) = gc_header_at(payload as usize) else {
        if payload > 4096 {
            let inner = unsafe { (*(payload as *const Value)).clone() }.resolve_key();
            return inner.get_aggregate_ptr_typed();
        }

        return None;
    };

    let type_id = unsafe { (*header).type_id }.unwrap_or(0);

    match unsafe { &mut (*header).inner } {
        GcObject::Aggregate(agg) => {
            if type_id == 0 && agg.data.len() == 1 {
                return agg.data[0].clone().resolve_key().get_aggregate_ptr_typed();
            }

            Some((agg as *mut GcAggregate, type_id))
        }
        _ => None,
    }
}

fn enum_index(agg: *mut GcAggregate) -> Option<usize> {
    unsafe { (*agg).data.first() }.and_then(|value| match value {
        Value::Int(index) => usize::try_from(*index).ok(),
        Value::UInt(index) => usize::try_from(*index).ok(),
        _ => None,
    })
}

static REFLECT_DEFAULTS: LazyLock<Mutex<FxHashMap<u64, (usize, ValueTag)>>> =
    LazyLock::new(|| Mutex::new(FxHashMap::default()));

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_register_default(type_id: i64, function: i64, tag: ValueTag) {
    if type_id != 0
        && function != 0
        && let Ok(mut defaults) = REFLECT_DEFAULTS.lock()
    {
        defaults.insert(type_id as u64, (function as usize, tag));
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_of_value(tag: ValueTag, payload: i64) -> *mut GcHost {
    let value = Value::from_tag(tag, payload).resolve_key();
    let (id, info) = value.info();

    HostReflectType::new(id, info).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_named_value(name: *mut GcString) -> *mut GcAggregate {
    let Some(name) = GcString::get(name) else {
        return calibre_option_none();
    };

    match RuntimeTypeInfo::parse_with_id(name) {
        Some((id, info)) => Value::Host(HostReflectType::new(id, info).alloc()).some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_name_value(host: *mut GcHost) -> *mut GcString {
    let Some(value) = HostReflectType::from_ptr(host) else {
        return GcString::default().alloc();
    };

    GcString::from(&value.info.name).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_kind_value(host: *mut GcHost) -> *mut GcString {
    let Some(value) = HostReflectType::from_ptr(host) else {
        return GcString::default().alloc();
    };

    let kind = match value.info.kind {
        RuntimeTypeKind::Struct => "struct",
        RuntimeTypeKind::Enum => "enum",
        RuntimeTypeKind::ErrorSet => "error",
        RuntimeTypeKind::List => "list",
        RuntimeTypeKind::Option => "option",
        RuntimeTypeKind::Result => "result",
        RuntimeTypeKind::Primitive => "primitive",
        RuntimeTypeKind::Other => "other",
    };

    GcString::from(kind).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_fields_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(value) = HostReflectType::from_ptr(host) else {
        return calibre_option_none();
    };

    if value.info.kind != RuntimeTypeKind::Struct {
        return calibre_option_none();
    }

    members_value(&value.info, false).some()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_field_value(
    host: *mut GcHost,
    name: *mut GcString,
) -> *mut GcAggregate {
    let (Some(value), Some(name)) = (HostReflectType::from_ptr(host), GcString::get(name)) else {
        return calibre_option_none();
    };

    match value.info.members.iter().find(|member| member.name == name) {
        Some(member) => field_value(member).some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_variants_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(value) = HostReflectType::from_ptr(host) else {
        return calibre_option_none();
    };

    if !matches!(
        value.info.kind,
        RuntimeTypeKind::Enum | RuntimeTypeKind::ErrorSet
    ) {
        return calibre_option_none();
    }

    members_value(&value.info, true).some()
}

fn typed_aggregate(id: u64, fields: Vec<Value>) -> Value {
    let agg = GcAggregate::new(fields).alloc();

    if !agg.is_null() {
        calibre_gc_set_type(
            agg as i64,
            id as i64,
            ValueTag::Struct,
            std::ptr::null_mut(),
        );
    }

    Value::Struct(agg)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_type_new_value(host: *mut GcHost) -> *mut GcAggregate {
    let Some(value) = HostReflectType::from_ptr(host) else {
        return calibre_option_none();
    };

    let registered = REFLECT_DEFAULTS
        .lock()
        .ok()
        .and_then(|defaults| defaults.get(&value.id).copied());

    if let Some((function, tag)) = registered {
        let args = GcAggregate::new(Vec::new()).alloc();

        let function: extern "C" fn(i64, i64) -> i64 = unsafe { std::mem::transmute(function) };
        let payload = function(0, args as i64);
        let value = Value::from_tag(tag, payload);

        return value.dyn_value().some();
    }

    match HostReflectType::new(value.id, value.info.clone()).default_value() {
        Some(value) => value.dyn_value().some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_field_get_value(
    tag: ValueTag,
    payload: i64,
    name: *mut GcString,
) -> *mut GcAggregate {
    let (Some(name), true) = (GcString::get(name), payload != 0) else {
        return calibre_option_none();
    };

    let value = Value::from_tag(tag, payload).resolve_key();
    let Some((agg, _)) = aggregate_and_type_id(&value, payload) else {
        return calibre_option_none();
    };

    let index = GcAggregate::field_index(agg, name, usize::MAX);
    if index == usize::MAX {
        return calibre_option_none();
    }

    let Some(field) = (unsafe { (&(*agg).data).get(index).cloned() }) else {
        return calibre_option_none();
    };

    field.dyn_value().some()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_field_set_value(
    tag: ValueTag,
    payload: i64,
    name: *mut GcString,
    field_tag: ValueTag,
    field_payload: i64,
) -> bool {
    let (Some(name), true) = (GcString::get(name), payload != 0) else {
        return false;
    };

    let value = Value::from_tag(tag, payload).resolve_key();
    let Some((agg, _)) = aggregate_and_type_id(&value, payload) else {
        return false;
    };

    let index = GcAggregate::field_index(agg, name, usize::MAX);
    if index == usize::MAX {
        return false;
    }

    let field = Value::from_tag(field_tag, field_payload).resolve_key();

    unsafe {
        if let Some(slot) = (&mut (*agg).data).get_mut(index) {
            *slot = field;
            true
        } else {
            false
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_enum_variant_value(
    tag: ValueTag,
    payload: i64,
) -> *mut GcAggregate {
    let value = Value::from_tag(tag, payload).resolve_key();

    let Some(agg) = value.get_enum_ptr() else {
        return calibre_option_none();
    };

    let Some(type_id) = value.get_type_id() else {
        return calibre_option_none();
    };

    let Some(index) = enum_index(agg) else {
        return calibre_option_none();
    };

    let Some(info) = RuntimeTypeInfo::get(type_id) else {
        return calibre_option_none();
    };

    match info.members.get(index) {
        Some(member) => Value::string(&member.name).some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reflect_enum_payload_value(
    tag: ValueTag,
    payload: i64,
) -> *mut GcAggregate {
    let value = Value::from_tag(tag, payload).resolve_key();

    let Some(agg) = value.get_enum_ptr() else {
        return calibre_option_none();
    };

    let Some(field) = (unsafe { (&(*agg).data).get(1).cloned() }) else {
        return calibre_option_none();
    };

    field.dyn_value().some()
}
