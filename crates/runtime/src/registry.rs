use crate::{
    gc::{GcHeader, gc_header_at},
    native::reflect::reflect_struct,
    values::{Value, dyn_box_inner, string::GcString},
};
use rustc_hash::FxHashMap;
use std::sync::LazyLock;
use wasm_sync::Mutex;

#[derive(Clone, Copy, Debug, Hash, PartialEq, Eq)]
#[repr(u64)]
pub enum RuntimeTypeKind {
    Struct,
    Enum,
    ErrorSet,
    Other,
}

#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct RuntimeTag {
    pub name: String,
    pub args: Vec<String>,
}

impl<'a> From<&'a RuntimeTag> for Value {
    fn from(value: &'a RuntimeTag) -> Self {
        let args = Value::list(value.args.iter().map(Value::string).collect());

        reflect_struct("std::reflect::Tag", vec![Value::string(&value.name), args])
    }
}

#[derive(Clone, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub struct RuntimeFieldInfo {
    pub name: String,
    pub type_name: String,
    pub tags: Vec<RuntimeTag>,
}

#[derive(Clone, Debug)]
pub struct RuntimeTypeInfo {
    pub name: String,
    pub kind: RuntimeTypeKind,
    pub members: Vec<RuntimeFieldInfo>,
}

impl RuntimeTypeInfo {
    pub(crate) fn get(id: u64) -> Option<RuntimeTypeInfo> {
        with_registry(|registry| registry.get(&id).cloned())?
    }

    pub(crate) fn get_name(id: u64) -> Option<String> {
        Self::get(id).map(|info| info.name)
    }
}

static TYPE_REGISTRY: LazyLock<Mutex<FxHashMap<u64, RuntimeTypeInfo>>> =
    LazyLock::new(|| Mutex::new(FxHashMap::default()));

fn with_registry<T>(f: impl FnOnce(&mut FxHashMap<u64, RuntimeTypeInfo>) -> T) -> Option<T> {
    let mut registry = TYPE_REGISTRY.lock().ok()?;
    Some(f(&mut registry))
}

pub(crate) fn member_index(id: u64, name: &str) -> Option<usize> {
    with_registry(|registry| {
        registry
            .get(&id)
            .and_then(|info| info.members.iter().position(|member| member.name == name))
    })?
}

pub(crate) fn find_by_name(name: &str) -> Option<(u64, RuntimeTypeInfo)> {
    with_registry(|registry| {
        let mut exact = registry
            .iter()
            .filter(|(_, info)| info.name == name)
            .map(|(id, info)| (*id, info.clone()))
            .collect::<Vec<_>>();

        exact.sort_by(|a, b| a.1.name.cmp(&b.1.name));

        if let Some(found) = exact.into_iter().next() {
            return Some(found);
        }

        let mut matches = registry
            .iter()
            .filter(|(_, info)| info.name.rsplit("::").next() == Some(name))
            .map(|(id, info)| (*id, info.clone()))
            .collect::<Vec<_>>();

        matches.sort_by(|a, b| a.1.name.cmp(&b.1.name));

        if matches.len() == 1 {
            matches.pop()
        } else {
            None
        }
    })?
}

pub(crate) fn ensure_type_name(id: u64, name: String) {
    if id == 0 {
        return;
    }

    let _ = with_registry(|registry| {
        registry.entry(id).or_insert(RuntimeTypeInfo {
            name,
            kind: RuntimeTypeKind::Other,
            members: Vec::new(),
        });
    });
}

impl GcHeader {
    pub(crate) fn get_type_id<T>(ptr: *mut T) -> Option<u64> {
        let header = gc_header_at(ptr as usize)?;
        unsafe { (*header).type_id }
    }
}

impl Value {
    pub(crate) fn get_type_id(&self) -> Option<u64> {
        match self {
            Value::Struct(ptr) => GcHeader::get_type_id(*ptr),
            Value::Tuple(ptr) => GcHeader::get_type_id(*ptr),
            Value::Enum(ptr) => GcHeader::get_type_id(*ptr),
            Value::Result(ptr) => GcHeader::get_type_id(*ptr),
            Value::Option(ptr) => GcHeader::get_type_id(*ptr),
            Value::List(ptr) => GcHeader::get_type_id(*ptr),
            Value::Host(ptr) => GcHeader::get_type_id(*ptr),
            Value::Reader(ptr) => GcHeader::get_type_id(*ptr),
            Value::Dynamic(payload) => Self::get_dyn_type_id(*payload),
            _ => None,
        }
    }

    fn get_dyn_type_id(payload: usize) -> Option<u64> {
        if let Some(inner) = dyn_box_inner(payload) {
            return inner.get_type_id();
        }

        let header = gc_header_at(payload)?;
        unsafe { (*header).type_id }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_type_register(
    id: i64,
    name: *mut GcString,
    kind: RuntimeTypeKind,
    member_count: i64,
) -> i64 {
    if id == 0 || name.is_null() {
        return 0;
    }

    let name = unsafe { &*name }.data.clone();

    let members = vec![
        RuntimeFieldInfo {
            name: String::new(),
            type_name: String::new(),
            tags: Vec::new(),
        };
        member_count.max(0) as usize
    ];

    with_registry(|registry| {
        registry.insert(
            id as u64,
            RuntimeTypeInfo {
                name,
                kind,
                members,
            },
        );
    });

    id
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_type_register_member(
    id: i64,
    index: i64,
    name: *mut GcString,
    type_name: *mut GcString,
    tags_json: *mut GcString,
) {
    if id == 0 || index < 0 || name.is_null() {
        return;
    }

    let name = unsafe { &*name }.data.clone();

    let type_name = if type_name.is_null() {
        String::new()
    } else {
        unsafe { &*type_name }.data.clone()
    };

    let tags: Vec<RuntimeTag> = if tags_json.is_null() {
        Vec::new()
    } else {
        serde_json::from_str(unsafe { &*tags_json }.data.as_str()).unwrap_or_default()
    };

    let _ = with_registry(|registry| {
        if let Some(info) = registry.get_mut(&(id as u64))
            && let Some(member) = info.members.get_mut(index as usize)
        {
            *member = RuntimeFieldInfo {
                name,
                type_name,
                tags,
            };
        }
    });
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_is_type_id(payload: i64, type_id: i64) -> bool {
    if payload == 0 || type_id == 0 {
        return false;
    }

    Value::get_dyn_type_id(payload as usize) == Some(type_id as u64)
}
