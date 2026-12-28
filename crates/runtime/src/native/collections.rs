use crate::values::{
    Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none, host::GcHost, list::GcList,
};
use rustc_hash::{FxHashMap, FxHashSet};
use std::{
    fmt::{self, Debug},
    hash::{Hash, Hasher},
};

pub struct HostHashMap {
    pub(crate) map: FxHashMap<Value, Value>,
}

unsafe impl Send for HostHashMap {}
unsafe impl Sync for HostHashMap {}

impl Debug for HostHashMap {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("HashMapState")
    }
}

impl Hash for HostHashMap {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

impl HostHashMap {
    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static mut Self> {
        GcHost::downcast_mut::<HostHashMap>(ptr)
    }

    pub(crate) fn gc_refs(&self) -> Vec<Value> {
        self.map.keys().chain(self.map.values()).cloned().collect()
    }
}

pub struct HostHashSet {
    set: FxHashSet<Value>,
}

unsafe impl Send for HostHashSet {}
unsafe impl Sync for HostHashSet {}

impl Debug for HostHashSet {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("HashSetState")
    }
}

impl Hash for HostHashSet {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

impl HostHashSet {
    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static mut Self> {
        GcHost::downcast_mut::<HostHashSet>(ptr)
    }

    pub(crate) fn gc_refs(&self) -> Vec<Value> {
        self.set.iter().cloned().collect()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_new(entries: *mut GcList) -> *mut GcHost {
    let mut map = FxHashMap::default();

    if !entries.is_null() {
        for item in unsafe { &(*entries).data }.iter() {
            if let Value::Tuple(tuple) = item {
                let tuple = unsafe { &(**tuple).data };

                if let Some(key) = tuple.first().cloned()
                    && let Some(value) = tuple.get(1).cloned()
                {
                    map.insert(key, value);
                }
            }
        }
    }

    GcHost::new(HostHashMap { map }).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_set(
    host: *mut GcHost,
    key_tag: ValueTag,
    key_payload: i64,
    value_tag: ValueTag,
    value_payload: i64,
) {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return;
    };

    let key = Value::from_tag(key_tag, key_payload);
    let value = Value::from_tag(value_tag, value_payload);

    map.map.insert(key, value);
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_get(
    host: *mut GcHost,
    key_tag: ValueTag,
    key_payload: i64,
) -> *mut GcAggregate {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return calibre_option_none();
    };

    let key = Value::from_tag(key_tag, key_payload);

    let value = map.map.get(&key).cloned();

    match value {
        Some(value) => value.some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_remove(
    host: *mut GcHost,
    key_tag: ValueTag,
    key_payload: i64,
) -> *mut GcAggregate {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return calibre_option_none();
    };

    let key = Value::from_tag(key_tag, key_payload);

    let removed = map.map.remove(&key);

    match removed {
        Some(value) => value.some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_contains(
    host: *mut GcHost,
    key_tag: ValueTag,
    key_payload: i64,
) -> bool {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return false;
    };

    let key = Value::from_tag(key_tag, key_payload);

    map.map.contains_key(&key)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_len(host: *mut GcHost) -> i64 {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return 0;
    };

    map.map.len() as i64
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_keys(host: *mut GcHost) -> *mut GcList {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return GcList::default().alloc();
    };

    let out = map.map.keys().cloned().collect();

    GcList { data: out }.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_values(host: *mut GcHost) -> *mut GcList {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return GcList::default().alloc();
    };

    let out = map.map.values().cloned().collect();

    GcList { data: out }.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_entries(host: *mut GcHost) -> *mut GcList {
    let Some(map) = HostHashMap::from_ptr(host) else {
        return GcList::default().alloc();
    };

    let out = map
        .map
        .clone()
        .into_iter()
        .map(|(key, value)| Value::Tuple(GcAggregate::new(vec![key, value]).alloc()))
        .collect();

    GcList { data: out }.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashmap_clear(host: *mut GcHost) {
    if let Some(map) = HostHashMap::from_ptr(host) {
        map.map.clear();
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_new(list: *mut GcList) -> *mut GcHost {
    let set: FxHashSet<Value> = unsafe { &(*list).data }.iter().cloned().collect();

    GcHost::new(HostHashSet { set }).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_add(host: *mut GcHost, tag: ValueTag, payload: i64) -> bool {
    let Some(set) = HostHashSet::from_ptr(host) else {
        return false;
    };

    let key = Value::from_tag(tag, payload);

    set.set.insert(key)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_remove(host: *mut GcHost, tag: ValueTag, payload: i64) -> bool {
    let Some(set) = HostHashSet::from_ptr(host) else {
        return false;
    };

    let key = Value::from_tag(tag, payload);

    set.set.remove(&key)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_contains(host: *mut GcHost, tag: ValueTag, payload: i64) -> bool {
    let Some(set) = HostHashSet::from_ptr(host) else {
        return false;
    };

    let key = Value::from_tag(tag, payload);

    set.set.contains(&key)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_len(host: *mut GcHost) -> i64 {
    let Some(set) = HostHashSet::from_ptr(host) else {
        return 0;
    };

    set.set.len() as i64
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_values(host: *mut GcHost) -> *mut GcList {
    let Some(set) = HostHashSet::from_ptr(host) else {
        return GcList::default().alloc();
    };

    let out = set.set.iter().cloned().collect();

    GcList { data: out }.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hashset_clear(host: *mut GcHost) {
    if let Some(set) = HostHashSet::from_ptr(host) {
        set.set.clear();
    }
}
