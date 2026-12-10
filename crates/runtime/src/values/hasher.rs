use crate::values::{Value, ValueTag};
use rustc_hash::{FxHashMap, FxHasher};
use std::{
    hash::{Hash, Hasher},
    sync::LazyLock,
};
use wasm_sync::Mutex;

pub static MEMO_CACHE: LazyLock<Mutex<FxHashMap<u64, i64>>> =
    LazyLock::new(|| Mutex::new(FxHashMap::default()));

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hash_init(hasher: *mut FxHasher) {
    unsafe {
        hasher.write(FxHasher::default());
    }
}

impl Hash for Value {
    fn hash<H: Hasher>(&self, state: &mut H) {
        core::mem::discriminant(self).hash(state);

        match self {
            Value::Null => {}
            Value::Int(v) => v.hash(state),
            Value::UInt(v) => v.hash(state),
            Value::Byte(v) => v.hash(state),
            Value::Bool(v) => v.hash(state),
            Value::Reader(_) => {}
            Value::Char(v) => v.hash(state),
            Value::String(v) => unsafe { &**v }.data.hash(state),
            Value::Float(v) => v.to_bits().hash(state),
            Value::Big(v) => unsafe { &**v }.to_string().hash(state),
            Value::Ptr(v) | Value::Dynamic(v) => v.hash(state),
            Value::Range(a) => {
                let (from, to) = Value::range_bounds(*a);
                from.hash(state);
                to.hash(state);
            }
            Value::List(v) => unsafe { &**v }.data.hash(state),
            Value::Host(v) => unsafe { &**v }.data.hash(state),
            Value::Tuple(v)
            | Value::Enum(v)
            | Value::Struct(v)
            | Value::Option(v)
            | Value::Result(v) => unsafe { &**v }.data.hash(state),
            Value::Func(v) => v.hash(state),
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hash_add(hasher: *mut FxHasher, tag: ValueTag, payload: i64) {
    let value = Value::from_tag(tag, payload);

    unsafe {
        value.hash(&mut *hasher);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hash_single(counter: i64, tag: ValueTag, payload: i64) -> u64 {
    let mut hasher = FxHasher::default();
    Value::Int(counter).hash(&mut hasher);
    Value::from_tag(tag, payload).hash(&mut hasher);
    hasher.finish()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_hash_finish(hasher: *mut FxHasher) -> u64 {
    unsafe { (&*hasher).finish() }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_memo_contains(hash: u64) -> bool {
    MEMO_CACHE
        .lock()
        .expect("Unable to get memo cache lock")
        .contains_key(&hash)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_memo_get(hash: u64) -> i64 {
    MEMO_CACHE
        .lock()
        .expect("Unable to get memo cache lock")
        .get(&hash)
        .copied()
        .unwrap_or(0)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_memo_set(hash: u64, value: i64) {
    MEMO_CACHE
        .lock()
        .expect("Unable to get memo cache lock")
        .insert(hash, value);
}
