use crate::{
    gc::calibre_gc_add_root,
    values::{
        GcObject, Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none,
        invalid_index_panic, normalize_index, register_alloc, resolve_slice_range,
    },
};

#[repr(C)]
#[derive(Default, PartialEq, Eq, PartialOrd, Ord)]
pub struct GcString {
    pub data: String,
}

impl<T: ToString> From<T> for GcString {
    fn from(value: T) -> Self {
        Self {
            data: value.to_string(),
        }
    }
}

impl GcString {
    pub fn alloc(self) -> *mut GcString {
        let header = register_alloc(GcObject::String(self));

        unsafe {
            let object = &mut (*header).inner;

            let ptr = object as *mut GcObject as usize;
            calibre_gc_add_root(ptr);

            if let GcObject::String(value) = object {
                value as *mut GcString
            } else {
                std::ptr::null_mut()
            }
        }
    }

    pub fn get(ptr: *mut GcString) -> Option<&'static str> {
        if ptr.is_null() {
            return None;
        }

        Some(unsafe { &(*ptr).data })
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_alloc_string(capacity: usize) -> *mut GcString {
    let data = String::from_utf8(vec![0u8; capacity]).unwrap_or_default();
    GcString { data }.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_string_from_utf8(ptr: *const u8, len: usize) -> *mut GcString {
    if ptr.is_null() {
        return GcString {
            data: String::new(),
        }
        .alloc();
    }

    let bytes = unsafe { std::slice::from_raw_parts(ptr, len) };
    let data = String::from_utf8_lossy(bytes).into_owned();

    GcString { data }.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_string_push(string: *mut GcString, char: u32) {
    unsafe {
        if !string.is_null() {
            (*string).data.push(char::from_u32_unchecked(char));
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_to_string(tag: ValueTag, value: i64) -> *mut GcString {
    let value = Value::from_tag(tag, value);

    GcString {
        data: value.to_string(),
    }
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_string_index(string: *mut GcString, index: i64) -> u32 {
    if string.is_null() {
        invalid_index_panic();
    }

    unsafe {
        let items = (*string).data.chars().collect::<Vec<_>>();

        if let Some(i) = normalize_index(items.len() as u64, index) {
            items[i] as u32
        } else {
            invalid_index_panic();
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_string_index_option(
    string: *mut GcString,
    index: i64,
) -> *mut GcAggregate {
    if string.is_null() {
        return calibre_option_none();
    }

    unsafe {
        let items = (*string).data.chars().collect::<Vec<_>>();

        if let Some(i) = normalize_index(items.len() as u64, index) {
            Value::Char(items[i] as u32).some()
        } else {
            calibre_option_none()
        }
    }
}

fn string_slice(string: *mut GcString, slice: *mut GcAggregate) -> Option<*mut GcString> {
    if string.is_null() {
        return None;
    }

    let (start, end) = Value::range_bounds(slice);

    unsafe {
        let items = (*string).data.chars().collect::<Vec<_>>();
        if let Some((start, end)) = resolve_slice_range(items.len(), start, end) {
            Some(
                GcString {
                    data: items[start..end].iter().collect(),
                }
                .alloc(),
            )
        } else {
            None
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_string_slice(
    string: *mut GcString,
    slice: *mut GcAggregate,
) -> *mut GcString {
    match string_slice(string, slice) {
        Some(x) => x,
        None => invalid_index_panic(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_string_slice_option(
    string: *mut GcString,
    slice: *mut GcAggregate,
) -> *mut GcAggregate {
    match string_slice(string, slice) {
        Some(x) => Value::String(x).some(),
        None => calibre_option_none(),
    }
}
