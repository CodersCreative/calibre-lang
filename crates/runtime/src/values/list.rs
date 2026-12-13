use crate::{
    gc::calibre_gc_add_root,
    values::{
        GcObject, Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none,
        invalid_index_panic, normalize_index, register_alloc, resolve_slice_range,
    },
};
use std::collections::VecDeque;

#[repr(C)]
#[derive(Default, Clone)]
pub struct GcList {
    pub data: VecDeque<Value>,
}

impl GcList {
    pub fn alloc(self) -> *mut GcList {
        let header = register_alloc(GcObject::List(self));

        unsafe {
            let object = &mut (*header).inner;

            let ptr = object as *mut GcObject as usize;
            calibre_gc_add_root(ptr);

            if let GcObject::List(value) = object {
                value as *mut GcList
            } else {
                std::ptr::null_mut()
            }
        }
    }

    pub fn get_bytes(&self) -> Result<Vec<u8>, String> {
        let mut out = Vec::new();

        for value in self.data.iter() {
            match value {
                Value::Byte(b) => out.push(*b),
                Value::UInt(u) if *u <= 255 => out.push(*u as u8),
                Value::Int(u) if *u <= 255 => out.push(*u as u8),
                Value::Char(u) if *u <= 255 => out.push(*u as u8),
                _ => return Err("expected a list of bytes".to_string()),
            }
        }

        Ok(out)
    }

    pub fn from_bytes(data: Vec<u8>) -> *mut GcList {
        GcList {
            data: data.into_iter().map(Value::Byte).collect(),
        }
        .alloc()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_deep_clone(lst: *mut GcList) -> *mut GcList {
    if lst.is_null() {
        return lst;
    }

    let mut data = unsafe { &*lst }.clone();

    data.data = data.data.into_iter().map(|x| x.deep_clone()).collect();

    data.alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_alloc_list(capacity: usize) -> *mut GcList {
    GcList {
        data: VecDeque::with_capacity(capacity),
    }
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_set_index(
    lst: *mut GcList,
    index: usize,
    tag: ValueTag,
    payload: i64,
) {
    unsafe {
        if !lst.is_null() && index < (*lst).data.len() {
            (&mut (*lst).data)[index] = Value::from_tag(tag, payload);
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_push(lst: *mut GcList, tag: ValueTag, payload: i64) {
    unsafe {
        if !lst.is_null() {
            (*lst).data.push_back(Value::from_tag(tag, payload));
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_index(lst: *mut GcList, index: i64) -> *mut Value {
    if lst.is_null() {
        invalid_index_panic();
    }

    unsafe {
        let items = &mut (*lst).data;
        if let Some(i) = normalize_index(items.len() as u64, index) {
            &mut items[i] as *mut Value
        } else {
            invalid_index_panic();
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_index_option(lst: *mut GcList, index: i64) -> *mut GcAggregate {
    if lst.is_null() {
        return calibre_option_none();
    }

    unsafe {
        let items = &(*lst).data;
        if let Some(i) = normalize_index(items.len() as u64, index) {
            items[i].clone().some()
        } else {
            calibre_option_none()
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_ref_index(lst: *mut Value, index: i64) -> *mut Value {
    if lst.is_null() {
        invalid_index_panic();
    }

    match unsafe { &mut (*lst) } {
        Value::List(x) => calibre_list_index(*x, index),
        _ => invalid_index_panic(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_ref_index_option(lst: *mut Value, index: i64) -> *mut GcAggregate {
    if lst.is_null() {
        return calibre_option_none();
    }

    match unsafe { &mut (*lst) } {
        Value::List(x) => calibre_list_index_option(*x, index),
        _ => calibre_option_none(),
    }
}

fn list_slice(lst: *mut GcList, slice: *mut GcAggregate) -> Option<*mut GcList> {
    if lst.is_null() {
        return None;
    }

    let (start, end) = Value::range_bounds(slice);

    unsafe {
        let items = &(*lst).data;
        if let Some((start, end)) = resolve_slice_range(items.len(), start, end) {
            Some(
                GcList {
                    data: items
                        .iter()
                        .skip(start)
                        .take(end - start)
                        .cloned()
                        .collect(),
                }
                .alloc(),
            )
        } else {
            None
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_slice(lst: *mut GcList, slice: *mut GcAggregate) -> *mut GcList {
    match list_slice(lst, slice) {
        Some(x) => x,
        None => invalid_index_panic(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_slice_option(
    lst: *mut GcList,
    slice: *mut GcAggregate,
) -> *mut GcAggregate {
    match list_slice(lst, slice) {
        Some(x) => Value::List(x).some(),
        None => calibre_option_none(),
    }
}
