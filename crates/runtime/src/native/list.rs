use crate::values::{
    Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none, list::GcList,
};

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_raw_remove(lst: *mut GcList, index: u64) -> *mut GcAggregate {
    if lst.is_null() {
        return calibre_option_none();
    }

    unsafe {
        if (index as usize) < (*lst).data.len()
            && let Some(value) = (*lst).data.remove(index as usize)
        {
            return value.some();
        }

        calibre_option_none()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_raw_push(lst: *mut GcList, tag: ValueTag, payload: i64) {
    if lst.is_null() {
        return;
    }

    unsafe {
        (*lst).data.push_back(Value::from_tag(tag, payload));
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_raw_push_front(lst: *mut GcList, tag: ValueTag, payload: i64) {
    if lst.is_null() {
        return;
    }

    unsafe {
        (*lst).data.push_front(Value::from_tag(tag, payload));
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_raw_pop_front(lst: *mut GcList) -> *mut GcAggregate {
    if lst.is_null() {
        return calibre_option_none();
    }

    unsafe {
        match (*lst).data.pop_front() {
            Some(value) => value.some(),
            None => calibre_option_none(),
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_list_raw_insert(
    lst: *mut GcList,
    index: u64,
    tag: ValueTag,
    payload: i64,
) -> bool {
    if lst.is_null() {
        return false;
    }

    unsafe {
        if (index as usize) <= (*lst).data.len() {
            (*lst)
                .data
                .insert(index as usize, Value::from_tag(tag, payload));
            true
        } else {
            false
        }
    }
}
