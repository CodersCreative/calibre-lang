use crate::values::{Value, ValueTag, aggregate::GcAggregate};

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_alloc_enum(
    variant: i64,
    tag: ValueTag,
    payload: i64,
) -> *mut GcAggregate {
    let variant = Value::Int(variant);
    let value = Value::from_tag(tag, payload);
    GcAggregate::new(vec![variant, value]).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_enum_get(val: *mut GcAggregate) -> *mut Value {
    if val.is_null() {
        return std::ptr::null_mut();
    }

    unsafe { (&mut (*val).data).get_mut(1).unwrap() as *mut Value }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_enum_ref_get(val: *mut Value) -> *mut Value {
    if val.is_null() {
        return val;
    }

    match unsafe { &mut (*val) } {
        Value::Enum(x) | Value::Option(x) | Value::Result(x) => calibre_enum_get(*x),
        _ => val,
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_enum_discriminant(val: *mut GcAggregate) -> u64 {
    if val.is_null() {
        return 0;
    }

    unsafe {
        match (&(*val).data).first().cloned().unwrap_or(Value::Null) {
            Value::Int(x) => x.cast_unsigned(),
            Value::UInt(x) => x,
            _ => 0,
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_result_ok(tag: ValueTag, payload: i64) -> *mut GcAggregate {
    calibre_gc_alloc_enum(0, tag, payload)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_result_err(tag: ValueTag, payload: i64) -> *mut GcAggregate {
    calibre_gc_alloc_enum(1, tag, payload)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_option_some(tag: ValueTag, payload: i64) -> *mut GcAggregate {
    calibre_gc_alloc_enum(0, tag, payload)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_option_none() -> *mut GcAggregate {
    calibre_gc_alloc_enum(1, ValueTag::Null, 0)
}
