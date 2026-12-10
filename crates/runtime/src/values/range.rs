use crate::values::aggregate::GcAggregate;
use crate::values::{
    Value, enums::calibre_option_none, invalid_index_panic, normalize_index, resolve_slice_range,
};

#[unsafe(no_mangle)]
pub extern "C" fn calibre_range_index(range: *mut GcAggregate, index: i64) -> i64 {
    let (start, end) = Value::range_bounds(range);

    if let Some(i) = normalize_index((end - start).max(0) as u64, index) {
        start + i as i64
    } else {
        invalid_index_panic();
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_range_slice(range: *mut GcAggregate, slice: *mut GcAggregate) -> i64 {
    let (start, end) = Value::range_bounds(range);
    let (s, e) = Value::range_bounds(slice);

    if let Some((s, e)) = resolve_slice_range((end - start).max(0) as usize, s, e) {
        i64::from(Value::range(start + s as i64, start + e as i64))
    } else {
        invalid_index_panic();
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_range_index_option(
    range: *mut GcAggregate,
    index: i64,
) -> *mut GcAggregate {
    let (start, end) = Value::range_bounds(range);

    if let Some(i) = normalize_index((end - start).max(0) as u64, index) {
        Value::Int(start + i as i64).some()
    } else {
        calibre_option_none()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_range_slice_option(
    range: *mut GcAggregate,
    slice: *mut GcAggregate,
) -> *mut GcAggregate {
    let (start, end) = Value::range_bounds(range);
    let (s, e) = Value::range_bounds(slice);

    if let Some((s, e)) = resolve_slice_range((end - start).max(0) as usize, s, e) {
        Value::range(start + s as i64, start + e as i64).some()
    } else {
        calibre_option_none()
    }
}
