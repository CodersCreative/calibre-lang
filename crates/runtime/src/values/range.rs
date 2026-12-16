use crate::values::aggregate::GcAggregate;
use crate::values::{
    Value, enums::calibre_option_none, invalid_index_panic, normalize_index, resolve_slice_range,
};

#[inline]
fn range_step(start: i64, end: i64) -> i64 {
    if end < start { -1 } else { 1 }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_range_index(range: *mut GcAggregate, index: i64) -> i64 {
    let (start, end) = Value::range_bounds(range);
    let step = range_step(start, end);

    if let Some(i) = normalize_index((end - start).unsigned_abs(), index) {
        start + i as i64 * step
    } else {
        invalid_index_panic();
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_range_slice(range: *mut GcAggregate, slice: *mut GcAggregate) -> i64 {
    let (start, end) = Value::range_bounds(range);
    let step = range_step(start, end);
    let (s, e) = Value::range_bounds(slice);

    if let Some((s, e)) = resolve_slice_range((end - start).unsigned_abs() as usize, s, e) {
        i64::from(Value::range(
            start + s as i64 * step,
            start + e as i64 * step,
        ))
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
    let step = range_step(start, end);

    if let Some(i) = normalize_index((end - start).unsigned_abs(), index) {
        Value::Int(start + i as i64 * step).some()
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
    let step = range_step(start, end);
    let (s, e) = Value::range_bounds(slice);

    if let Some((s, e)) = resolve_slice_range((end - start).unsigned_abs() as usize, s, e) {
        Value::range(start + s as i64 * step, start + e as i64 * step).some()
    } else {
        calibre_option_none()
    }
}
