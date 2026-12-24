use crate::values::{Value, aggregate::GcAggregate};

#[unsafe(no_mangle)]
pub extern "C" fn calibre_random_rand(range: *mut GcAggregate) -> f64 {
    let (from, to) = Value::range_bounds(range);
    let (start, end) = if to > from {
        (from, to)
    } else {
        (to + 1, from + 1)
    };

    start as f64 + fastrand::f64() * (end - start) as f64
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_random_seed(value: u64) {
    fastrand::seed(value);
}
