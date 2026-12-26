use crate::scheduler;
use crate::values::{Value, ValueTag, aggregate::GcAggregate, string::GcString};
use std::{
    io::{self, BufRead, Write},
    process::exit,
    time::Duration,
};

pub mod array;
pub mod r#async;
pub mod collections;
#[cfg(not(target_arch = "wasm32"))]
pub mod compression;
pub mod console;
pub mod context;
pub mod crypto;
#[cfg(not(target_arch = "wasm32"))]
pub mod database;
pub mod env;
pub mod fs;
pub mod json;
#[cfg(not(target_arch = "wasm32"))]
pub mod libc;
pub mod list;
pub mod math;
#[cfg(not(target_arch = "wasm32"))]
pub mod net;
#[cfg(not(target_arch = "wasm32"))]
pub mod process;
pub mod random;
pub mod reflect;
pub mod regex;
pub mod str;
pub mod time;

// TODO Add debug information
#[unsafe(no_mangle)]
pub extern "C" fn calibre_panic(value: *mut GcString) -> ! {
    if value.is_null() {
        std::process::exit(1);
    }

    let value = unsafe { (*value).data.to_string() };

    if value.is_empty() {
        eprintln!("calibre panicked");
    } else {
        eprintln!("calibre panicked with message: {}", value);
    }

    std::process::exit(1)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_console_input() -> *mut GcString {
    let stdin = io::stdin();
    let mut handle = stdin.lock();
    let mut line = String::new();

    match handle.read_line(&mut line) {
        Ok(_) => GcString { data: line }.alloc(),
        _ => GcString::default().alloc(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_console_output(handle_type: i64, value: *mut GcString) {
    if value.is_null() {
        return;
    }

    let value = unsafe { (*value).data.to_string() };

    if handle_type == 2 {
        let stderr = io::stderr();
        let mut handle = stderr.lock();
        let _ = handle.write_all(value.as_bytes());
        let _ = handle.flush();
    } else {
        let stdout = io::stdout();
        let mut handle = stdout.lock();
        let _ = handle.write_all(value.as_bytes());
        let _ = handle.flush();
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_len(tag: ValueTag, value: i64) -> u64 {
    match Value::from_tag(tag, value) {
        Value::Range(x) => {
            let (from, to) = Value::range_bounds(x);
            to.abs_diff(from)
        }
        Value::String(string) => {
            let string = unsafe { &*string };
            string.data.len() as u64
        }
        Value::List(list) => {
            let list = unsafe { &*list };
            list.data.len() as u64
        }
        Value::Struct(agg) | Value::Tuple(agg) => {
            let agg = unsafe { &*agg };
            agg.data.len() as u64
        }
        Value::Int(x) => x.cast_unsigned(),
        Value::UInt(x) => x,
        Value::Byte(x) => x as u64,
        Value::Float(x) => x as u64,
        Value::Char(x) => x as u64,
        Value::Ptr(_)
        | Value::Null
        | Value::Bool(_)
        | Value::Big(_)
        | Value::Enum(_)
        | Value::Host(_)
        | Value::Reader(_)
        | Value::Option(_)
        | Value::Result(_)
        | Value::Dynamic(_)
        | Value::Func(_) => 0,
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_min_or_zero(tag: ValueTag, value: i64) -> i64 {
    match tag {
        ValueTag::Range => Value::range_bounds(value as *mut GcAggregate).0,
        _ => 0,
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_exit(value: u64) -> ! {
    exit(value as i32)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_trim(text: *mut GcString) -> *mut GcString {
    if text.is_null() {
        return text;
    }

    unsafe {
        GcString {
            data: (*text).data.trim().to_string(),
        }
        .alloc()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_wait(time: u64) {
    scheduler::sleep(Duration::from_millis(time));
}
