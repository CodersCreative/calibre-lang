use crate::values::{
    Value, aggregate::GcAggregate, enums::calibre_option_none, host::GcHost, list::GcList,
    string::GcString,
};
use rustc_hash::FxHashMap;
use std::{env, path::PathBuf, sync::LazyLock};
use wasm_sync::Mutex;

pub static PROGRAM_ARGS: LazyLock<Mutex<Vec<String>>> =
    LazyLock::new(|| Mutex::new(env::args().skip(1).collect()));

pub static SOURCE_DIR: LazyLock<Mutex<Option<String>>> = LazyLock::new(|| Mutex::new(None));

pub static NATIVE_LIBRARY_BINDINGS: LazyLock<Mutex<FxHashMap<String, Option<String>>>> =
    LazyLock::new(|| Mutex::new(FxHashMap::default()));

pub fn set_native_library_bindings(
    bindings: FxHashMap<String, Option<String>>,
) -> Result<(), String> {
    *NATIVE_LIBRARY_BINDINGS
        .lock()
        .map_err(|error| format!("native library bindings lock poisoned: {error}"))? = bindings;
    Ok(())
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_get_all() -> *mut GcList {
    GcList {
        data: PROGRAM_ARGS
            .lock()
            .expect("Failed to lock PROGRAM_ARGS")
            .clone()
            .into_iter()
            .map(|data| Value::String(GcString { data }.alloc()))
            .collect(),
    }
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_get(index: u64) -> *mut GcAggregate {
    match PROGRAM_ARGS
        .lock()
        .expect("Failed to lock PROGRAM_ARGS")
        .get(index as usize)
        .cloned()
    {
        Some(data) => Value::String(GcString { data }.alloc()).some(),
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_var(name: *mut GcString) -> *mut GcAggregate {
    if name.is_null() {
        return calibre_option_none();
    }

    match unsafe { std::env::var((*name).data.as_str()) } {
        Ok(data) => Value::String(GcString { data }.alloc()).some(),
        _ => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_set_var(name: *mut GcString, value: *mut GcString) {
    if name.is_null() || value.is_null() {
        return;
    }

    unsafe { std::env::set_var((*name).data.as_str(), (*value).data.as_str()) };
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_remove_var(name: *mut GcString) {
    if name.is_null() {
        return;
    }

    unsafe { std::env::remove_var((*name).data.as_str()) };
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_vars() -> *mut GcList {
    let vars = std::env::vars();

    GcList {
        data: vars
            .into_iter()
            .map(|(key, value)| {
                let key = GcString { data: key }.alloc();
                let value = GcString { data: value }.alloc();

                Value::Tuple(
                    GcAggregate::new(vec![Value::String(key), Value::String(value)]).alloc(),
                )
            })
            .collect(),
    }
    .alloc()
}

fn parse_dotenv(content: &str) -> Vec<(String, String)> {
    content
        .lines()
        .filter_map(|line| {
            let line = line.trim();
            if line.is_empty() || line.starts_with('#') {
                return None;
            }

            let line = line.strip_prefix("export ").unwrap_or(line).trim_start();
            let (key, value) = line.split_once('=')?;
            let key = key.trim();
            if key.is_empty() {
                return None;
            }

            let value = value.trim();
            let value = if value.len() >= 2
                && ((value.starts_with('"') && value.ends_with('"'))
                    || (value.starts_with('\'') && value.ends_with('\'')))
            {
                &value[1..value.len() - 1]
            } else {
                value
            };

            Some((key.to_string(), value.to_string()))
        })
        .collect()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_load_all(path: *mut GcHost) -> *mut GcAggregate {
    if path.is_null() {
        return Value::String(
            GcString {
                data: String::from("null ptr"),
            }
            .alloc(),
        )
        .err();
    }

    let path_buf = unsafe {
        (*path)
            .data
            .as_any()
            .downcast_ref::<PathBuf>()
            .expect("Invalid type when downcasting host")
    };

    match std::fs::read_to_string(path_buf) {
        Ok(content) => {
            let mut count = 0u64;
            for (key, value) in parse_dotenv(&content) {
                unsafe { std::env::set_var(&key, &value) };
                count += 1;
            }
            Value::UInt(count).ok()
        }
        Err(e) => Value::String(
            GcString {
                data: e.to_string(),
            }
            .alloc(),
        )
        .err(),
    }
}

#[cfg(not(target_arch = "wasm32"))]
#[unsafe(no_mangle)]
pub extern "C" fn calibre_env_terminal_size() -> *mut GcAggregate {
    match terminal_size::terminal_size() {
        Some((terminal_size::Width(w), terminal_size::Height(h))) => {
            Value::list(vec![Value::UInt(w as u64), Value::UInt(h as u64)]).some()
        }
        _ => calibre_option_none(),
    }
}
