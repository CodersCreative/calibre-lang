use crate::values::{Value, list::GcList, string::GcString};

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_char_lowercase(char: u32) -> u32 {
    let char = unsafe { char::from_u32_unchecked(char) };
    char.to_lowercase().next().unwrap_or(char) as u32
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_char_uppercase(char: u32) -> u32 {
    let char = unsafe { char::from_u32_unchecked(char) };
    char.to_uppercase().next().unwrap_or(char) as u32
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_split(text: *mut GcString, delim: *mut GcString) -> *mut GcList {
    if text.is_null() || delim.is_null() {
        return GcList::default().alloc();
    }

    unsafe {
        let delim = (*delim).data.as_str();

        GcList {
            data: if delim.is_empty() {
                (*text)
                    .data
                    .chars()
                    .map(|x| {
                        Value::String(
                            GcString {
                                data: x.to_string(),
                            }
                            .alloc(),
                        )
                    })
                    .collect()
            } else {
                (*text)
                    .data
                    .split(delim)
                    .map(|x| {
                        Value::String(
                            GcString {
                                data: x.to_string(),
                            }
                            .alloc(),
                        )
                    })
                    .collect()
            },
        }
        .alloc()
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_contains(text: *mut GcString, needle: *mut GcString) -> bool {
    if text.is_null() || needle.is_null() {
        return false;
    }

    unsafe { (*text).data.contains((*needle).data.as_str()) }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_starts_with(text: *mut GcString, prefix: *mut GcString) -> bool {
    if text.is_null() || prefix.is_null() {
        return false;
    }

    unsafe { (*text).data.starts_with((*prefix).data.as_str()) }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_ends_with(text: *mut GcString, suffix: *mut GcString) -> bool {
    if text.is_null() || suffix.is_null() {
        return false;
    }

    unsafe { (*text).data.ends_with((*suffix).data.as_str()) }
}

fn hex_val(b: u8) -> Option<u8> {
    match b {
        b'0'..=b'9' => Some(b - b'0'),
        b'a'..=b'f' => Some(b - b'a' + 10),
        b'A'..=b'F' => Some(b - b'A' + 10),
        _ => None,
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_str_percent_decode(text: *mut GcString) -> *mut GcString {
    if text.is_null() {
        return text;
    }

    unsafe {
        let bytes = (*text).data.as_bytes();
        let mut out = Vec::with_capacity(bytes.len());
        let mut i = 0;

        while i < bytes.len() {
            if bytes[i] == b'%' && i + 2 < bytes.len() {
                if let (Some(h), Some(l)) = (hex_val(bytes[i + 1]), hex_val(bytes[i + 2])) {
                    out.push(h << 4 | l);
                    i += 3;
                    continue;
                }
            }

            out.push(bytes[i]);
            i += 1;
        }

        GcString {
            data: String::from_utf8_lossy(&out).to_string(),
        }
        .alloc()
    }
}
