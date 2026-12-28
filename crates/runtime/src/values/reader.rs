use std::io::BufRead;

use crate::values::{
    GcObject, Value, aggregate::GcAggregate, enums::calibre_option_none, string::GcString,
};

pub struct GcReader(pub Box<dyn BufRead + Send + Sync>);

impl GcReader {
    pub fn alloc(self) -> *mut GcReader {
        let header = GcObject::Reader(self).register();

        unsafe {
            let object = &mut (*header).inner;

            if let GcObject::Reader(value) = object {
                value as *mut GcReader
            } else {
                std::ptr::null_mut()
            }
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_reader_next(reader: *mut GcReader) -> *mut GcAggregate {
    if reader.is_null() {
        return calibre_option_none();
    }

    let reader = unsafe { &mut *reader };

    let mut data = String::new();
    match reader.0.read_line(&mut data) {
        Ok(0) | Err(_) => calibre_option_none(),
        Ok(_) => Value::String(GcString { data }.alloc()).some(),
    }
}
