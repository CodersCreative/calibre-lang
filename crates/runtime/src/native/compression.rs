use crate::values::{Value, aggregate::GcAggregate, list::GcList};
use flate2::{Compression as FlateCompression, read, write};
use std::io::{Read, Write};

pub const FORMAT_GZIP: i64 = 0;
pub const FORMAT_ZLIB: i64 = 1;
pub const FORMAT_DEFLATE: i64 = 2;

#[unsafe(no_mangle)]
pub extern "C" fn calibre_compression_compress(
    format: i64,
    data: *mut GcList,
    level: i64,
) -> *mut GcAggregate {
    let result = unsafe { (*data).get_bytes() }.and_then(|bytes| {
        let compression = if level < 0 {
            FlateCompression::default()
        } else {
            FlateCompression::new(level.clamp(0, 9) as u32)
        };

        let mut out = Vec::new();

        match format {
            FORMAT_GZIP => {
                let mut e = write::GzEncoder::new(&mut out, compression);
                e.write_all(&bytes).map_err(|e| e.to_string())?;
                let _ = e.finish().map_err(|e| e.to_string())?;
            }
            FORMAT_ZLIB => {
                let mut e = write::ZlibEncoder::new(&mut out, compression);
                e.write_all(&bytes).map_err(|e| e.to_string())?;
                let _ = e.finish().map_err(|e| e.to_string())?;
            }
            _ => {
                let mut e = write::DeflateEncoder::new(&mut out, compression);
                e.write_all(&bytes).map_err(|e| e.to_string())?;
                let _ = e.finish().map_err(|e| e.to_string())?;
            }
        }

        Ok(out)
    });

    match result {
        Ok(out) => Value::List(GcList::from_bytes(out)).ok(),
        Err(e) => Value::string(e).err(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_compression_decompress(
    format: i64,
    data: *mut GcList,
) -> *mut GcAggregate {
    let result = unsafe { (*data).get_bytes() }.and_then(|bytes| {
        let mut out = Vec::new();

        match format {
            FORMAT_GZIP => {
                let mut d = read::MultiGzDecoder::new(&bytes[..]);
                d.read_to_end(&mut out).map_err(|e| e.to_string())?;
            }
            FORMAT_ZLIB => {
                let mut d = read::ZlibDecoder::new(&bytes[..]);
                d.read_to_end(&mut out).map_err(|e| e.to_string())?;
            }
            _ => {
                let mut d = read::DeflateDecoder::new(&bytes[..]);
                d.read_to_end(&mut out).map_err(|e| e.to_string())?;
            }
        }

        Ok(out)
    });

    match result {
        Ok(out) => Value::List(GcList::from_bytes(out)).ok(),
        Err(e) => Value::string(e).err(),
    }
}
