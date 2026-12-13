use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_int, resolve_list},
    },
    value::RuntimeValue,
};
use flate2::{Compression as FlateCompression, read, write};
use std::io::{Read, Write};

pub const FORMAT_GZIP: isize = 0;
pub const FORMAT_ZLIB: isize = 1;
pub const FORMAT_DEFLATE: isize = 2;

pub struct Compress;

impl NativeFunction for Compress {
    fn name(&self) -> String {
        String::from("compression.compress")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let level = resolve_int(env, pop_or_null(&mut args))?;
        let data = resolve_list(env, pop_or_null(&mut args))?;
        let format = resolve_int(env, pop_or_null(&mut args))?;

        let result = data
            .get_bytes()
            .and_then(|bytes| {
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
            })
            .map(RuntimeValue::from);

        Ok(RuntimeValue::result(result))
    }
}

pub struct Decompress;

impl NativeFunction for Decompress {
    fn name(&self) -> String {
        String::from("compression.decompress")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let data = resolve_list(env, pop_or_null(&mut args))?;
        let format = resolve_int(env, pop_or_null(&mut args))?;

        let result = data
            .get_bytes()
            .and_then(|bytes| {
                let mut out: Vec<u8> = Vec::new();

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
            })
            .map(RuntimeValue::from);

        Ok(RuntimeValue::result(result))
    }
}
