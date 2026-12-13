use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_char, resolve_list, resolve_str},
    },
    value::{GcVec, RuntimeValue},
};
use ustr::Ustr;

pub struct CharLowercase;

impl NativeFunction for CharLowercase {
    fn name(&self) -> String {
        String::from("str.char_lowercase")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let c = resolve_char(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Char(c.to_lowercase().next().unwrap_or(c)))
    }
}

pub struct CharUppercase;

impl NativeFunction for CharUppercase {
    fn name(&self) -> String {
        String::from("str.char_uppercase")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let c = resolve_char(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Char(c.to_uppercase().next().unwrap_or(c)))
    }
}

pub struct StrSplit;

impl NativeFunction for StrSplit {
    fn name(&self) -> String {
        String::from("str.split")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let delim = resolve_str(env, pop_or_null(&mut args))?;
        let text = resolve_str(env, pop_or_null(&mut args))?;

        let parts = if delim.is_empty() {
            text.chars()
                .map(|c| RuntimeValue::Str(Ustr::from(&c.to_string())))
                .collect::<Vec<_>>()
        } else {
            text.split(delim.as_str())
                .map(|s| RuntimeValue::Str(Ustr::from(s)))
                .collect::<Vec<_>>()
        };

        Ok(RuntimeValue::List(GcVec::new(parts)))
    }
}

pub struct StrContains;

impl NativeFunction for StrContains {
    fn name(&self) -> String {
        String::from("str.contains")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let needle = resolve_str(env, pop_or_null(&mut args))?;
        let text = resolve_str(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(text.as_str().contains(needle.as_str())))
    }
}

pub struct StrStartsWith;

impl NativeFunction for StrStartsWith {
    fn name(&self) -> String {
        String::from("str.starts_with")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let prefix = resolve_str(env, pop_or_null(&mut args))?;
        let text = resolve_str(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(
            prefix == text || text.as_str().starts_with(prefix.as_str()),
        ))
    }
}

pub struct StrEndsWith;

impl NativeFunction for StrEndsWith {
    fn name(&self) -> String {
        String::from("str.ends_with")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let suffix = resolve_str(env, pop_or_null(&mut args))?;
        let text = resolve_str(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(
            suffix == text || text.as_str().ends_with(suffix.as_str()),
        ))
    }
}

fn hex_val(b: u8) -> Option<u8> {
    match b {
        b'0'..=b'9' => Some(b - b'0'),
        b'a'..=b'f' => Some(b - b'a' + 10),
        b'A'..=b'F' => Some(b - b'A' + 10),
        _ => None,
    }
}

pub struct StrPercentDecode;

impl NativeFunction for StrPercentDecode {
    fn name(&self) -> String {
        String::from("str.percent_decode")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let text = resolve_str(env, pop_or_null(&mut args))?;
        let bytes = text.as_bytes();
        let mut out = Vec::with_capacity(bytes.len());
        let mut i = 0;

        while i < bytes.len() {
            if bytes[i] == b'%'
                && i + 2 < bytes.len()
                && let (Some(h), Some(l)) = (hex_val(bytes[i + 1]), hex_val(bytes[i + 2]))
            {
                out.push(h << 4 | l);
                i += 3;
                continue;
            }

            out.push(bytes[i]);
            i += 1;
        }

        Ok(RuntimeValue::Str(Ustr::from(
            String::from_utf8_lossy(&out).as_ref(),
        )))
    }
}

pub struct StrToBytes;

impl NativeFunction for StrToBytes {
    fn name(&self) -> String {
        String::from("str.to_bytes")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let text = resolve_str(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::List(GcVec::new(
            text.as_bytes()
                .iter()
                .map(|b| RuntimeValue::Byte(*b))
                .collect(),
        )))
    }
}

pub struct StrFromBytes;

impl NativeFunction for StrFromBytes {
    fn name(&self) -> String {
        String::from("str.from_bytes")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let data = resolve_list(env, pop_or_null(&mut args))?;

        let data = match data.get_bytes() {
            Ok(x) => x,
            Err(e) => return Ok(RuntimeValue::result(Err(e))),
        };

        match String::from_utf8(data) {
            Ok(s) => Ok(RuntimeValue::result(Ok(RuntimeValue::Str(Ustr::from(
                s.as_str(),
            ))))),
            Err(_) => Ok(RuntimeValue::result(Err(
                "invalid utf-8 byte sequence".to_string()
            ))),
        }
    }
}
