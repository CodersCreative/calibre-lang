use dumpster::sync::Gc;

use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_host, resolve_int, resolve_str},
    },
    value::{GcMap, GcVec, RuntimeValue, ValueSlot},
};
use calibre_parser::ast::{ObjectMap, types::ParserInnerType};
use std::path::PathBuf;
use ustr::Ustr;

pub struct EnvGet;

impl NativeFunction for EnvGet {
    fn name(&self) -> String {
        String::from("env.get")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let idx = resolve_int(env, pop_or_null(&mut args))?.cast_unsigned();

        let Some(value) = env.program_args().get(idx) else {
            return Ok(RuntimeValue::Option(None));
        };

        Ok(RuntimeValue::Option(Some(ValueSlot::new(
            RuntimeValue::Str(*value),
        ))))
    }
}

pub struct EnvGetAll;

impl NativeFunction for EnvGetAll {
    fn name(&self) -> String {
        String::from("env.get_all")
    }

    fn run(&self, env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[0])?;

        Ok(RuntimeValue::List(GcVec(Gc::new(
            env.program_args()
                .iter()
                .map(|x| ValueSlot::new(RuntimeValue::Str(*x)))
                .collect(),
        ))))
    }
}

pub struct EnvVar;

impl NativeFunction for EnvVar {
    fn name(&self) -> String {
        String::from("env.var")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let name = resolve_str(env, pop_or_null(&mut args))?;

        match std::env::var(name.as_str()) {
            Ok(value) => Ok(RuntimeValue::Option(Some(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&value)),
            )))),
            Err(std::env::VarError::NotPresent) => Ok(RuntimeValue::Option(None)),
            Err(err) => Err(RuntimeError::Io(err.to_string())),
        }
    }
}

pub struct EnvSetVar;

impl NativeFunction for EnvSetVar {
    fn name(&self) -> String {
        String::from("env.set_var")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = resolve_str(env, pop_or_null(&mut args))?;
        let name = resolve_str(env, pop_or_null(&mut args))?;

        unsafe { std::env::set_var(name.as_str(), value.as_str()) };

        Ok(RuntimeValue::Null)
    }
}

pub struct EnvRemoveVar;

impl NativeFunction for EnvRemoveVar {
    fn name(&self) -> String {
        String::from("env.remove_var")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let name = resolve_str(env, pop_or_null(&mut args))?;

        unsafe { std::env::remove_var(name.as_str()) };

        Ok(RuntimeValue::Null)
    }
}

pub struct EnvVars;

impl NativeFunction for EnvVars {
    fn name(&self) -> String {
        String::from("env.vars")
    }

    fn run(&self, _env: &mut VM, _args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        let vars = std::env::vars()
            .map(|(k, v)| {
                RuntimeValue::Aggregate(
                    None,
                    Gc::new(GcMap(ObjectMap(vec![
                        (
                            Ustr::from("0"),
                            ValueSlot::new(RuntimeValue::Str(Ustr::from(&k))),
                        ),
                        (
                            Ustr::from("1"),
                            ValueSlot::new(RuntimeValue::Str(Ustr::from(&v))),
                        ),
                    ]))),
                )
            })
            .collect();

        Ok(RuntimeValue::List(GcVec::new(vars)))
    }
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

pub struct EnvLoadAll;

impl NativeFunction for EnvLoadAll {
    fn name(&self) -> String {
        String::from("env.load_all")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let path = resolve_host(env, pop_or_null(&mut args))?;
        let path_buf = path
            .lock()
            .map_err(|e| RuntimeError::Io(e.to_string()))?
            .as_any()
            .downcast_ref::<PathBuf>()
            .ok_or_else(|| RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(RuntimeValue::Null),
                target_type: ParserInnerType::Host,
            })?
            .clone();

        match std::fs::read_to_string(&path_buf) {
            Ok(content) => {
                let mut count = 0usize;
                for (key, value) in parse_dotenv(&content) {
                    unsafe { std::env::set_var(&key, &value) };
                    count += 1;
                }
                Ok(RuntimeValue::Result(Ok(ValueSlot::new(
                    RuntimeValue::UInt(count),
                ))))
            }
            Err(e) => Ok(RuntimeValue::Result(Err(ValueSlot::new(
                RuntimeValue::Str(Ustr::from(&e.to_string())),
            )))),
        }
    }
}

#[cfg(not(target_arch = "wasm32"))]
pub struct EnvTerminalSize;

#[cfg(not(target_arch = "wasm32"))]
impl NativeFunction for EnvTerminalSize {
    fn name(&self) -> String {
        String::from("env.terminal_size")
    }

    fn run(&self, _env: &mut VM, _args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        Ok(RuntimeValue::Option(terminal_size::terminal_size().map(
            |(terminal_size::Width(w), terminal_size::Height(h))| {
                ValueSlot::from(RuntimeValue::List(GcVec::new(vec![
                    RuntimeValue::UInt(w as usize),
                    RuntimeValue::UInt(h as usize),
                ])))
            },
        )))
    }
}
