use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{expect_num_args, pop_or_null, resolve_int, update_list_mut},
    },
    value::{RuntimeValue, ValueSlot},
};
pub struct ListRawRemove;

impl NativeFunction for ListRawRemove {
    fn name(&self) -> String {
        String::from("list.raw_remove")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let index = resolve_int(env, pop_or_null(&mut args))?;

        update_list_mut(env, &mut pop_or_null(&mut args), |list| {
            if index >= 0 && index.cast_unsigned() < list.len() {
                Ok(match list.remove(index.cast_unsigned()) {
                    Some(value) => {
                        RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::from(value))))
                    }
                    None => RuntimeValue::Option(None),
                })
            } else {
                Ok(RuntimeValue::Option(None))
            }
        })
    }
}

pub struct ListRawPush;

impl NativeFunction for ListRawPush {
    fn name(&self) -> String {
        String::from("list.raw_push")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = pop_or_null(&mut args);

        update_list_mut(env, &mut pop_or_null(&mut args), |list| {
            list.push_back(value.into());
            Ok(RuntimeValue::Null)
        })
    }
}

pub struct ListRawPushFront;

impl NativeFunction for ListRawPushFront {
    fn name(&self) -> String {
        String::from("list.raw_push_front")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = pop_or_null(&mut args);

        update_list_mut(env, &mut pop_or_null(&mut args), |list| {
            list.push_front(value.into());
            Ok(RuntimeValue::Null)
        })
    }
}

pub struct ListRawPopFront;

impl NativeFunction for ListRawPopFront {
    fn name(&self) -> String {
        String::from("list.raw_pop_front")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        update_list_mut(env, &mut pop_or_null(&mut args), |list| {
            Ok(match list.pop_front() {
                Some(value) => {
                    RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::from(value))))
                }
                None => RuntimeValue::Option(None),
            })
        })
    }
}

pub struct ListRawInsert;

impl NativeFunction for ListRawInsert {
    fn name(&self) -> String {
        String::from("list.raw_insert")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let value = pop_or_null(&mut args);
        let index = resolve_int(env, pop_or_null(&mut args))?;

        update_list_mut(env, &mut pop_or_null(&mut args), |list| {
            if index >= 0 && index.cast_unsigned() <= list.len() {
                list.insert(index.cast_unsigned(), value.into());
                Ok(RuntimeValue::Bool(false))
            } else {
                Ok(RuntimeValue::Bool(false))
            }
        })
    }
}
