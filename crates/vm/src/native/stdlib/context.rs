use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{
            expect_num_args, now_unix_ms, pop_or_null, resolve_context, resolve_str, resolve_uint,
        },
    },
    value::{
        RuntimeValue, ValueSlot,
        context::{ContextReason, ContextState},
    },
};
use ustr::Ustr;

pub struct ContextBackground;

impl NativeFunction for ContextBackground {
    fn name(&self) -> String {
        String::from("context.raw_default")
    }

    fn run(&self, _env: &mut VM, _args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        Ok(RuntimeValue::from(ContextState::new()))
    }
}

pub struct ContextWithCancel;

impl NativeFunction for ContextWithCancel {
    fn name(&self) -> String {
        String::from("context.raw_with_cancel")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let parent = resolve_context(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::from(ContextState::child_of(&parent)))
    }
}

pub struct ContextWithTimeout;

impl NativeFunction for ContextWithTimeout {
    fn name(&self) -> String {
        String::from("context.raw_with_timeout")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let timeout_ms = resolve_uint(env, pop_or_null(&mut args))?;
        let parent = resolve_context(env, pop_or_null(&mut args))?;

        let state = ContextState::child_of(&parent);
        let deadline = now_unix_ms().saturating_add(timeout_ms as u64);

        state.set_deadline(deadline);
        state.spawn_deadline_timer(deadline);

        Ok(RuntimeValue::from(state))
    }
}

pub struct ContextWithDeadline;

impl NativeFunction for ContextWithDeadline {
    fn name(&self) -> String {
        String::from("context.raw_with_deadline")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let deadline = resolve_uint(env, pop_or_null(&mut args))? as u64;
        let parent = resolve_context(env, pop_or_null(&mut args))?;

        let state = ContextState::child_of(&parent);
        state.set_deadline(deadline);
        state.spawn_deadline_timer(deadline);

        Ok(RuntimeValue::from(state))
    }
}

pub struct ContextWithValue;

impl NativeFunction for ContextWithValue {
    fn name(&self) -> String {
        String::from("context.raw_with_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[3])?;

        let value = env.resolve_value(pop_or_null(&mut args))?;
        let key = resolve_str(env, pop_or_null(&mut args))?.to_string();
        let parent = resolve_context(env, pop_or_null(&mut args))?;

        let state = ContextState::child_of(&parent);
        state.set_value(key, value);

        Ok(RuntimeValue::from(state))
    }
}

pub struct ContextCancel;

impl NativeFunction for ContextCancel {
    fn name(&self) -> String {
        String::from("context.raw_cancel")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ctx = resolve_context(env, pop_or_null(&mut args))?;
        ctx.cancel(ContextReason::Canceled);

        Ok(RuntimeValue::Null)
    }
}

pub struct ContextDone;

impl NativeFunction for ContextDone {
    fn name(&self) -> String {
        String::from("context.raw_done")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ctx = resolve_context(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Channel(ctx.done()))
    }
}

pub struct ContextErr;

impl NativeFunction for ContextErr {
    fn name(&self) -> String {
        String::from("context.raw_err")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ctx = resolve_context(env, pop_or_null(&mut args))?;

        Ok(match ctx.reason() {
            Some(reason) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::Str(
                Ustr::from(&reason.to_string()),
            )))),
            None => RuntimeValue::Option(None),
        })
    }
}

pub struct ContextValue;

impl NativeFunction for ContextValue {
    fn name(&self) -> String {
        String::from("context.raw_value")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let key = resolve_str(env, pop_or_null(&mut args))?.to_string();
        let ctx = resolve_context(env, pop_or_null(&mut args))?;

        Ok(match ctx.value(&key) {
            Some(value) => RuntimeValue::Option(Some(ValueSlot::new(value))),
            None => RuntimeValue::Option(None),
        })
    }
}

pub struct ContextDeadline;

impl NativeFunction for ContextDeadline {
    fn name(&self) -> String {
        String::from("context.raw_deadline")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ctx = resolve_context(env, pop_or_null(&mut args))?;

        Ok(match ctx.deadline() {
            Some(ms) => RuntimeValue::Option(Some(ValueSlot::new(RuntimeValue::UInt(ms as usize)))),
            None => RuntimeValue::Option(None),
        })
    }
}

pub struct ContextHasDeadline;

impl NativeFunction for ContextHasDeadline {
    fn name(&self) -> String {
        String::from("context.raw_has_deadline")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ctx = resolve_context(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(ctx.deadline().is_some()))
    }
}
