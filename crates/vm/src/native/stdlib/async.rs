use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{
            expect_num_args, pop_or_null, resolve_channel, resolve_int, resolve_mutex,
            resolve_waitgroup,
        },
    },
    value::{
        RuntimeValue, ValueSlot,
        spawn::{ChannelInner, MutexGuardInner, MutexInner, WaitGroupInner},
    },
};
use dumpster::sync::Gc;
use std::{
    sync::{Arc, atomic::Ordering},
    time::Duration,
};

pub struct ChannelNew;

impl NativeFunction for ChannelNew {
    fn name(&self) -> String {
        String::from("async.channel_new")
    }

    fn run(&self, _env: &mut VM, _args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        Ok(RuntimeValue::Channel(Gc::new(ChannelInner::default())))
    }
}

pub struct ChannelSend;

impl NativeFunction for ChannelSend {
    fn name(&self) -> String {
        String::from("async.channel_send")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = env.resolve_value(pop_or_null(&mut args))?;
        let ch = resolve_channel(env, pop_or_null(&mut args))?;

        let Ok(mut queue) = ch.queue.lock() else {
            return Ok(RuntimeValue::Bool(false));
        };

        if ch.closed.load(Ordering::Acquire) {
            return Ok(RuntimeValue::Bool(false));
        }

        queue.push_back(value);
        ch.cvar.notify_one();

        Ok(RuntimeValue::Bool(true))
    }
}

pub struct ChannelGet;

impl NativeFunction for ChannelGet {
    fn name(&self) -> String {
        String::from("async.channel_get")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let timeout = resolve_int(env, pop_or_null(&mut args))?;
        let ch = resolve_channel(env, pop_or_null(&mut args))?;

        let mut guard = if let Ok(x) = ch.queue.lock() {
            x
        } else {
            return Ok(RuntimeValue::Option(None));
        };

        loop {
            if let Some(value) = guard.pop_front() {
                return Ok(RuntimeValue::Option(Some(ValueSlot::new(value))));
            }

            if ch.closed.load(Ordering::Acquire) {
                return Ok(RuntimeValue::Option(None));
            }

            if let Ok(result) = ch
                .cvar
                .wait_timeout(guard, Duration::from_millis(timeout.cast_unsigned() as u64))
            {
                if result.1.timed_out() {
                    return Ok(RuntimeValue::Option(None));
                }

                guard = result.0
            } else {
                return Ok(RuntimeValue::Option(None));
            }
        }
    }
}

pub struct ChannelClose;

impl NativeFunction for ChannelClose {
    fn name(&self) -> String {
        String::from("async.channel_close")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ch = resolve_channel(env, pop_or_null(&mut args))?;

        ch.closed.store(true, Ordering::Release);
        ch.cvar.notify_all();
        Ok(RuntimeValue::Null)
    }
}

pub struct ChannelClosed;

impl NativeFunction for ChannelClosed {
    fn name(&self) -> String {
        String::from("async.channel_closed")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let ch = resolve_channel(env, pop_or_null(&mut args))?;

        if !ch.closed.load(Ordering::Acquire) {
            return Ok(RuntimeValue::Bool(false));
        }

        let empty = ch.queue.lock().is_ok_and(|x| x.is_empty());

        Ok(RuntimeValue::Bool(empty))
    }
}

pub struct WaitGroupNew;

impl NativeFunction for WaitGroupNew {
    fn name(&self) -> String {
        String::from("async.waitgroup_new")
    }

    fn run(&self, _env: &mut VM, _args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        Ok(RuntimeValue::WaitGroup(Arc::new(WaitGroupInner::default())))
    }
}

pub struct WaitGroupRawAdd;

impl NativeFunction for WaitGroupRawAdd {
    fn name(&self) -> String {
        String::from("async.waitgroup_raw_add")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = resolve_int(env, pop_or_null(&mut args))?;
        let wg = resolve_waitgroup(env, pop_or_null(&mut args))?;

        wg.count.fetch_add(value, Ordering::AcqRel);

        Ok(RuntimeValue::Null)
    }
}

pub struct WaitGroupRawDone;

impl NativeFunction for WaitGroupRawDone {
    fn name(&self) -> String {
        String::from("async.waitgroup_raw_done")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let wg = resolve_waitgroup(env, pop_or_null(&mut args))?;

        wg.done();

        Ok(RuntimeValue::Null)
    }
}

pub struct WaitGroupJoin;

impl NativeFunction for WaitGroupJoin {
    fn name(&self) -> String {
        String::from("async.waitgroup_join")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let other = resolve_waitgroup(env, pop_or_null(&mut args))?;
        let wg = resolve_waitgroup(env, pop_or_null(&mut args))?;

        wg.join(other);

        Ok(RuntimeValue::Null)
    }
}

pub struct WaitGroupWait;

impl NativeFunction for WaitGroupWait {
    fn name(&self) -> String {
        String::from("async.waitgroup_wait")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let wg = resolve_waitgroup(env, pop_or_null(&mut args))?;

        wg.wait()?;
        Ok(RuntimeValue::Null)
    }
}

pub struct WaitGroupCount;

impl NativeFunction for WaitGroupCount {
    fn name(&self) -> String {
        String::from("async.waitgroup_count")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let wg = resolve_waitgroup(env, pop_or_null(&mut args))?;

        let count = wg.count.load(Ordering::Acquire);
        Ok(RuntimeValue::Int(count))
    }
}

pub struct MutexNew;

impl NativeFunction for MutexNew {
    fn name(&self) -> String {
        String::from("async.mutex_new")
    }

    fn run(
        &self,
        _env: &mut VM,
        mut args: Vec<RuntimeValue>,
    ) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let value = pop_or_null(&mut args);

        Ok(RuntimeValue::Mutex(Gc::new(MutexInner::new(value))))
    }
}

pub struct MutexGet;

impl NativeFunction for MutexGet {
    fn name(&self) -> String {
        String::from("async.mutex_get")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;
        let guard = MutexInner::lock(&m);

        Ok(guard.get_clone())
    }
}

pub struct MutexSet;

impl NativeFunction for MutexSet {
    fn name(&self) -> String {
        String::from("async.mutex_set")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = pop_or_null(&mut args);
        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        let guard = MutexInner::lock(&m);
        Ok(guard.set_value(value))
    }
}

pub struct MutexWith;

impl NativeFunction for MutexWith {
    fn name(&self) -> String {
        String::from("async.mutex_with")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let func = pop_or_null(&mut args);
        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        let guard = MutexInner::lock(&m);
        let current = guard.get_clone();

        let result = env.call_runtime_callable(func, vec![current], true)?;

        guard.set_value(result.clone());
        Ok(result)
    }
}

pub struct MutexWrite;

impl NativeFunction for MutexWrite {
    fn name(&self) -> String {
        String::from("async.mutex_write")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::MutexGuard(Arc::new(
            MutexGuardInner::unlocked(m),
        )))
    }
}
