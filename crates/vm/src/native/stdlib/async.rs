use crate::{
    VM,
    error::RuntimeError,
    native::{
        NativeFunction,
        utils::{
            expect_num_args, pop_or_null, resolve_bool, resolve_channel, resolve_cond, resolve_int,
            resolve_list, resolve_mutex, resolve_waitgroup,
        },
    },
    race::{self, RaceAccessKind, RaceObjectKey, RaceObjectKind},
    value::{
        RuntimeValue, ValueSlot,
        spawn::{ChannelInner, CondState, MutexInner, WaitGroupInner},
    },
};
use calibre_parser::ast::types::ParserInnerType;
use dumpster::sync::Gc;
use std::{
    sync::{Arc, Condvar, Mutex, atomic::Ordering},
    time::Duration,
};

fn channel_key(ch: &Gc<ChannelInner>) -> RaceObjectKey {
    RaceObjectKey::from_ptr(RaceObjectKind::Channel, Gc::as_ptr(ch))
}

fn race_channel_send(ch: &Gc<ChannelInner>) {
    if let Some((context, actor)) = race::current() {
        let key = channel_key(ch);

        context.channel_send(key, &actor);
        context.access(key, RaceAccessKind::Write, &actor);
    }
}

fn race_channel_recv(ch: &Gc<ChannelInner>) {
    if let Some((context, actor)) = race::current() {
        let key = channel_key(ch);

        context.channel_recv(key, &actor);
        context.access(key, RaceAccessKind::Write, &actor);
    }
}

fn race_channel_close(ch: &Gc<ChannelInner>) {
    if let Some((context, actor)) = race::current() {
        let key = channel_key(ch);

        context.channel_close(key, &actor);
        context.access(key, RaceAccessKind::Write, &actor);
    }
}

fn race_channel_read(ch: &Gc<ChannelInner>) {
    if let Some((context, actor)) = race::current() {
        context.access(channel_key(ch), RaceAccessKind::Read, &actor);
    }
}

static SELECT_LOCK: Mutex<()> = Mutex::new(());
static SELECT_CVAR: Condvar = Condvar::new();

fn notify_select_waiters() {
    if let Ok(_guard) = SELECT_LOCK.lock() {
        SELECT_CVAR.notify_all();
    }
}

pub struct SelectWait;

impl NativeFunction for SelectWait {
    fn name(&self) -> String {
        String::from("select_wait")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let has_default = resolve_bool(env, pop_or_null(&mut args))?;
        let cases = resolve_list(env, pop_or_null(&mut args))?;

        let mut parsed: Vec<(isize, Gc<ChannelInner>, bool)> = Vec::new();
        {
            let list = cases.clone();
            let mut iter = list.iter();

            while let (Some(kind_slot), Some(chan_slot), Some(enabled_slot)) =
                (iter.next(), iter.next(), iter.next())
            {
                let kind = resolve_int(env, kind_slot.get().clone())?;
                let ch = resolve_channel(env, chan_slot.get().clone())?;
                let enabled = resolve_bool(env, enabled_slot.get().clone())?;
                parsed.push((kind, ch, enabled));
            }
        }

        loop {
            for (index, (kind, ch, enabled)) in parsed.iter().enumerate() {
                if !enabled {
                    continue;
                }

                let is_ready = if *kind == 0 {
                    ch.queue.lock().is_ok_and(|q| !q.is_empty())
                } else {
                    !ch.closed.load(Ordering::Acquire)
                };

                if is_ready {
                    return Ok(RuntimeValue::Int(index as isize));
                }
            }

            if has_default || parsed.is_empty() {
                return Ok(RuntimeValue::Int(-1));
            }

            if let Ok(guard) = SELECT_LOCK.lock() {
                match SELECT_CVAR.wait_timeout(guard, Duration::from_millis(50)) {
                    Ok((_, result)) if result.timed_out() => {
                        return Ok(RuntimeValue::Int(-2));
                    }
                    _ => {}
                }
            } else {
                return Ok(RuntimeValue::Int(-2));
            }
        }
    }
}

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
        race_channel_send(&ch);
        ch.cvar.notify_one();
        notify_select_waiters();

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
                race_channel_recv(&ch);
                return Ok(RuntimeValue::Option(Some(ValueSlot::new(value))));
            }

            if ch.closed.load(Ordering::Acquire) {
                race_channel_recv(&ch);
                return Ok(RuntimeValue::Option(None));
            }

            if let Ok(result) = ch
                .cvar
                .wait_timeout(guard, Duration::from_millis(timeout.cast_unsigned() as u64))
            {
                if result.1.timed_out() {
                    race_channel_recv(&ch);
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
        race_channel_close(&ch);
        ch.cvar.notify_all();
        notify_select_waiters();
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
        race_channel_read(&ch);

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
        expect_num_args(&args, &[1, 2])?;

        let timeout_ms = if args.len() == 2 {
            resolve_int(env, pop_or_null(&mut args))?
        } else {
            0
        };

        let wg = resolve_waitgroup(env, pop_or_null(&mut args))?;

        let finished = if timeout_ms > 0 {
            wg.wait_timeout(Some(Duration::from_millis(timeout_ms as u64)))?
        } else {
            wg.wait()?;
            true
        };

        Ok(RuntimeValue::Bool(finished))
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

pub struct CondNew;

impl NativeFunction for CondNew {
    fn name(&self) -> String {
        String::from("async.cond_new")
    }

    fn run(&self, _env: &mut VM, args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[0])?;

        Ok(RuntimeValue::from(Arc::new(CondState::default())))
    }
}

pub struct CondLock;

impl NativeFunction for CondLock {
    fn name(&self) -> String {
        String::from("async.cond_lock")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;
        cond.acquire();

        Ok(RuntimeValue::Null)
    }
}

pub struct CondUnlock;

impl NativeFunction for CondUnlock {
    fn name(&self) -> String {
        String::from("async.cond_unlock")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;
        cond.release();

        Ok(RuntimeValue::Null)
    }
}

pub struct CondTryLock;

impl NativeFunction for CondTryLock {
    fn name(&self) -> String {
        String::from("async.cond_try_lock")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(cond.try_acquire()))
    }
}

pub struct CondIsLocked;

impl NativeFunction for CondIsLocked {
    fn name(&self) -> String {
        String::from("async.cond_is_locked")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(cond.is_locked()))
    }
}

pub struct CondWait;

impl NativeFunction for CondWait {
    fn name(&self) -> String {
        String::from("async.cond_wait")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;
        cond.wait();

        Ok(RuntimeValue::Null)
    }
}

pub struct CondSignal;

impl NativeFunction for CondSignal {
    fn name(&self) -> String {
        String::from("async.cond_signal")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;
        cond.signal();

        Ok(RuntimeValue::Null)
    }
}

pub struct CondBroadcast;

impl NativeFunction for CondBroadcast {
    fn name(&self) -> String {
        String::from("async.cond_broadcast")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let cond = resolve_cond(env, pop_or_null(&mut args))?;
        cond.broadcast();

        if let Ok(subs) = cond.subscribers.lock() {
            for sub in subs.iter().cloned() {
                let _ = env.call_runtime_callable(sub, Vec::new(), false);
            }
        }

        Ok(RuntimeValue::Null)
    }
}

pub struct CondSubscribe;

impl NativeFunction for CondSubscribe {
    fn name(&self) -> String {
        String::from("async.cond_subscribe")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let f = env.resolve_value(pop_or_null(&mut args))?;
        let cond = resolve_cond(env, pop_or_null(&mut args))?;

        if let Ok(mut subs) = cond.subscribers.lock() {
            subs.push(f);
        }

        Ok(RuntimeValue::Null)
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

pub struct MutexLock;

impl NativeFunction for MutexLock {
    fn name(&self) -> String {
        String::from("async.mutex_lock")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;
        MutexInner::acquire(&m);

        Ok(RuntimeValue::Null)
    }
}

pub struct MutexUnlock;

impl NativeFunction for MutexUnlock {
    fn name(&self) -> String {
        String::from("async.mutex_unlock")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;
        m.release();

        Ok(RuntimeValue::Null)
    }
}

pub struct MutexTryLock;

impl NativeFunction for MutexTryLock {
    fn name(&self) -> String {
        String::from("async.mutex_try_lock")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(m.try_acquire()))
    }
}

pub struct MutexLocked;

impl NativeFunction for MutexLocked {
    fn name(&self) -> String {
        String::from("async.mutex_locked")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        Ok(RuntimeValue::Bool(m.is_locked()))
    }
}

pub struct MutexPeek;

impl NativeFunction for MutexPeek {
    fn name(&self) -> String {
        String::from("async.mutex_peek")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1])?;

        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        Ok(m.get_clone())
    }
}

pub struct MutexStore;

impl NativeFunction for MutexStore {
    fn name(&self) -> String {
        String::from("async.mutex_store")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[2])?;

        let value = env.resolve_value(pop_or_null(&mut args))?;
        let m = resolve_mutex(env, pop_or_null(&mut args))?;

        m.replace(value);

        Ok(RuntimeValue::Null)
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

pub struct TaskWait;

impl NativeFunction for TaskWait {
    fn name(&self) -> String {
        String::from("async.task_wait")
    }

    fn run(&self, env: &mut VM, mut args: Vec<RuntimeValue>) -> Result<RuntimeValue, RuntimeError> {
        expect_num_args(&args, &[1, 2])?;

        let timeout_ms = if args.len() == 2 {
            resolve_int(env, pop_or_null(&mut args))?
        } else {
            0
        };

        let value = env.resolve_value(pop_or_null(&mut args))?;

        if let RuntimeValue::Task(task) = value {
            if timeout_ms > 0 {
                Ok(RuntimeValue::Option(
                    task.wait_timeout(Some(Duration::from_millis(timeout_ms as u64)))?
                        .map(ValueSlot::from),
                ))
            } else {
                Ok(RuntimeValue::Option(Some(ValueSlot::from(task.wait()?))))
            }
        } else {
            Err(RuntimeError::UnexpectedTypeInConversion {
                value: Box::new(value),
                target_type: ParserInnerType::Struct(String::from("Task")),
            })
        }
    }
}
