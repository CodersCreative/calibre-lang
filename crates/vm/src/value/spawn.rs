use crate::{
    error::RuntimeError,
    race::{self, RaceAccessKind, RaceActor, RaceObjectKey, RaceObjectKind},
    value::RuntimeValue,
};
use dumpster::{TraceWith, Visitor, sync::Gc};
use std::{
    cell::UnsafeCell,
    collections::VecDeque,
    hash::{Hash, Hasher},
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicIsize, AtomicUsize, Ordering},
    },
    time::Duration,
};
use wasm_sync::{Condvar, Mutex};

#[derive(Debug, Default)]
pub struct ChannelInner {
    pub queue: Mutex<VecDeque<RuntimeValue>>,
    pub closed: AtomicBool,
    pub cvar: Condvar,
}

unsafe impl<V: Visitor> TraceWith<V> for ChannelInner {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        if let Ok(queue) = self.queue.try_lock() {
            for item in queue.iter() {
                item.accept(visitor)?;
            }
        }
        Ok(())
    }
}

#[derive(Debug, Default)]
pub struct WaitGroupInner {
    pub count: AtomicIsize,
    pub mutex: Mutex<()>,
    pub cvar: Condvar,
    pub joined: Mutex<Vec<Arc<WaitGroupInner>>>,
}

impl WaitGroupInner {
    pub fn done(&self) {
        let remaining = self.count.fetch_sub(1, Ordering::AcqRel) - 1;
        if remaining <= 0 {
            RaceObjectKey::from_ptr(RaceObjectKind::WaitGroup, self).publish();
            RaceObjectKey::from_ptr(RaceObjectKind::WaitGroup, self).access(RaceAccessKind::Write);
            self.cvar.notify_all();
        }
    }

    pub fn join(&self, other: Arc<WaitGroupInner>) {
        if let Ok(mut joined) = self.joined.lock() {
            joined.push(other);
        }
    }

    pub fn wait(&self) -> Result<(), RuntimeError> {
        self.wait_inner(None).map(|_| ())
    }

    pub fn wait_timeout(&self, timeout: Option<Duration>) -> Result<bool, RuntimeError> {
        self.wait_inner(timeout.map(|d| std::time::Instant::now() + d))
    }

    fn remaining(deadline: Option<std::time::Instant>) -> Option<Duration> {
        deadline.map(|d| d.saturating_duration_since(std::time::Instant::now()))
    }

    fn wait_inner(&self, deadline: Option<std::time::Instant>) -> Result<bool, RuntimeError> {
        let mut guard = self
            .mutex
            .lock()
            .map_err(|_| RuntimeError::Io(String::from("Mutex poisoned")))?;

        loop {
            if self.count.load(Ordering::Acquire) <= 0 {
                break;
            }

            let remaining = Self::remaining(deadline);
            if remaining.is_some_and(|r| r.is_zero()) {
                return Ok(false);
            }

            match remaining {
                Some(d) => {
                    let (g, result) = self
                        .cvar
                        .wait_timeout(guard, d)
                        .map_err(|_| RuntimeError::Io(String::from("Condvar failed waiting")))?;

                    guard = g;

                    if result.timed_out() && self.count.load(Ordering::Acquire) > 0 {
                        return Ok(false);
                    }
                }
                None => {
                    guard = self
                        .cvar
                        .wait(guard)
                        .map_err(|_| RuntimeError::Io(String::from("Condvar failed waiting")))?;
                }
            }
        }

        RaceObjectKey::from_ptr(RaceObjectKind::WaitGroup, self).wait_all();
        RaceObjectKey::from_ptr(RaceObjectKind::WaitGroup, self).access(RaceAccessKind::Read);

        drop(guard);

        if let Ok(joined) = self.joined.lock() {
            for inner in joined.iter() {
                if !inner.wait_inner(deadline)? {
                    return Ok(false);
                }
            }
        }

        Ok(true)
    }
}

#[derive(Debug)]
pub struct TaskInner {
    pub wait_group: Arc<WaitGroupInner>,
    pub result: Mutex<Option<RuntimeValue>>,
    pub(crate) race_actor: Mutex<Option<RaceActor>>,
}

impl Default for TaskInner {
    fn default() -> Self {
        let wait_group = Arc::new(WaitGroupInner::default());
        wait_group.count.store(1, Ordering::Release);

        Self {
            wait_group,
            result: Mutex::new(None),
            race_actor: Mutex::new(None),
        }
    }
}

impl TaskInner {
    pub(crate) fn set_race_actor(&self, actor: RaceActor) {
        if let Ok(mut guard) = self.race_actor.lock() {
            *guard = Some(actor);
        }
    }

    pub fn set_result(&self, value: RuntimeValue) {
        if let Ok(mut guard) = self.result.lock() {
            *guard = Some(value);
        }

        RaceObjectKey::from_ptr(RaceObjectKind::Task, self).access(RaceAccessKind::Write);
        RaceObjectKey::from_ptr(RaceObjectKind::Task, self).publish();
    }

    pub fn wait(&self) -> Result<RuntimeValue, RuntimeError> {
        Ok(self.wait_timeout(None)?.unwrap_or(RuntimeValue::Null))
    }

    pub fn wait_timeout(
        &self,
        timeout: Option<Duration>,
    ) -> Result<Option<RuntimeValue>, RuntimeError> {
        if !self.wait_group.wait_timeout(timeout)? {
            return Ok(None);
        }

        let result = if let Ok(guard) = self.result.lock() {
            guard.clone()
        } else {
            None
        };

        RaceObjectKey::from_ptr(RaceObjectKind::Task, self).wait_all();
        RaceObjectKey::from_ptr(RaceObjectKind::Task, self).access(RaceAccessKind::Read);

        if let (Some((context, actor)), Ok(child)) = (race::current(), self.race_actor.lock())
            && let Some(child) = child.as_ref()
        {
            context.join(child, &actor);
        }

        Ok(result)
    }
}

unsafe impl<V: Visitor> TraceWith<V> for TaskInner {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        if let Ok(guard) = self.result.lock()
            && let Some(value) = guard.as_ref()
        {
            value.accept(visitor)?;
        }
        Ok(())
    }
}

#[derive(Debug, Default)]
pub struct CondState {
    pub locked: AtomicBool,
    pub lock_mutex: Mutex<()>,
    pub lock_cvar: Condvar,
    pub epoch: AtomicUsize,
    pub pending: AtomicUsize,
    pub wait_mutex: Mutex<()>,
    pub cvar: Condvar,
    pub subscribers: Mutex<Vec<RuntimeValue>>,
}

impl CondState {
    fn try_claim(&self, baseline: usize) -> bool {
        loop {
            let pending = self.pending.load(Ordering::Acquire);

            if pending <= baseline {
                return false;
            }

            if self
                .pending
                .compare_exchange(pending, pending - 1, Ordering::AcqRel, Ordering::Acquire)
                .is_ok()
            {
                return true;
            }
        }
    }

    pub fn acquire(&self) {
        loop {
            if self
                .locked
                .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
                .is_ok()
            {
                RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).lock();
                return;
            }

            if let Ok(mut guard) = self.lock_mutex.lock() {
                while self.locked.load(Ordering::Acquire) {
                    guard = match self.lock_cvar.wait(guard) {
                        Ok(x) => x,
                        Err(_) => return,
                    };
                }

                self.locked.store(true, Ordering::Release);
                RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).lock();
                return;
            }
        }
    }

    pub fn release(&self) {
        self.locked.store(false, Ordering::Release);
        RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).unlock();
        self.lock_cvar.notify_one();
    }

    pub fn try_acquire(&self) -> bool {
        if !(self.lock_mutex.try_lock().is_ok() && !self.locked.swap(true, Ordering::AcqRel)) {
            return false;
        }

        RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).lock();
        true
    }

    pub fn is_locked(&self) -> bool {
        self.locked.load(Ordering::Acquire)
    }

    pub fn wait(&self) {
        let epoch = self.epoch.load(Ordering::Acquire);
        let baseline = self.pending.load(Ordering::Acquire);

        self.release();

        if let Ok(mut guard) = self.wait_mutex.lock() {
            loop {
                if self.epoch.load(Ordering::Acquire) != epoch || self.try_claim(baseline) {
                    break;
                }

                guard = match self.cvar.wait_timeout(guard, Duration::from_millis(50)) {
                    Ok((g, _)) => g,
                    Err(_) => break,
                };
            }
        }

        self.acquire();
        RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).access(RaceAccessKind::Read);
    }

    pub fn signal(&self) {
        self.pending.fetch_add(1, Ordering::AcqRel);
        RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).access(RaceAccessKind::Write);
        self.cvar.notify_one();
    }

    pub fn broadcast(&self) {
        self.epoch.fetch_add(1, Ordering::AcqRel);
        RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).publish();
        RaceObjectKey::from_ptr(RaceObjectKind::Cond, self).access(RaceAccessKind::Write);
        self.cvar.notify_all();
    }
}

#[derive(Debug)]
pub struct CondInner {
    pub state: Arc<CondState>,
}

impl Hash for CondInner {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Arc::as_ptr(&self.state).hash(state);
    }
}

impl CondInner {
    pub fn new(state: Arc<CondState>) -> Self {
        Self { state }
    }
}

unsafe impl<V: Visitor> TraceWith<V> for CondInner {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        if let Ok(subs) = self.state.subscribers.try_lock() {
            for sub in subs.iter() {
                sub.accept(visitor)?;
            }
        }

        Ok(())
    }
}

impl From<Arc<CondState>> for RuntimeValue {
    fn from(value: Arc<CondState>) -> Self {
        RuntimeValue::Host(crate::value::host_wrap(std::sync::Mutex::new(
            CondInner::new(value),
        )))
    }
}

#[derive(Debug)]
pub struct MutexInner {
    locked: AtomicBool,
    mutex: Mutex<()>,
    cvar: Condvar,
    value: UnsafeCell<RuntimeValue>,
}

unsafe impl Send for MutexInner {}
unsafe impl Sync for MutexInner {}

impl MutexInner {
    pub fn new(value: RuntimeValue) -> Self {
        Self {
            locked: AtomicBool::new(false),
            mutex: Mutex::new(()),
            cvar: Condvar::new(),
            value: UnsafeCell::new(value),
        }
    }

    pub fn lock(gc: &Gc<Self>) -> MutexGuardInner {
        let this = &**gc;
        if let Ok(mut guard) = this.mutex.lock() {
            while this.locked.load(Ordering::Acquire) {
                guard = if let Ok(x) = this.cvar.wait(guard) {
                    x
                } else {
                    return MutexGuardInner {
                        inner: gc.clone(),
                        released: AtomicBool::new(false),
                    };
                }
            }

            this.locked.store(true, Ordering::Release);
            RaceObjectKey::from_ptr(RaceObjectKind::Mutex, this).lock();
        }

        MutexGuardInner {
            inner: gc.clone(),
            released: AtomicBool::new(false),
        }
    }

    pub fn acquire(gc: &Gc<Self>) {
        let this = &**gc;
        if let Ok(mut guard) = this.mutex.lock() {
            while this.locked.load(Ordering::Acquire) {
                guard = if let Ok(x) = this.cvar.wait(guard) {
                    x
                } else {
                    return;
                };
            }

            this.locked.store(true, Ordering::Release);
            RaceObjectKey::from_ptr(RaceObjectKind::Mutex, this).lock();
        }
    }

    pub fn release(&self) {
        self.locked.store(false, Ordering::Release);
        RaceObjectKey::from_ptr(RaceObjectKind::Mutex, self).unlock();
        self.cvar.notify_one();
    }

    pub fn try_acquire(&self) -> bool {
        if self.mutex.try_lock().is_err() {
            return false;
        }

        if self.locked.swap(true, Ordering::AcqRel) {
            return false;
        }

        RaceObjectKey::from_ptr(RaceObjectKind::Mutex, self).lock();
        true
    }

    pub fn is_locked(&self) -> bool {
        self.locked.load(Ordering::Acquire)
    }

    pub fn try_get_clone(&self) -> Option<RuntimeValue> {
        let _guard = self.mutex.try_lock().ok()?;

        if self.locked.swap(true, Ordering::AcqRel) {
            return None;
        }

        RaceObjectKey::from_ptr(RaceObjectKind::Mutex, self).lock();
        let value = self.get_clone();
        self.locked.store(false, Ordering::Release);
        RaceObjectKey::from_ptr(RaceObjectKind::Mutex, self).unlock();

        Some(value)
    }

    fn unlock(&self) {
        self.locked.store(false, Ordering::Release);
        RaceObjectKey::from_ptr(RaceObjectKind::Mutex, self).unlock();
        self.cvar.notify_one();
    }

    pub fn get_clone(&self) -> RuntimeValue {
        RaceObjectKey::from_ptr(
            RaceObjectKind::MutexPayload,
            self.value.get() as *const RuntimeValue,
        )
        .access(RaceAccessKind::Read);

        unsafe { (*self.value.get()).clone() }
    }

    pub fn replace(&self, value: RuntimeValue) {
        RaceObjectKey::from_ptr(
            RaceObjectKind::MutexPayload,
            self.value.get() as *const RuntimeValue,
        )
        .access(RaceAccessKind::Write);

        unsafe {
            let ptr = self.value.get();
            std::ptr::replace(ptr, value);
        };
    }

    pub fn get_mut_unsafe(&self) -> &'static mut RuntimeValue {
        RaceObjectKey::from_ptr(
            RaceObjectKind::MutexPayload,
            self.value.get() as *const RuntimeValue,
        )
        .access(RaceAccessKind::Write);

        unsafe { &mut *self.value.get() }
    }

    fn set_value(&self, value: RuntimeValue) -> RuntimeValue {
        RaceObjectKey::from_ptr(
            RaceObjectKind::MutexPayload,
            self.value.get() as *const RuntimeValue,
        )
        .access(RaceAccessKind::Write);

        unsafe {
            let ptr = self.value.get();
            std::ptr::replace(ptr, value)
        }
    }
}

unsafe impl<V: Visitor> TraceWith<V> for MutexInner {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        if let Some(value) = self.try_get_clone() {
            value.accept(visitor)?;
        }
        Ok(())
    }
}

unsafe impl<V: Visitor> TraceWith<V> for MutexGuardInner {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        self.inner.accept(visitor)
    }
}

#[derive(Debug)]
pub struct MutexGuardInner {
    inner: Gc<MutexInner>,
    released: AtomicBool,
}

impl MutexGuardInner {
    pub fn unlocked(inner: Gc<MutexInner>) -> Self {
        Self {
            inner,
            released: AtomicBool::new(true),
        }
    }

    pub fn get_clone(&self) -> RuntimeValue {
        self.inner.get_clone()
    }

    pub fn get_mut_unsafe(&self) -> &'static mut RuntimeValue {
        self.inner.get_mut_unsafe()
    }

    pub fn set_value(&self, value: RuntimeValue) -> RuntimeValue {
        self.inner.set_value(value)
    }
}

impl Drop for MutexGuardInner {
    fn drop(&mut self) {
        if !self.released.swap(true, Ordering::AcqRel) {
            self.inner.unlock();
        }
    }
}
