use crate::{error::RuntimeError, value::RuntimeValue};
use dumpster::{TraceWith, Visitor, sync::Gc};
use std::{
    cell::UnsafeCell,
    collections::VecDeque,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicIsize, Ordering},
    },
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
            self.cvar.notify_all();
        }
    }

    pub fn join(&self, other: Arc<WaitGroupInner>) {
        if let Ok(mut joined) = self.joined.lock() {
            joined.push(other);
        }
    }

    pub fn wait(&self) -> Result<(), RuntimeError> {
        if let Ok(mut guard) = self.mutex.lock() {
            while self.count.load(Ordering::Acquire) > 0 {
                guard = if let Ok(x) = self.cvar.wait(guard) {
                    x
                } else {
                    return Err(RuntimeError::Io(String::from("Condvar failed waiting")));
                };
            }
        }

        if let Ok(joined) = self.joined.lock() {
            for inner in joined.iter() {
                inner.wait()?;
            }
        }

        Ok(())
    }
}

#[derive(Debug)]
pub struct TaskInner {
    pub wait_group: Arc<WaitGroupInner>,
    pub result: Mutex<Option<RuntimeValue>>,
}

impl Default for TaskInner {
    fn default() -> Self {
        let wait_group = Arc::new(WaitGroupInner::default());
        wait_group.count.store(1, Ordering::Release);

        Self {
            wait_group,
            result: Mutex::new(None),
        }
    }
}

impl TaskInner {
    pub fn set_result(&self, value: RuntimeValue) {
        if let Ok(mut guard) = self.result.lock() {
            *guard = Some(value);
        }
    }

    pub fn wait(&self) -> Result<RuntimeValue, RuntimeError> {
        self.wait_group.wait()?;
        if let Ok(guard) = self.result.lock() {
            return Ok(guard.clone().unwrap_or(RuntimeValue::Null));
        }
        Ok(RuntimeValue::Null)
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
        }

        MutexGuardInner {
            inner: gc.clone(),
            released: AtomicBool::new(false),
        }
    }

    pub fn try_lock(gc: &Gc<Self>) -> Option<MutexGuardInner> {
        let this = &**gc;
        let _guard = this.mutex.try_lock().ok()?;

        if this.locked.swap(true, Ordering::AcqRel) {
            return None;
        }

        Some(MutexGuardInner {
            inner: gc.clone(),
            released: AtomicBool::new(false),
        })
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
        }
    }

    pub fn release(&self) {
        self.locked.store(false, Ordering::Release);
        self.cvar.notify_one();
    }

    pub fn try_acquire(&self) -> bool {
        if self.mutex.try_lock().is_err() {
            return false;
        }

        !self.locked.swap(true, Ordering::AcqRel)
    }

    pub fn is_locked(&self) -> bool {
        self.locked.load(Ordering::Acquire)
    }

    pub fn try_get_clone(&self) -> Option<RuntimeValue> {
        let _guard = self.mutex.try_lock().ok()?;

        if self.locked.swap(true, Ordering::AcqRel) {
            return None;
        }

        let value = self.get_clone();
        self.locked.store(false, Ordering::Release);

        Some(value)
    }

    fn unlock(&self) {
        self.locked.store(false, Ordering::Release);
        self.cvar.notify_one();
    }

    pub fn get_clone(&self) -> RuntimeValue {
        unsafe { (*self.value.get()).clone() }
    }

    pub fn replace(&self, value: RuntimeValue) {
        unsafe {
            let ptr = self.value.get();
            std::ptr::replace(ptr, value);
        };
    }

    pub fn get_mut_unsafe(&self) -> &'static mut RuntimeValue {
        unsafe { &mut *self.value.get() }
    }

    fn set_value(&self, value: RuntimeValue) -> RuntimeValue {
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
