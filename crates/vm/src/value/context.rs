use crate::{
    native::utils::now_unix_ms,
    race::{self, RaceAccessKind, RaceObjectKey, RaceObjectKind},
    value::{RuntimeValue, host_wrap, spawn::ChannelInner},
};
use dumpster::sync::Gc;
use dumpster::{TraceWith, Visitor};
use rustc_hash::FxHashMap;
use std::{
    fmt::{Debug, Display},
    hash::{Hash, Hasher},
    sync::{
        Arc, Weak,
        atomic::{AtomicBool, Ordering},
    },
    time::Duration,
};
use wasm_sync::Mutex;
use wasm_thread as thread;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ContextReason {
    Canceled,
    DeadlineExceeded,
}

impl Display for ContextReason {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            ContextReason::Canceled => write!(f, "context canceled"),
            ContextReason::DeadlineExceeded => write!(f, "context deadline exceeded"),
        }
    }
}

#[derive(Debug, Default)]
pub struct ContextState {
    cancelled: AtomicBool,
    reason: Mutex<Option<ContextReason>>,
    done: Gc<ChannelInner>,
    deadline_unix_ms: Mutex<Option<u64>>,
    parent: Mutex<Option<Weak<ContextState>>>,
    children: Mutex<Vec<Weak<ContextState>>>,
    values: Mutex<FxHashMap<String, RuntimeValue>>,
}

impl From<Arc<ContextState>> for RuntimeValue {
    fn from(value: Arc<ContextState>) -> Self {
        RuntimeValue::Host(host_wrap(Mutex::new(ContextInner::new(value))))
    }
}

impl From<ContextState> for RuntimeValue {
    fn from(value: ContextState) -> Self {
        RuntimeValue::from(Arc::new(value))
    }
}

impl ContextState {
    pub fn new() -> Arc<Self> {
        Arc::new(Self::default())
    }

    pub fn child_of(parent: &Arc<Self>) -> Arc<Self> {
        let state = Self::new();

        if let Ok(mut slot) = state.parent.lock() {
            *slot = Some(Arc::downgrade(parent));
        }

        if let Ok(mut children) = parent.children.lock() {
            children.push(Arc::downgrade(&state));
        }

        if parent.is_cancelled()
            && let Some(reason) = parent.reason()
        {
            state.cancel(reason);
        }

        state
    }

    pub fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
    }

    pub fn reason(&self) -> Option<ContextReason> {
        self.reason.lock().ok().and_then(|r| *r)
    }

    pub fn done(&self) -> Gc<ChannelInner> {
        self.done.clone()
    }

    pub fn cancel(&self, reason: ContextReason) {
        if self.cancelled.swap(true, Ordering::AcqRel) {
            return;
        }

        if let Ok(mut slot) = self.reason.lock() {
            *slot = Some(reason);
        }

        if let Ok(mut queue) = self.done.queue.lock() {
            queue.push_back(RuntimeValue::Str(reason.to_string()));
        }

        self.done.closed.store(true, Ordering::Release);
        self.done.cvar.notify_all();

        if let Some((context, actor)) = race::current() {
            let done_key = RaceObjectKey::from_ptr(RaceObjectKind::Channel, Gc::as_ptr(&self.done));

            context.channel_send(done_key, &actor);
            context.channel_close(done_key, &actor);
            context.access(done_key, RaceAccessKind::Write, &actor);

            RaceObjectKey::from_ptr(RaceObjectKind::Context, self).access(RaceAccessKind::Write);
        }

        let children = self
            .children
            .lock()
            .map(|c| c.iter().filter_map(Weak::upgrade).collect::<Vec<_>>())
            .unwrap_or_default();

        for child in children {
            child.cancel(reason);
        }
    }

    pub fn set_deadline(&self, unix_ms: u64) {
        if let Ok(mut slot) = self.deadline_unix_ms.lock() {
            *slot = Some(unix_ms);
        }
    }

    pub fn deadline(&self) -> Option<u64> {
        self.deadline_unix_ms.lock().ok().and_then(|d| *d)
    }

    pub fn set_value(&self, key: String, value: RuntimeValue) {
        RaceObjectKey::from_ptr(RaceObjectKind::Context, self).access(RaceAccessKind::Write);

        if let Ok(mut values) = self.values.lock() {
            values.insert(key, value);
        }
    }

    pub fn value(&self, key: &str) -> Option<RuntimeValue> {
        RaceObjectKey::from_ptr(RaceObjectKind::Context, self).access(RaceAccessKind::Read);

        if let Ok(values) = self.values.lock()
            && let Some(value) = values.get(key)
        {
            return Some(value.clone());
        }

        let parent = self
            .parent
            .lock()
            .ok()
            .and_then(|p| p.as_ref().and_then(Weak::upgrade));

        if let Some(parent) = parent {
            return parent.value(key);
        }

        None
    }

    pub fn spawn_deadline_timer(self: &Arc<Self>, unix_ms: u64) {
        let now_ms = now_unix_ms();

        let remaining = unix_ms.saturating_sub(now_ms);

        if remaining == 0 {
            self.cancel(ContextReason::DeadlineExceeded);
            return;
        }

        let state = self.clone();

        let _ = thread::spawn(move || {
            thread::sleep(Duration::from_millis(remaining));

            if !state.is_cancelled() {
                state.cancel(ContextReason::DeadlineExceeded);
            }
        });
    }
}

#[derive(Debug, Default)]
pub struct ContextInner {
    pub state: Arc<ContextState>,
}

impl Hash for ContextInner {
    fn hash<H: Hasher>(&self, state: &mut H) {
        Arc::as_ptr(&self.state).hash(state);
    }
}

impl ContextInner {
    pub fn new(state: Arc<ContextState>) -> Self {
        Self { state }
    }

    pub fn with_cancel(parent: &ContextInner) -> Self {
        Self::new(ContextState::child_of(&parent.state))
    }

    pub fn with_deadline(parent: &ContextInner, unix_ms: u64) -> Self {
        let state = ContextState::child_of(&parent.state);

        state.set_deadline(unix_ms);
        state.spawn_deadline_timer(unix_ms);

        Self::new(state)
    }
}

unsafe impl<V: Visitor> TraceWith<V> for ContextState {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        if let Ok(values) = self.values.try_lock() {
            for value in values.values() {
                value.accept(visitor)?;
            }
        }

        Ok(())
    }
}

unsafe impl<V: Visitor> TraceWith<V> for ContextInner {
    fn accept(&self, visitor: &mut V) -> Result<(), ()> {
        self.state.accept(visitor)
    }
}
