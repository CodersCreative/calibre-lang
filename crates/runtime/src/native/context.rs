use crate::{
    native::r#async::{ChannelState, calibre_channel_new},
    scheduler,
    values::{
        Value, ValueTag, aggregate::GcAggregate, enums::calibre_option_none, host::GcHost,
        string::GcString,
    },
};
use rustc_hash::FxHashMap;
use std::{
    fmt::{self, Debug, Display},
    hash::{Hash, Hasher},
    sync::atomic::{AtomicBool, Ordering},
    time::{Duration, SystemTime, UNIX_EPOCH},
};
use wasm_sync::Mutex;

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

pub struct ContextState {
    cancelled: AtomicBool,
    reason: Mutex<Option<ContextReason>>,
    done: *mut GcHost,
    deadline_unix_ms: Mutex<Option<u64>>,
    parent: Mutex<Option<*mut GcHost>>,
    children: Mutex<Vec<*mut GcHost>>,
    values: Mutex<FxHashMap<String, Value>>,
}

impl Default for ContextState {
    fn default() -> Self {
        Self {
            cancelled: AtomicBool::new(false),
            reason: Mutex::new(None),
            done: calibre_channel_new(),
            deadline_unix_ms: Mutex::new(None),
            parent: Mutex::new(None),
            children: Mutex::new(Vec::new()),
            values: Mutex::new(FxHashMap::default()),
        }
    }
}

unsafe impl Send for ContextState {}
unsafe impl Sync for ContextState {}

impl Debug for ContextState {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("ContextState")
    }
}

impl Hash for ContextState {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

impl ContextState {
    fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<ContextState>(ptr)
    }

    fn is_cancelled(&self) -> bool {
        self.cancelled.load(Ordering::Acquire)
    }

    fn reason(&self) -> Option<ContextReason> {
        self.reason.lock().ok().and_then(|r| *r)
    }

    fn cancel(&self, reason: ContextReason) {
        if self.cancelled.swap(true, Ordering::AcqRel) {
            return;
        }

        if let Ok(mut slot) = self.reason.lock() {
            *slot = Some(reason);
        }

        if let Some(ch) = ChannelState::from_ptr(self.done) {
            if let Ok(mut queue) = ch.queue.lock() {
                queue.push_back(Value::string(reason.to_string()));
            }

            ch.closed.store(true, Ordering::Release);
            ch.cvar.notify_all();
        }

        scheduler::wake_all(self.done as usize);

        let children = self.children.lock().map(|c| c.clone()).unwrap_or_default();

        for child in children {
            if let Some(state) = Self::from_ptr(child) {
                state.cancel(reason);
            }
        }
    }

    fn child_host(parent: *mut GcHost) -> *mut GcHost {
        let state = Self::default();

        if let Ok(mut slot) = state.parent.lock() {
            *slot = Some(parent);
        }

        let host = GcHost::new(state).alloc();

        if let Some(parent_state) = Self::from_ptr(parent) {
            if let Ok(mut children) = parent_state.children.lock() {
                children.push(host);
            }

            if parent_state.is_cancelled()
                && let Some(reason) = parent_state.reason()
                && let Some(child_state) = Self::from_ptr(host)
            {
                child_state.cancel(reason);
            }
        }

        host
    }

    fn value(&self, key: &str) -> Option<Value> {
        if let Ok(values) = self.values.lock()
            && let Some(value) = values.get(key)
        {
            return Some(value.clone());
        }

        let parent = self.parent.lock().ok().and_then(|p| *p);

        if let Some(parent) = parent
            && let Some(state) = Self::from_ptr(parent)
        {
            return state.value(key);
        }

        None
    }

    fn deadline(&self) -> Option<u64> {
        self.deadline_unix_ms.lock().ok().and_then(|d| *d)
    }

    fn set_deadline_and_timer(&self, host: *mut GcHost, unix_ms: u64) {
        if let Ok(mut slot) = self.deadline_unix_ms.lock() {
            *slot = Some(unix_ms);
        }

        let now_ms = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .map(|d| d.as_millis() as u64)
            .unwrap_or(0);

        let remaining = unix_ms.saturating_sub(now_ms);

        if remaining == 0 {
            self.cancel(ContextReason::DeadlineExceeded);
            return;
        }

        spawn_deadline_timer(host as usize, remaining);
    }
}

#[cfg(not(target_arch = "wasm32"))]
fn spawn_deadline_timer(host: usize, remaining_ms: u64) {
    use may::coroutine;

    let spawned = unsafe {
        coroutine::Builder::new()
            .name("calibre-context-timer".to_string())
            .spawn(move || {
                coroutine::sleep(Duration::from_millis(remaining_ms));

                let ptr = host as *mut GcHost;

                if let Some(state) = ContextState::from_ptr(ptr)
                    && !state.is_cancelled()
                {
                    state.cancel(ContextReason::DeadlineExceeded);
                }
            })
    };

    if spawned.is_err() {
        let _ = std::thread::Builder::new()
            .name("calibre-context-timer".to_string())
            .spawn(move || {
                std::thread::sleep(Duration::from_millis(remaining_ms));

                let ptr = host as *mut GcHost;

                if let Some(state) = ContextState::from_ptr(ptr)
                    && !state.is_cancelled()
                {
                    state.cancel(ContextReason::DeadlineExceeded);
                }
            });
    }
}

#[cfg(target_arch = "wasm32")]
fn spawn_deadline_timer(host: usize, remaining_ms: u64) {
    rayon::spawn(move || {
        std::thread::sleep(Duration::from_millis(remaining_ms));

        let ptr = host as *mut GcHost;

        if let Some(state) = ContextState::from_ptr(ptr)
            && !state.is_cancelled()
        {
            state.cancel(ContextReason::DeadlineExceeded);
        }
    });
}

fn key_from_ptr(ptr: *mut GcString) -> Option<String> {
    if ptr.is_null() {
        return None;
    }

    Some(unsafe { (*ptr).data.clone() })
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_background() -> *mut GcHost {
    GcHost::new(ContextState::default()).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_with_cancel(parent: *mut GcHost) -> *mut GcHost {
    ContextState::child_host(parent)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_with_timeout(
    parent: *mut GcHost,
    timeout_ms: u64,
) -> *mut GcHost {
    let host = ContextState::child_host(parent);

    let now_ms = SystemTime::now()
        .duration_since(UNIX_EPOCH)
        .map(|d| d.as_millis() as u64)
        .unwrap_or(0);

    let deadline = now_ms.saturating_add(timeout_ms);

    if let Some(state) = ContextState::from_ptr(host) {
        state.set_deadline_and_timer(host, deadline);
    }

    host
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_with_deadline(parent: *mut GcHost, unix_ms: u64) -> *mut GcHost {
    let host = ContextState::child_host(parent);

    if let Some(state) = ContextState::from_ptr(host) {
        state.set_deadline_and_timer(host, unix_ms);
    }

    host
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_with_value(
    parent: *mut GcHost,
    key: *mut GcString,
    tag: ValueTag,
    payload: i64,
) -> *mut GcHost {
    let host = ContextState::child_host(parent);

    if let (Some(state), Some(key)) = (ContextState::from_ptr(host), key_from_ptr(key))
        && let Ok(mut values) = state.values.lock()
    {
        values.insert(key, Value::from_tag(tag, payload));
    }

    host
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_cancel(host: *mut GcHost) {
    if let Some(state) = ContextState::from_ptr(host) {
        state.cancel(ContextReason::Canceled);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_done(host: *mut GcHost) -> *mut GcHost {
    ContextState::from_ptr(host)
        .map(|state| state.done)
        .unwrap_or(std::ptr::null_mut())
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_err(host: *mut GcHost) -> *mut GcAggregate {
    let Some(state) = ContextState::from_ptr(host) else {
        return calibre_option_none();
    };

    match state.reason() {
        Some(reason) => Value::string(reason.to_string()).some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_value(host: *mut GcHost, key: *mut GcString) -> *mut GcAggregate {
    let Some(state) = ContextState::from_ptr(host) else {
        return calibre_option_none();
    };

    let Some(key) = key_from_ptr(key) else {
        return calibre_option_none();
    };

    match state.value(&key) {
        Some(value) => value.some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_deadline(host: *mut GcHost) -> *mut GcAggregate {
    let Some(state) = ContextState::from_ptr(host) else {
        return calibre_option_none();
    };

    match state.deadline() {
        Some(ms) => Value::UInt(ms).some(),
        None => calibre_option_none(),
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_context_has_deadline(host: *mut GcHost) -> bool {
    ContextState::from_ptr(host).is_some_and(|state| state.deadline().is_some())
}
