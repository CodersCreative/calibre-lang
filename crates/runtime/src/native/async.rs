use crate::{
    scheduler::{self, BlockResult},
    values::{
        Value, ValueTag,
        aggregate::{GcAggregate, calibre_aggregate_get_field, calibre_dyn_box},
        closure::calibre_fn_entry,
        enums::calibre_option_none,
        host::GcHost,
    },
};
use std::{
    cell::UnsafeCell,
    collections::VecDeque,
    fmt::{self, Debug},
    hash::{Hash, Hasher},
    sync::atomic::{AtomicBool, AtomicIsize, AtomicUsize, Ordering},
    time::Duration,
};

pub const SELECT_WAIT_KEY: usize = usize::MAX;
use wasm_sync::{Condvar, Mutex};

pub struct ChannelState {
    pub queue: Mutex<VecDeque<Value>>,
    pub closed: AtomicBool,
    pub cvar: Condvar,
}

unsafe impl Send for ChannelState {}
unsafe impl Sync for ChannelState {}

impl Debug for ChannelState {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("ChannelState")
    }
}

impl Hash for ChannelState {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

impl ChannelState {
    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<ChannelState>(ptr)
    }

    pub(crate) fn gc_refs(&self) -> Vec<Value> {
        self.queue
            .lock()
            .map(|queue| queue.iter().cloned().collect())
            .unwrap_or_default()
    }
}

pub struct MutexState {
    pub lock: Mutex<()>,
    pub locked: AtomicBool,
    pub cvar: Condvar,
    pub value: UnsafeCell<Value>,
}

unsafe impl Send for MutexState {}
unsafe impl Sync for MutexState {}

impl Debug for MutexState {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("MutexState")
    }
}

impl Hash for MutexState {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

impl MutexState {
    pub fn get_clone(&self) -> Value {
        unsafe { (*self.value.get()).clone() }
    }

    pub fn set_value(&self, value: Value) -> Value {
        unsafe { std::ptr::replace(self.value.get(), value) }
    }

    pub fn get_ptr(&self) -> *mut Value {
        self.value.get()
    }

    pub fn acquire(&self, key: usize) {
        loop {
            if self
                .locked
                .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
                .is_ok()
            {
                return;
            }

            match scheduler::block_on(key, None, &|| !self.locked.load(Ordering::Acquire)) {
                BlockResult::Woken | BlockResult::TimedOut => continue,
                BlockResult::Unavailable => {
                    let Ok(mut guard) = self.lock.lock() else {
                        return;
                    };

                    while self.locked.load(Ordering::Acquire) {
                        guard = match self.cvar.wait(guard) {
                            Ok(x) => x,
                            Err(_) => return,
                        };
                    }

                    self.locked.store(true, Ordering::Release);
                    return;
                }
            }
        }
    }

    pub fn release(&self, key: usize) {
        self.locked.store(false, Ordering::Release);
        self.cvar.notify_one();
        scheduler::wake_one(key);
    }

    pub fn try_acquire(&self) -> bool {
        self.locked
            .compare_exchange(false, true, Ordering::AcqRel, Ordering::Acquire)
            .is_ok()
    }

    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<MutexState>(ptr)
    }

    pub(crate) fn gc_refs(&self) -> Vec<Value> {
        vec![unsafe { (*self.value.get()).clone() }]
    }
}

pub struct WaitGroupState {
    pub count: AtomicIsize,
    pub mutex: Mutex<()>,
    pub cvar: Condvar,
    pub joined: Mutex<Vec<*mut GcHost>>,
    pub result: Mutex<Option<Value>>,
}

unsafe impl Send for WaitGroupState {}
unsafe impl Sync for WaitGroupState {}

impl Debug for WaitGroupState {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("WaitGroupState")
    }
}

impl Hash for WaitGroupState {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

impl WaitGroupState {
    pub fn new(count: isize) -> WaitGroupState {
        WaitGroupState {
            count: AtomicIsize::new(count),
            mutex: Mutex::new(()),
            cvar: Condvar::new(),
            joined: Mutex::new(Vec::new()),
            result: Mutex::new(None),
        }
    }

    pub(crate) fn gc_refs(&self) -> Vec<Value> {
        let mut refs: Vec<Value> = self
            .result
            .lock()
            .ok()
            .and_then(|guard| guard.clone())
            .into_iter()
            .collect();

        if let Ok(joined) = self.joined.lock() {
            refs.extend(joined.iter().map(|ptr| Value::Host(*ptr)));
        }

        refs
    }

    pub fn done(&self) {
        let remaining = self.count.fetch_sub(1, Ordering::AcqRel) - 1;

        if remaining <= 0 {
            self.cvar.notify_all();
            scheduler::wake_all(self as *const Self as usize);
        }
    }

    pub fn join(&self, other: *mut GcHost) {
        if other.is_null() {
            return;
        }

        if let Ok(mut joined) = self.joined.lock() {
            joined.push(other);
        }
    }

    pub fn wait(&self) -> bool {
        self.wait_inner(None)
    }

    pub fn wait_timeout(&self, timeout: Option<Duration>) -> bool {
        self.wait_inner(timeout.map(|d| std::time::Instant::now() + d))
    }

    pub fn wait_timeout_ms(&self, timeout: i64) -> bool {
        if timeout > 0 {
            self.wait_timeout(Some(Duration::from_millis(timeout.cast_unsigned())))
        } else {
            self.wait()
        }
    }

    fn remaining(deadline: Option<std::time::Instant>) -> Option<Duration> {
        deadline.map(|d| d.saturating_duration_since(std::time::Instant::now()))
    }

    fn wait_inner(&self, deadline: Option<std::time::Instant>) -> bool {
        let key = self as *const Self as usize;

        loop {
            if self.count.load(Ordering::Acquire) <= 0 {
                break;
            }

            let remaining = Self::remaining(deadline);
            if remaining.is_some_and(|r| r.is_zero()) {
                return false;
            }

            match scheduler::block_on(key, remaining, &|| self.count.load(Ordering::Acquire) <= 0) {
                BlockResult::Woken => continue,
                BlockResult::TimedOut => continue,
                BlockResult::Unavailable => {
                    if !self.wait_cvar(deadline) {
                        return false;
                    }
                    break;
                }
            }
        }

        if let Ok(joined) = self.joined.lock() {
            for host in joined.iter().copied() {
                if let Some(state) = WaitGroupState::from_ptr(host)
                    && !state.wait_inner(deadline)
                {
                    return false;
                }
            }
        }

        true
    }

    fn wait_cvar(&self, deadline: Option<std::time::Instant>) -> bool {
        let Ok(mut guard) = self.mutex.lock() else {
            return false;
        };

        loop {
            if self.count.load(Ordering::Acquire) <= 0 {
                return true;
            }

            match Self::remaining(deadline) {
                Some(remaining) if remaining.is_zero() => return false,
                Some(remaining) => match self.cvar.wait_timeout(guard, remaining) {
                    Ok((g, result)) => {
                        guard = g;
                        if result.timed_out() && self.count.load(Ordering::Acquire) > 0 {
                            return false;
                        }
                    }
                    Err(_) => return false,
                },
                None => match self.cvar.wait(guard) {
                    Ok(g) => guard = g,
                    Err(_) => return false,
                },
            }
        }
    }

    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<WaitGroupState>(ptr)
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_channel_new() -> *mut GcHost {
    GcHost::new(ChannelState {
        queue: Mutex::new(VecDeque::new()),
        closed: AtomicBool::new(false),
        cvar: Condvar::new(),
    })
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_channel_send(host: *mut GcHost, tag: ValueTag, payload: i64) -> bool {
    let Some(ch) = ChannelState::from_ptr(host) else {
        return false;
    };

    if ch.closed.load(Ordering::Acquire) {
        return false;
    }

    let Ok(mut queue) = ch.queue.lock() else {
        return false;
    };

    queue.push_back(Value::from_tag(tag, payload));
    ch.cvar.notify_one();

    drop(queue);
    scheduler::wake_one(host as usize);
    scheduler::wake_all(SELECT_WAIT_KEY);

    true
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_channel_get(host: *mut GcHost, timeout_ms: i64) -> *mut GcAggregate {
    let Some(ch) = ChannelState::from_ptr(host) else {
        return calibre_option_none();
    };

    let key = host as usize;

    let timeout = if timeout_ms > 0 {
        Some(Duration::from_millis(timeout_ms.cast_unsigned()))
    } else {
        None
    };

    loop {
        if let Ok(mut queue) = ch.queue.try_lock()
            && let Some(value) = queue.pop_front()
        {
            return value.some();
        }

        if ch.closed.load(Ordering::Acquire) {
            return calibre_option_none();
        }

        if timeout_ms <= 0 {
            return calibre_option_none();
        }

        let ready = || {
            ch.queue.lock().map(|q| !q.is_empty()).unwrap_or(false)
                || ch.closed.load(Ordering::Acquire)
        };

        match scheduler::block_on(key, timeout, &ready) {
            BlockResult::Woken => continue,
            BlockResult::TimedOut => return calibre_option_none(),
            BlockResult::Unavailable => {
                let Ok(mut guard) = ch.queue.lock() else {
                    return calibre_option_none();
                };

                loop {
                    if let Some(value) = guard.pop_front() {
                        return value.some();
                    }

                    if ch.closed.load(Ordering::Acquire) {
                        return calibre_option_none();
                    }

                    match ch.cvar.wait_timeout(
                        guard,
                        Duration::from_millis(timeout_ms.max(0).cast_unsigned()),
                    ) {
                        Ok((g, result)) => {
                            if result.timed_out() {
                                return calibre_option_none();
                            }

                            guard = g;
                        }
                        Err(_) => return calibre_option_none(),
                    }
                }
            }
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_select_wait(
    cases_tag: ValueTag,
    cases_payload: i64,
    has_default: i64,
) -> i64 {
    let cases = Value::from_tag(cases_tag, cases_payload);
    let Some(list) = cases.to_list() else {
        return -1;
    };

    let mut parsed: Vec<(i64, *mut GcHost, bool)> = Vec::new();
    {
        let data = &list.data;
        let mut iter = data.iter();

        while let (Some(kind), Some(chan), Some(enabled)) = (iter.next(), iter.next(), iter.next())
        {
            let Value::Host(ptr) = chan.clone().resolve_key() else {
                continue;
            };

            let kind = match kind {
                Value::Int(x) => *x,
                Value::UInt(x) => *x as i64,
                _ => 1,
            };

            let enabled = matches!(enabled, Value::Bool(true));

            parsed.push((kind, ptr, enabled));
        }
    }

    let case_ready = |kind: i64, ptr: *mut GcHost, enabled: bool| {
        if !enabled {
            return false;
        }

        ChannelState::from_ptr(ptr).is_some_and(|ch| {
            if kind == 0 {
                ch.queue.lock().is_ok_and(|q| !q.is_empty())
            } else {
                !ch.closed.load(Ordering::Acquire)
            }
        })
    };

    let ready_any = || {
        parsed
            .iter()
            .any(|(kind, ptr, enabled)| case_ready(*kind, *ptr, *enabled))
    };

    loop {
        for (index, (kind, ptr, enabled)) in parsed.iter().enumerate() {
            if case_ready(*kind, *ptr, *enabled) {
                return index as i64;
            }
        }

        if has_default != 0 || parsed.is_empty() {
            return -1;
        }

        match scheduler::block_on(SELECT_WAIT_KEY, Some(Duration::from_millis(50)), &ready_any) {
            BlockResult::Woken => continue,
            BlockResult::TimedOut => return -2,
            BlockResult::Unavailable => {
                std::thread::sleep(Duration::from_millis(1));
                return -2;
            }
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_channel_close(host: *mut GcHost) {
    if let Some(ch) = ChannelState::from_ptr(host) {
        ch.closed.store(true, Ordering::Release);
        ch.cvar.notify_all();

        scheduler::wake_all(host as usize);
        scheduler::wake_all(SELECT_WAIT_KEY);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_channel_closed(host: *mut GcHost) -> bool {
    let Some(ch) = ChannelState::from_ptr(host) else {
        return false;
    };

    if !ch.closed.load(Ordering::Acquire) {
        return false;
    }

    ch.queue.lock().is_ok_and(|x| x.is_empty())
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_new(tag: ValueTag, payload: i64) -> *mut GcHost {
    GcHost::new(MutexState {
        lock: Mutex::new(()),
        locked: AtomicBool::new(false),
        cvar: Condvar::new(),
        value: UnsafeCell::new(Value::from_tag(tag, payload)),
    })
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_lock(host: *mut GcHost) {
    if let Some(m) = MutexState::from_ptr(host) {
        m.acquire(host as usize);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_unlock(host: *mut GcHost) {
    if let Some(m) = MutexState::from_ptr(host) {
        m.release(host as usize);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_try_lock(host: *mut GcHost) -> bool {
    MutexState::from_ptr(host).is_some_and(|m| m.try_acquire())
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_locked(host: *mut GcHost) -> bool {
    MutexState::from_ptr(host).is_some_and(|m| m.locked.load(Ordering::Acquire))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_get(host: *mut GcHost) -> *mut Value {
    let Some(m) = MutexState::from_ptr(host) else {
        return std::ptr::null_mut();
    };

    let key = host as usize;
    m.acquire(key);

    let (tag, payload) = m.get_clone().to_tag_and_payload();
    let agg = calibre_dyn_box(tag, payload);

    m.release(key);

    if agg.is_null() {
        return std::ptr::null_mut();
    }

    calibre_aggregate_get_field(agg, 0)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_peek(host: *mut GcHost) -> *mut Value {
    let Some(m) = MutexState::from_ptr(host) else {
        return std::ptr::null_mut();
    };

    let (tag, payload) = m.get_clone().to_tag_and_payload();
    let agg = calibre_dyn_box(tag, payload);

    if agg.is_null() {
        return std::ptr::null_mut();
    }

    calibre_aggregate_get_field(agg, 0)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_mutex_store(host: *mut GcHost, tag: ValueTag, payload: i64) -> i64 {
    let Some(m) = MutexState::from_ptr(host) else {
        return 0;
    };

    let old = m.set_value(Value::from_tag(tag, payload));
    i64::from(old)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_waitgroup_new() -> *mut GcHost {
    GcHost::new(WaitGroupState::new(0)).alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_waitgroup_raw_add(host: *mut GcHost, n: i64) {
    if let Some(wg) = WaitGroupState::from_ptr(host) {
        wg.count.fetch_add(n as isize, Ordering::AcqRel);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_waitgroup_raw_done(host: *mut GcHost) {
    if let Some(wg) = WaitGroupState::from_ptr(host) {
        wg.done();
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_waitgroup_join(host: *mut GcHost, other: *mut GcHost) {
    if let Some(wg) = WaitGroupState::from_ptr(host) {
        wg.join(other);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_waitgroup_wait(host: *mut GcHost, timeout_ms: i64) -> i64 {
    WaitGroupState::from_ptr(host).is_some_and(|wg| wg.wait_timeout_ms(timeout_ms)) as i64
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_waitgroup_count(host: *mut GcHost) -> i64 {
    WaitGroupState::from_ptr(host)
        .map(|wg| wg.count.load(Ordering::Acquire) as i64)
        .unwrap_or(0)
}

pub fn waitgroup_new_host() -> *mut GcHost {
    GcHost::new(WaitGroupState::new(1)).alloc()
}

pub fn waitgroup_host_done(ptr: *mut GcHost) {
    if let Some(wg) = WaitGroupState::from_ptr(ptr) {
        wg.done();
    }
}

pub fn waitgroup_host_set_result(ptr: *mut GcHost, payload: i64) {
    if let Some(wg) = WaitGroupState::from_ptr(ptr) {
        let value = Value::from_tag(ValueTag::Dynamic, payload);

        if let Ok(mut guard) = wg.result.lock() {
            *guard = Some(value);
        }
    }
}

pub struct CondState {
    pub lock: MutexState,
    pub epoch: AtomicUsize,
    pub pending: AtomicUsize,
    pub subscribers: Mutex<Vec<*mut GcAggregate>>,
}

unsafe impl Send for CondState {}
unsafe impl Sync for CondState {}

impl Debug for CondState {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str("CondState")
    }
}

impl Hash for CondState {
    fn hash<H: Hasher>(&self, state: &mut H) {
        (self as *const Self as usize).hash(state);
    }
}

const COND_SLEEP_KEY: usize = 1;

impl CondState {
    pub fn from_ptr(ptr: *mut GcHost) -> Option<&'static Self> {
        GcHost::downcast_ref::<CondState>(ptr)
    }

    pub(crate) fn gc_refs(&self) -> Vec<Value> {
        let mut refs = self.lock.gc_refs();

        if let Ok(subscribers) = self.subscribers.lock() {
            refs.extend(subscribers.iter().map(|ptr| Value::Struct(*ptr)));
        }

        refs
    }

    fn sleep_key(ptr: *mut GcHost) -> usize {
        ptr as usize | COND_SLEEP_KEY
    }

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

    pub fn wait(&self, ptr: *mut GcHost) {
        let key = Self::sleep_key(ptr);
        let epoch = self.epoch.load(Ordering::Acquire);
        let baseline = self.pending.load(Ordering::Acquire);

        self.lock.release(ptr as usize);

        let awoken = loop {
            match scheduler::block_on(key, None, &|| {
                self.epoch.load(Ordering::Acquire) != epoch
                    || self.pending.load(Ordering::Acquire) > baseline
            }) {
                BlockResult::Woken => {
                    if self.epoch.load(Ordering::Acquire) != epoch || self.try_claim(baseline) {
                        break true;
                    }
                }
                BlockResult::TimedOut => continue,
                BlockResult::Unavailable => break self.wait_cvar_fallback(epoch, baseline),
            }
        };

        let _ = awoken;
        self.lock.acquire(ptr as usize);
    }

    fn wait_cvar_fallback(&self, epoch: usize, baseline: usize) -> bool {
        let Ok(mut guard) = self.lock.lock.lock() else {
            return false;
        };

        loop {
            if self.epoch.load(Ordering::Acquire) != epoch {
                return true;
            }
            if self.try_claim(baseline) {
                return true;
            }

            match self
                .lock
                .cvar
                .wait_timeout(guard, Duration::from_millis(50))
            {
                Ok((g, _)) => guard = g,
                Err(_) => return false,
            }
        }
    }

    pub fn signal(&self, ptr: *mut GcHost) {
        self.pending.fetch_add(1, Ordering::AcqRel);
        self.lock.cvar.notify_all();
        scheduler::wake_one(Self::sleep_key(ptr));
    }

    pub fn broadcast(&self, ptr: *mut GcHost) {
        self.epoch.fetch_add(1, Ordering::AcqRel);
        self.lock.cvar.notify_all();
        scheduler::wake_all(Self::sleep_key(ptr));

        let subscribers = self
            .subscribers
            .lock()
            .map(|s| s.clone())
            .unwrap_or_default();
        for sub in subscribers {
            let entry = calibre_fn_entry(sub);
            if entry != 0 {
                let f: extern "C" fn(i64, i64) -> i64 =
                    unsafe { std::mem::transmute(entry as *const ()) };
                let _ = f(sub as i64, scheduler::empty_args_aggregate() as i64);
            }
        }
    }

    pub fn subscribe(&self, closure: *mut GcAggregate) {
        if let Ok(mut subs) = self.subscribers.lock() {
            subs.push(closure);
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_new() -> *mut GcHost {
    GcHost::new(CondState {
        lock: MutexState {
            lock: Mutex::new(()),
            locked: AtomicBool::new(false),
            cvar: Condvar::new(),
            value: UnsafeCell::new(Value::Null),
        },
        epoch: AtomicUsize::new(0),
        pending: AtomicUsize::new(0),
        subscribers: Mutex::new(Vec::new()),
    })
    .alloc()
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_lock(host: *mut GcHost) {
    if let Some(c) = CondState::from_ptr(host) {
        c.lock.acquire(host as usize);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_unlock(host: *mut GcHost) {
    if let Some(c) = CondState::from_ptr(host) {
        c.lock.release(host as usize);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_try_lock(host: *mut GcHost) -> bool {
    CondState::from_ptr(host).is_some_and(|c| c.lock.try_acquire())
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_is_locked(host: *mut GcHost) -> bool {
    CondState::from_ptr(host).is_some_and(|c| c.lock.locked.load(Ordering::Acquire))
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_wait(host: *mut GcHost) {
    if let Some(c) = CondState::from_ptr(host) {
        c.wait(host);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_signal(host: *mut GcHost) {
    if let Some(c) = CondState::from_ptr(host) {
        c.signal(host);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_broadcast(host: *mut GcHost) {
    if let Some(c) = CondState::from_ptr(host) {
        c.broadcast(host);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_cond_subscribe(host: *mut GcHost, tag: ValueTag, payload: i64) {
    let Some(c) = CondState::from_ptr(host) else {
        return;
    };

    let value = Value::from_tag(tag, payload).resolve_key();
    let ptr = match value {
        Value::Struct(p) => p,
        Value::Ptr(p) | Value::Dynamic(p) => p as *mut GcAggregate,
        Value::Func(p) => p as usize as *mut GcAggregate,
        _ => return,
    };

    c.subscribe(ptr);
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_task_wait(host: *mut GcHost, timeout_ms: i64) -> i64 {
    let Some(wg) = WaitGroupState::from_ptr(host) else {
        return 0;
    };

    let finished = wg.wait_timeout_ms(timeout_ms);

    if !finished {
        return i64::from(Value::Option(calibre_option_none()));
    }

    let result = wg
        .result
        .lock()
        .ok()
        .and_then(|guard| guard.clone())
        .unwrap_or(Value::Null);

    i64::from(Value::Option(result.dyn_value().some()))
}
