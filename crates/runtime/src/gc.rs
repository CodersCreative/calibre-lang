use crate::registry::RuntimeTypeInfo;
use crate::values::convert::ptr_heap_get;
use crate::values::{GcObject, Value, ValueTag};
use rustc_hash::FxHashMap;
use std::cell::RefCell;
use std::collections::BTreeMap;
use std::sync::LazyLock;
use std::sync::atomic::{AtomicUsize, Ordering};
use wasm_sync::Mutex;

pub struct GcHeader {
    pub inner: GcObject,
    pub marked: bool,
    pub type_id: Option<u64>,
    pub type_tag: Option<ValueTag>,
}

impl GcHeader {
    pub(crate) fn get_from_ptr(header: *mut GcHeader) -> Option<&'static GcObject> {
        if header.is_null() {
            return None;
        }

        Some(unsafe { &(*header).inner })
    }

    pub(crate) fn type_name(payload: usize) -> Option<String> {
        if payload == 0 {
            return None;
        }

        let header = gc_header_at(payload)?;

        unsafe {
            if let Some(id) = (*header).type_id
                && let Some(name) = RuntimeTypeInfo::get_name(id)
            {
                return Some(name);
            }

            match &(*header).inner {
                GcObject::String(_) => Some("str".to_string()),
                GcObject::Host(_) => Some("host".to_string()),
                GcObject::Big(_) => Some("big".to_string()),
                _ => None,
            }
        }
    }
}

#[derive(Clone, Copy)]
pub struct SendPtr(pub *mut GcHeader);
unsafe impl Send for SendPtr {}
unsafe impl Sync for SendPtr {}

#[repr(C)]
#[derive(Clone, Copy)]
pub struct GcStats {
    pub total_allocations: usize,
    pub total_collections: usize,
    pub heap_size: usize,
}

pub static GC_STATS: Mutex<GcStats> = Mutex::new(GcStats {
    total_allocations: 0,
    total_collections: 0,
    heap_size: 0,
});

pub static GC_HEAP: LazyLock<Mutex<Vec<SendPtr>>> = LazyLock::new(|| Mutex::new(Vec::new()));
pub static GC_ROOTS: LazyLock<Mutex<FxHashMap<usize, usize>>> =
    LazyLock::new(|| Mutex::new(FxHashMap::default()));
static GC_ADDR_INDEX: LazyLock<Mutex<BTreeMap<usize, SendPtr>>> =
    LazyLock::new(|| Mutex::new(BTreeMap::new()));

static GC_THRESHOLD: AtomicUsize = AtomicUsize::new(8192);
const GC_THRESHOLD_MIN: usize = 4096;

thread_local! {
    static FRAME_ROOT_LOG: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
    static FRAME_PERM_LOG: RefCell<Vec<usize>> = const { RefCell::new(Vec::new()) };
}

pub(crate) fn gc_index_insert(header: *mut GcHeader) {
    if let Ok(mut index) = GC_ADDR_INDEX.lock() {
        index.insert(header as usize, SendPtr(header));
    }
}

fn gc_index_rebuild(heap: &[SendPtr]) {
    if let Ok(mut index) = GC_ADDR_INDEX.lock() {
        *index = heap
            .iter()
            .map(|header| (header.0 as usize, *header))
            .collect();
    }
}

pub(crate) fn gc_header_at(addr: usize) -> Option<*mut GcHeader> {
    let index = GC_ADDR_INDEX.lock().ok()?;
    let (_, header) = index.range(..=addr).next_back()?;

    let base = header.0 as usize;
    let size = std::mem::size_of::<GcHeader>();

    (addr >= base && addr < base + size).then_some(header.0)
}

pub(crate) fn gc_maybe_collect() {
    if std::env::var_os("CALIBRE_GC_DISABLE").is_some() {
        return;
    }

    let over = GC_HEAP
        .lock()
        .map(|heap| heap.len() >= GC_THRESHOLD.load(Ordering::Relaxed))
        .unwrap_or(false);

    if over {
        calibre_gc_collect();
    }
}

fn push_value_refs(value: &Value, worklist: &mut Vec<usize>) {
    match value {
        Value::Struct(p)
        | Value::Tuple(p)
        | Value::Enum(p)
        | Value::Result(p)
        | Value::Option(p)
        | Value::Range(p) => {
            if !p.is_null() {
                worklist.push(*p as usize);
            }
        }
        Value::List(p) => {
            if !p.is_null() {
                worklist.push(*p as usize);
            }
        }
        Value::String(p) => {
            if !p.is_null() {
                worklist.push(*p as usize);
            }
        }
        Value::Big(p) => {
            if !p.is_null() {
                worklist.push(*p as usize);
            }
        }
        Value::Host(p) => {
            if !p.is_null() {
                worklist.push(*p as usize);
            }
        }
        Value::Reader(p) => {
            if !p.is_null() {
                worklist.push(*p as usize);
            }
        }
        Value::Dynamic(addr) => {
            if *addr != 0 {
                worklist.push(*addr);
            }
        }
        Value::Func(ptr) => {
            if *ptr != 0 {
                worklist.push(*ptr as usize);
            }
        }
        Value::Ptr(id) => {
            if let Some((tag, payload)) = ptr_heap_get(*id) {
                push_value_refs(&Value::from_tag(tag, payload), worklist);
            }
        }
        _ => {}
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_collect() {
    let roots = match GC_ROOTS.lock() {
        Ok(r) => r.clone(),
        Err(_) => return,
    };

    let mut heap = match GC_HEAP.lock() {
        Ok(h) => h,
        Err(_) => return,
    };

    for ptr in heap.iter() {
        unsafe {
            if !ptr.0.is_null() {
                (*ptr.0).marked = false;
            }
        }
    }

    let mut worklist: Vec<usize> = roots.keys().copied().collect();

    while let Some(addr) = worklist.pop() {
        let Some(header) = gc_header_at(addr) else {
            continue;
        };

        unsafe {
            if (*header).marked {
                continue;
            }

            (*header).marked = true;

            match &(*header).inner {
                GcObject::List(list) => {
                    for slot in &list.data {
                        push_value_refs(slot, &mut worklist);
                    }
                }
                GcObject::Aggregate(agg) => {
                    for slot in &agg.data {
                        push_value_refs(slot, &mut worklist);
                    }
                }
                GcObject::Cell(value) => push_value_refs(value, &mut worklist),
                GcObject::Host(host) => {
                    for value in host.gc_refs() {
                        push_value_refs(&value, &mut worklist);
                    }
                }
                GcObject::Reader(_) | GcObject::String(_) | GcObject::Big(_) => {}
            }
        }
    }

    let mut heap_remaining = Vec::with_capacity(heap.len());
    let mut freed = 0;

    for header_ptr in heap.drain(..) {
        unsafe {
            if !header_ptr.0.is_null() {
                if (*header_ptr.0).marked {
                    heap_remaining.push(header_ptr);
                } else {
                    let _value = Box::from_raw(header_ptr.0);
                    freed += 1;
                }
            }
        }
    }

    let survivors = heap_remaining.len();
    *heap = heap_remaining;
    gc_index_rebuild(heap.as_slice());
    drop(heap);

    GC_THRESHOLD.store(
        (survivors.saturating_mul(2)).max(GC_THRESHOLD_MIN),
        Ordering::Relaxed,
    );

    if let Ok(mut stats) = GC_STATS.lock() {
        stats.total_collections += 1;

        if stats.heap_size >= freed {
            stats.heap_size -= freed;
        } else {
            stats.heap_size = 0;
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_stats() -> GcStats {
    if let Ok(stats) = GC_STATS.lock() {
        *stats
    } else {
        GcStats {
            total_allocations: 0,
            total_collections: 0,
            heap_size: 0,
        }
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_add_root(ptr: usize) {
    if ptr != 0
        && let Ok(mut roots) = GC_ROOTS.lock()
    {
        let count = roots.entry(ptr).or_insert(0);
        *count = count.saturating_add(1);
    }
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_remove_root(ptr: usize) {
    if ptr != 0
        && let Ok(mut roots) = GC_ROOTS.lock()
        && let Some(count) = roots.get_mut(&ptr)
    {
        *count = count.saturating_sub(1);
        if *count == 0 {
            roots.remove(&ptr);
        }
    }
}

const ROOT_MARK_TEMP_MASK: i64 = 0xffff_ffff;

fn frame_root(ptr: usize, permanent: bool) {
    if ptr == 0 {
        return;
    }

    calibre_gc_add_root(ptr);

    if permanent {
        FRAME_PERM_LOG.with(|log| log.borrow_mut().push(ptr));
    } else {
        FRAME_ROOT_LOG.with(|log| log.borrow_mut().push(ptr));
    }

    gc_maybe_collect();
}

fn pack_root_mark(temp: usize, perm: usize) -> i64 {
    (((perm as i64) & ROOT_MARK_TEMP_MASK) << 32) | ((temp as i64) & ROOT_MARK_TEMP_MASK)
}

fn unpack_root_mark(mark: i64) -> (usize, usize) {
    let mark = mark.max(0);
    (
        (mark & ROOT_MARK_TEMP_MASK) as usize,
        ((mark >> 32) & ROOT_MARK_TEMP_MASK) as usize,
    )
}

fn drain_frame_roots(log: &RefCell<Vec<usize>>, mark: usize) {
    let mut log = log.borrow_mut();

    if mark < log.len() {
        for ptr in log.drain(mark..) {
            calibre_gc_remove_root(ptr);
        }
    }
}

fn restore_temp_roots(mark: usize) {
    FRAME_ROOT_LOG.with(|log| drain_frame_roots(log, mark));
}

fn restore_perm_roots(mark: usize) {
    FRAME_PERM_LOG.with(|log| drain_frame_roots(log, mark));
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_frame_root(ptr: usize) {
    frame_root(ptr, false);
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_frame_root_perm(ptr: usize) {
    frame_root(ptr, true);
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_root_mark() -> i64 {
    let temp = FRAME_ROOT_LOG.with(|log| log.borrow().len());
    let perm = FRAME_PERM_LOG.with(|log| log.borrow().len());

    pack_root_mark(temp, perm)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_root_restore(mark: i64) {
    let (temp_mark, perm_mark) = unpack_root_mark(mark);
    restore_temp_roots(temp_mark);
    restore_perm_roots(perm_mark);
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_temp_mark() -> i64 {
    FRAME_ROOT_LOG.with(|log| log.borrow().len() as i64)
}

#[unsafe(no_mangle)]
pub extern "C" fn calibre_gc_temp_restore(mark: i64) {
    restore_temp_roots(mark.max(0) as usize);
}
