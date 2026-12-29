use crate::{
    debug::SourceText,
    race::{self, clock::VectorClock, report::RaceReport},
};
use calibre_parser::Span;
use rustc_hash::{FxHashMap, FxHashSet};
use std::{
    collections::VecDeque,
    fmt::{self, Display},
    path::PathBuf,
};

const MAX_OBJECTS: usize = 8192;
const MAX_REPORTS: usize = 64;
const MAX_SYNC_EVENTS: usize = 1024;

#[derive(Clone, Debug, PartialEq, Eq, Hash)]
pub(crate) struct RaceActor {
    pub(crate) id: u64,
    pub(crate) label: String,
}

impl fmt::Display for RaceActor {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.label)
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum RaceObjectKind {
    ValueSlot,
    List,
    Map,
    Mutex,
    MutexPayload,
    Channel,
    WaitGroup,
    Cond,
    Task,
    Context,
    Host,
    HashMap,
    HashSet,
    HostObject,
    Reader,
    Memo,
    Scheduler,
    Other,
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) struct RaceObjectKey {
    pub(crate) kind: RaceObjectKind,
    pub(crate) address: usize,
}

impl RaceObjectKey {
    pub(crate) fn new(kind: RaceObjectKind, address: usize) -> Self {
        Self { kind, address }
    }

    pub(crate) fn from_ptr<T: ?Sized>(kind: RaceObjectKind, ptr: *const T) -> Self {
        Self::new(kind, ptr as *const () as usize)
    }

    pub(crate) fn access(self, access: RaceAccessKind) {
        if let Some((context, actor)) = race::current() {
            context.access(self, access, &actor);
        }
    }

    pub(crate) fn lock(self) {
        if let Some((context, actor)) = race::current() {
            context.lock(self, &actor);
        }
    }

    pub(crate) fn unlock(self) {
        if let Some((context, actor)) = race::current() {
            context.unlock(self, &actor);
        }
    }

    pub(crate) fn publish(self) {
        if let Some((context, actor)) = race::current() {
            context.publish(self, &actor);
        }
    }

    pub(crate) fn wait_all(self) {
        if let Some((context, actor)) = race::current() {
            context.wait_all(self, &actor);
        }
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub(crate) enum RaceAccessKind {
    Read,
    Write,
}

impl fmt::Display for RaceAccessKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Read => write!(f, "read"),
            Self::Write => write!(f, "write"),
        }
    }
}

#[derive(Clone, Debug)]
pub(crate) struct RaceLocation {
    pub(crate) file: Option<PathBuf>,
    pub(crate) span: Span,
    pub(crate) line: u32,
    pub(crate) column: u32,
}

impl Display for RaceLocation {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let file = self
            .file
            .as_ref()
            .map(|path| path.display().to_string())
            .unwrap_or_else(|| "<unknown>".to_string());

        if self.line > 0 {
            write!(f, "{file}:{}:{}", self.line, self.column)
        } else {
            write!(f, "{file}:{}", self.span)
        }
    }
}

#[derive(Clone)]
struct Access {
    actor: u64,
    kind: RaceAccessKind,
    clock: VectorClock,
    location: Option<RaceLocation>,
}

#[derive(Default)]
struct ObjectState {
    reads: FxHashMap<u64, Access>,
    writes: FxHashMap<u64, Access>,
}

#[derive(Default)]
struct LockState {
    release: VectorClock,
    owner: Option<u64>,
}

#[derive(Default)]
struct SyncState {
    queue: VecDeque<VectorClock>,
    close: Option<VectorClock>,
    events: Vec<VectorClock>,
}

pub(crate) struct RaceState {
    next_actor: u64,
    actors: FxHashMap<u64, RaceActor>,
    clocks: FxHashMap<u64, VectorClock>,
    objects: FxHashMap<RaceObjectKey, ObjectState>,
    locks: FxHashMap<RaceObjectKey, LockState>,
    syncs: FxHashMap<RaceObjectKey, SyncState>,
    reports: Vec<RaceReport>,
    report_keys: FxHashSet<(RaceObjectKey, u64, u64, RaceAccessKind, RaceAccessKind)>,
    sources: FxHashMap<PathBuf, SourceText>,
    pub(crate) halt_on_error: bool,
}

impl Default for RaceState {
    fn default() -> Self {
        Self {
            next_actor: 1,
            actors: FxHashMap::default(),
            clocks: FxHashMap::default(),
            objects: FxHashMap::default(),
            locks: FxHashMap::default(),
            syncs: FxHashMap::default(),
            reports: Vec::new(),
            report_keys: FxHashSet::default(),
            sources: FxHashMap::default(),
            halt_on_error: false,
        }
    }
}

impl RaceState {
    pub(crate) fn new_actor(&mut self, label: impl Into<String>) -> RaceActor {
        let id = self.next_actor;
        self.next_actor = self.next_actor.saturating_add(1);

        let actor = RaceActor {
            id,
            label: label.into(),
        };

        self.actors.insert(id, actor.clone());
        self.clocks.insert(id, VectorClock::default());
        actor
    }

    pub(crate) fn actor(&self, id: u64) -> Option<RaceActor> {
        self.actors.get(&id).cloned()
    }

    pub(crate) fn tick(&mut self, actor: u64) {
        self.clocks.entry(actor).or_default().increment(actor);
    }

    pub(crate) fn clock(&self, actor: u64) -> VectorClock {
        self.clocks.get(&actor).cloned().unwrap_or_default()
    }

    pub(crate) fn fork(&mut self, parent: &RaceActor, child: &RaceActor) {
        let clock = self.clock(parent.id);
        self.clocks.insert(child.id, clock);
    }

    pub(crate) fn join(&mut self, from: &RaceActor, to: &RaceActor) {
        let clock = self.clock(from.id);
        self.clocks.entry(to.id).or_default().merge(&clock);
        self.tick(to.id);
    }

    pub(crate) fn set_source(&mut self, path: PathBuf, contents: &str) {
        self.sources.insert(path, SourceText::new(contents));
    }

    pub(crate) fn resolve_location(
        &self,
        file: Option<PathBuf>,
        span: Span,
    ) -> Option<RaceLocation> {
        if span.is_none() {
            return None;
        }

        let path = file.unwrap_or_else(|| PathBuf::from("<unknown>"));
        
        let (line, column) = self
            .sources
            .get(&path)
            .map(|source| {
                let line = source.line_of(span.from).unwrap_or(0) as u32;
                let column = source
                    .offset_of_line(line as usize)
                    .map(|start| span.from.saturating_sub(start) as u32 + 1)
                    .unwrap_or(0);

                (line, column)
            })
            .unwrap_or((0, 0));

        Some(RaceLocation {
            file: Some(path),
            span,
            line,
            column,
        })
    }

    pub(crate) fn access(
        &mut self,
        key: RaceObjectKey,
        kind: RaceAccessKind,
        actor: &RaceActor,
        location: Option<RaceLocation>,
    ) -> Vec<RaceReport> {
        self.tick(actor.id);

        if !self.objects.contains_key(&key) && self.objects.len() >= MAX_OBJECTS {
            return Vec::new();
        }

        let current_clock = self.clock(actor.id);
        let mut candidates = Vec::new();

        {
            let object = self.objects.entry(key).or_default();

            let previous: &mut dyn Iterator<Item = &Access> = match kind {
                RaceAccessKind::Write => &mut object.reads.values().chain(object.writes.values()),
                RaceAccessKind::Read => &mut object.writes.values(),
            };

            for access in previous {
                if access.actor != actor.id && current_clock.concurrent_with(&access.clock) {
                    candidates.push(access.clone());
                }
            }
        }

        let mut reports = Vec::new();
        for previous in candidates {
            let report = RaceReport {
                object: key,
                current_actor: actor.clone(),
                current_kind: kind,
                current_clock: current_clock.clone(),
                previous_actor: self.actor(previous.actor).unwrap_or_else(|| RaceActor {
                    id: previous.actor,
                    label: format!("actor-{}", previous.actor),
                }),
                previous_kind: previous.kind,
                previous_clock: previous.clock,
                current_location: location.clone(),
                previous_location: previous.location.clone(),
            };

            let report_key = (key, actor.id, previous.actor, kind, previous.kind);

            if self.report_keys.insert(report_key) && self.reports.len() < MAX_REPORTS {
                self.reports.push(report.clone());
                reports.push(report);
            }
        }

        let access = Access {
            actor: actor.id,
            kind,
            clock: current_clock,
            location,
        };

        let object = self.objects.entry(key).or_default();
        match kind {
            RaceAccessKind::Read => {
                object.reads.insert(actor.id, access);
            }
            RaceAccessKind::Write => {
                object.writes.insert(actor.id, access);
            }
        }

        reports
    }

    pub(crate) fn lock(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        self.tick(actor.id);

        let release = self
            .locks
            .get(&key)
            .map(|lock| lock.release.clone())
            .unwrap_or_default();

        self.clocks.entry(actor.id).or_default().merge(&release);

        self.locks.insert(
            key,
            LockState {
                release,
                owner: Some(actor.id),
            },
        );
    }

    pub(crate) fn unlock(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        self.tick(actor.id);
        let release = self.clock(actor.id);

        self.locks.insert(
            key,
            LockState {
                release,
                owner: None,
            },
        );
    }

    pub(crate) fn channel_send(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        self.tick(actor.id);
        let clock = self.clock(actor.id);
        let sync = self.syncs.entry(key).or_default();

        if sync.queue.len() >= MAX_SYNC_EVENTS {
            sync.queue.pop_front();
        }

        sync.queue.push_back(clock);
    }

    pub(crate) fn channel_recv(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        let message = {
            let sync = self.syncs.entry(key).or_default();
            sync.queue.pop_front().or_else(|| sync.close.clone())
        };

        if let Some(clock) = message {
            self.clocks.entry(actor.id).or_default().merge(&clock);
        }

        self.tick(actor.id);
    }

    pub(crate) fn channel_close(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        self.tick(actor.id);
        self.syncs.entry(key).or_default().close = Some(self.clock(actor.id));
    }

    pub(crate) fn publish(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        self.tick(actor.id);
        let clock = self.clock(actor.id);
        let sync = self.syncs.entry(key).or_default();

        if sync.events.len() >= MAX_SYNC_EVENTS {
            sync.events.remove(0);
        }

        sync.events.push(clock);
    }

    pub(crate) fn wait_all(&mut self, key: RaceObjectKey, actor: &RaceActor) {
        let events = self
            .syncs
            .get(&key)
            .map(|sync| sync.events.clone())
            .unwrap_or_default();

        for clock in events {
            self.clocks.entry(actor.id).or_default().merge(&clock);
        }

        self.tick(actor.id);
    }

    pub(crate) fn take_reports(&mut self) -> Vec<RaceReport> {
        std::mem::take(&mut self.reports)
    }
}
