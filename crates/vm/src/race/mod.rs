#![allow(dead_code)]

mod clock;
mod report;
mod state;

use calibre_parser::Span;
use state::RaceState;
pub(crate) use state::{RaceAccessKind, RaceActor, RaceObjectKey, RaceObjectKind};
use std::{
    cell::RefCell,
    fmt::Debug,
    path::PathBuf,
    sync::{Arc, Mutex},
};

pub(crate) struct RaceContext {
    state: Mutex<RaceState>,
}

impl Debug for RaceContext {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("RaceContext").finish_non_exhaustive()
    }
}

impl RaceContext {
    pub(crate) fn new() -> Arc<Self> {
        Arc::new(Self {
            state: Mutex::new(RaceState::default()),
        })
    }

    pub(crate) fn new_actor(&self, label: impl Into<String>) -> RaceActor {
        self.lock_state().new_actor(label)
    }

    pub(crate) fn set_source(&self, path: PathBuf, contents: &str) {
        self.lock_state().set_source(path, contents);
    }

    pub(crate) fn fork(&self, parent: &RaceActor, child: &RaceActor) {
        self.lock_state().fork(parent, child);
    }

    pub(crate) fn join(&self, from: &RaceActor, to: &RaceActor) {
        self.lock_state().join(from, to);
    }

    pub(crate) fn access(&self, key: RaceObjectKey, kind: RaceAccessKind, actor: &RaceActor) {
        let (reports, halt) = {
            let mut state = self.lock_state();
            let location = current_location()
                .and_then(|location| state.resolve_location(location.file, location.span));

            (
                state.access(key, kind, actor, location),
                state.halt_on_error,
            )
        };

        for report in &reports {
            eprintln!("{report}\n");
        }

        if halt && !reports.is_empty() {
            std::process::exit(66);
        }
    }

    pub(crate) fn lock(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().lock(key, actor);
    }

    pub(crate) fn unlock(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().unlock(key, actor);
    }

    pub(crate) fn channel_send(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().channel_send(key, actor);
    }

    pub(crate) fn channel_recv(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().channel_recv(key, actor);
    }

    pub(crate) fn channel_close(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().channel_close(key, actor);
    }

    pub(crate) fn publish(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().publish(key, actor);
    }

    pub(crate) fn wait_all(&self, key: RaceObjectKey, actor: &RaceActor) {
        self.lock_state().wait_all(key, actor);
    }

    #[cfg(test)]
    pub(crate) fn take_reports(&self) -> Vec<report::RaceReport> {
        self.lock_state().take_reports()
    }

    #[cfg(test)]
    pub(crate) fn set_halt_on_error(&self, halt: bool) {
        self.lock_state().halt_on_error = halt;
    }

    fn lock_state(&self) -> std::sync::MutexGuard<'_, RaceState> {
        self.state.lock().unwrap_or_else(|e| e.into_inner())
    }
}

#[derive(Clone)]
struct ActiveRace {
    context: Arc<RaceContext>,
    actor: RaceActor,
}

thread_local! {
    static ACTIVE_RACE: RefCell<Option<ActiveRace>> = const { RefCell::new(None) };
    static ACTIVE_LOCATION: RefCell<Option<RaceLocationRef>> = const { RefCell::new(None) };
}

#[derive(Clone)]
pub(crate) struct RaceLocationRef {
    pub(crate) file: Option<PathBuf>,
    pub(crate) span: Span,
}

pub(crate) struct RaceLocationScope {
    previous: Option<RaceLocationRef>,
}

impl RaceLocationScope {
    pub(crate) fn new(location: Option<RaceLocationRef>) -> Self {
        let previous = ACTIVE_LOCATION.with(|cell| cell.replace(location));
        RaceLocationScope { previous }
    }
}

impl Drop for RaceLocationScope {
    fn drop(&mut self) {
        let previous = self.previous.take();
        ACTIVE_LOCATION.with(|cell| *cell.borrow_mut() = previous);
    }
}

pub(crate) fn current_location() -> Option<RaceLocationRef> {
    ACTIVE_LOCATION.with(|cell| cell.borrow().clone())
}

pub(crate) struct RaceScopeGuard {
    previous: Option<ActiveRace>,
}

impl Drop for RaceScopeGuard {
    fn drop(&mut self) {
        let previous = self.previous.take();
        ACTIVE_RACE.with(|cell| *cell.borrow_mut() = previous);
    }
}

impl RaceScopeGuard {
    pub(crate) fn new(context: &Arc<RaceContext>, actor: &RaceActor) -> Self {
        let active = ActiveRace {
            context: Arc::clone(context),
            actor: actor.clone(),
        };

        let previous = ACTIVE_RACE.with(|cell| cell.replace(Some(active)));
        RaceScopeGuard { previous }
    }
}

pub(crate) fn current() -> Option<(Arc<RaceContext>, RaceActor)> {
    ACTIVE_RACE.with(|cell| {
        cell.borrow()
            .as_ref()
            .map(|active| (Arc::clone(&active.context), active.actor.clone()))
    })
}
