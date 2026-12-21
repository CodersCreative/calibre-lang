use crate::VM;
use rustc_hash::FxHashMap;
use std::{
    fmt::Debug,
    sync::{
        Arc, Mutex as StdMutex,
        atomic::AtomicBool,
        mpsc::{Receiver, Sender, channel},
    },
};
use ustr::Ustr;
use wasm_sync::Mutex;

mod expression;
mod inspect;
mod protocol;
mod session;
mod source;

pub use protocol::*;
pub use source::SourceText;

pub type BreakpointMap = Mutex<FxHashMap<Ustr, Vec<Breakpoint>>>;
pub type SourceMap = Mutex<FxHashMap<Ustr, Arc<SourceText>>>;

pub struct DebugSession {
    pub pause: Arc<AtomicBool>,
    pub stop_on_exceptions: Arc<AtomicBool>,
    pub breakpoints: Arc<BreakpointMap>,
    pub sources: Arc<SourceMap>,
    outbound: Sender<DebugOutbound>,
    inbound: StdMutex<Receiver<DebugInbound>>,
    state: StdMutex<session::StepState>,
}

impl Debug for DebugSession {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DebugSession")
    }
}

pub struct DebugSessionHandle {
    pub pause: Arc<AtomicBool>,
    pub stop_on_exceptions: Arc<AtomicBool>,
    pub breakpoints: Arc<BreakpointMap>,
    pub sources: Arc<SourceMap>,
    pub inbound: Sender<DebugInbound>,
    pub outbound: Receiver<DebugOutbound>,
}

impl DebugSession {
    pub fn new() -> (Arc<Self>, DebugSessionHandle) {
        let (outbound_tx, outbound_rx) = channel();
        let (inbound_tx, inbound_rx) = channel();

        let session = Arc::new(Self {
            pause: Arc::new(AtomicBool::new(false)),
            stop_on_exceptions: Arc::new(AtomicBool::new(false)),
            breakpoints: Arc::new(Mutex::new(FxHashMap::default())),
            sources: Arc::new(Mutex::new(FxHashMap::default())),
            outbound: outbound_tx,
            inbound: StdMutex::new(inbound_rx),
            state: StdMutex::new(session::StepState::default()),
        });

        let handle = DebugSessionHandle {
            pause: session.pause.clone(),
            stop_on_exceptions: session.stop_on_exceptions.clone(),
            breakpoints: session.breakpoints.clone(),
            sources: session.sources.clone(),
            inbound: inbound_tx,
            outbound: outbound_rx,
        };

        (session, handle)
    }

    fn send(&self, msg: DebugOutbound) {
        let _ = self.outbound.send(msg);
    }

    fn send_event(&self, event: DebugEvent) {
        self.send(DebugOutbound::Event(event));
    }

    fn line_of(&self, file: Option<Ustr>, offset: usize) -> Option<usize> {
        let file = file?;
        let sources = self.sources.lock().ok()?;
        sources.get(&file)?.line_of(offset)
    }

    fn location(&self, vm: &VM, file: Option<Ustr>, offset: usize) -> DebugLocation {
        DebugLocation {
            function: vm
                .frames
                .last()
                .and_then(|f| f.func_name.as_ref())
                .map(|n| n.to_string()),
            file,
            line: self.line_of(file, offset),
            offset,
        }
    }
}
