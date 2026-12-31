use crate::{
    VM, VMFrame,
    config::VMConfig,
    evaluate::calling::FunctionArgs,
    race::RaceActor,
    value::{
        RuntimeValue,
        spawn::{TaskInner, WaitGroupInner},
    },
};
use rustc_hash::FxHashSet;
use std::{
    collections::VecDeque,
    sync::{
        Arc,
        atomic::{AtomicBool, AtomicUsize, Ordering},
    },
};
use wasm_sync::{Condvar, Mutex};
use wasm_thread as thread;

#[derive(Clone, Debug)]
pub struct SchedulerHandle {
    inner: Arc<SchedulerInner>,
}

#[derive(Debug)]
struct SchedulerInner {
    max_per_thread: u64,
    quantum: usize,
    thread_stack_size: Option<u64>,
    workers: Mutex<Vec<Arc<Worker>>>,
    handles: Mutex<Vec<thread::JoinHandle<()>>>,
    shutdown: AtomicBool,
    vm_pool: Mutex<VecDeque<VM>>,
}

#[derive(Debug)]
struct Worker {
    queue: Mutex<VecDeque<Task>>,
    cvar: Condvar,
    quantum: usize,
    tasks: AtomicUsize,
}

#[derive(Debug)]
struct Task {
    vm: VM,
    func: RuntimeValue,
    wait_group: Option<Arc<WaitGroupInner>>,
    task_inner: Option<Arc<TaskInner>>,
    task_locals_initialized: bool,
}

impl SchedulerHandle {
    pub fn new(config: &VMConfig) -> Self {
        let max_per_thread = config.async_max_per_thread.unwrap_or(16);
        let quantum = config.async_quantum.unwrap_or(1024);

        let inner = Arc::new(SchedulerInner {
            max_per_thread,
            quantum,
            thread_stack_size: config.thread_stack_size,
            workers: Mutex::new(Vec::new()),
            handles: Mutex::new(Vec::new()),
            shutdown: AtomicBool::new(false),
            vm_pool: Mutex::new(VecDeque::new()),
        });

        let worker_count = thread::available_parallelism()
            .map(|n| n.get())
            .unwrap_or(2);

        if let Ok(mut workers) = inner.workers.lock()
            && let Ok(mut handles) = inner.handles.lock()
        {
            for _ in 0..worker_count {
                let worker = Arc::new(Worker {
                    queue: Mutex::new(VecDeque::new()),
                    cvar: Condvar::new(),
                    quantum,
                    tasks: AtomicUsize::new(0),
                });
                if let Some(handle) = Self::start_worker(worker.clone(), inner.clone()) {
                    workers.push(worker);
                    handles.push(handle);
                }
            }
        }

        SchedulerHandle { inner }
    }

    pub(crate) fn spawn(
        &self,
        base_vm: &VM,
        func: RuntimeValue,
        wait_group: Option<Arc<WaitGroupInner>>,
        task_inner: Option<Arc<TaskInner>>,
        race_actor: Option<RaceActor>,
    ) {
        if self.inner.shutdown.load(Ordering::Acquire) {
            return;
        }

        let worker = {
            let Ok(mut workers) = self.inner.workers.lock() else {
                return;
            };

            let mut selected = None;
            let mut best_load = usize::MAX;

            for candidate in workers.iter() {
                let load = candidate.tasks.load(Ordering::Acquire);
                if load < (self.inner.max_per_thread as usize) && load < best_load {
                    best_load = load;
                    selected = Some(candidate.clone());
                }
            }

            if selected.is_none() {
                let worker = Arc::new(Worker {
                    queue: Mutex::new(VecDeque::new()),
                    cvar: Condvar::new(),
                    quantum: self.inner.quantum,
                    tasks: AtomicUsize::new(0),
                });

                let Some(handle) = Self::start_worker(worker.clone(), self.inner.clone()) else {
                    return;
                };
                let Ok(mut handles) = self.inner.handles.lock() else {
                    return;
                };

                handles.push(handle);

                workers.push(worker.clone());
                selected = Some(worker);
            }

            if let Some(selected) = selected {
                selected
            } else {
                return;
            }
        };

        let task_id = base_vm.profiler.as_ref().map(|p| p.generate_task_id());

        let mut vm = if let Ok(mut pool) = self.inner.vm_pool.lock()
            && let Some(mut pooled_vm) = pool.pop_front()
        {
            pooled_vm.task_state = Default::default();
            pooled_vm.captured_output = Vec::default();
            pooled_vm.frames.clear();
            pooled_vm.frames.push(VMFrame::default());
            pooled_vm.frame_pool.clear();
            pooled_vm.next_frame_id = 1;
            pooled_vm.reg_top = 0;
            pooled_vm.reg_arena.clear();
            pooled_vm.race = base_vm.race.clone();
            pooled_vm.race_actor = race_actor.clone();
            pooled_vm.variables = Default::default();
            pooled_vm.setup_stdlib();
            pooled_vm
        } else {
            VM::new_shared_with_race(
                base_vm.registry.clone(),
                base_vm.mappings.clone(),
                base_vm.config.clone(),
                base_vm.race.clone(),
                race_actor.clone(),
            )
        };

        if let Some(task_id) = task_id {
            vm.set_current_task_id(task_id);
        }

        if !base_vm.ptr_heap.is_empty() {
            vm.ptr_heap = base_vm.ptr_heap.clone();
        }

        if !vm.registry.task_locals.is_empty() {
            let task_local_names: FxHashSet<_> = vm.registry.task_locals.iter().cloned().collect();

            for name in vm.registry.globals.keys().cloned().collect::<Box<[_]>>() {
                if task_local_names.contains(&name) {
                    continue;
                }

                if let Some(value) = base_vm.variables.get(&name) {
                    vm.variables.insert(name.clone(), value.clone());
                }
            }
        }

        worker.tasks.fetch_add(1, Ordering::AcqRel);

        if let Ok(mut queue) = worker.queue.lock() {
            queue.push_back(Task {
                vm,
                func,
                wait_group,
                task_inner,
                task_locals_initialized: false,
            });
        }

        worker.cvar.notify_one();
    }

    fn start_worker(
        worker: Arc<Worker>,
        scheduler: Arc<SchedulerInner>,
    ) -> Option<thread::JoinHandle<()>> {
        thread::Builder::new()
            .stack_size(
                scheduler
                    .thread_stack_size
                    .map(|x| x as usize)
                    .unwrap_or(1024 * 1024),
            )
            .spawn(move || {
                loop {
                    let mut task = {
                        let Ok(mut queue) = worker.queue.lock() else {
                            return;
                        };

                        loop {
                            if let Some(task) = queue.pop_front() {
                                break task;
                            }

                            if scheduler.shutdown.load(Ordering::Acquire) {
                                return;
                            }

                            queue = if let Ok(x) = worker.cvar.wait(queue) {
                                x
                            } else {
                                return;
                            };
                        }
                    };

                    if let Some(status) = run_task_slice(&mut task, worker.quantum, &scheduler) {
                        match status {
                            TaskStatus::Yielded => {
                                let Ok(mut queue) = worker.queue.lock() else {
                                    continue;
                                };

                                queue.push_back(task);
                            }
                            TaskStatus::Finished => {
                                worker.tasks.fetch_sub(1, Ordering::AcqRel);

                                if let Some(wg) = task.wait_group.take() {
                                    wg.done();
                                }

                                if let Ok(mut pool) = scheduler.vm_pool.lock() {
                                    pool.push_back(task.vm);
                                }
                            }
                        }
                    }
                }
            })
            .ok()
    }

    fn stop_workers(&self) {
        self.inner.shutdown.store(true, Ordering::Release);

        if let Ok(workers) = self.inner.workers.lock() {
            for worker in workers.iter() {
                worker.cvar.notify_all();
            }
        }

        if let Ok(mut handles) = self.inner.handles.lock() {
            for handle in handles.drain(..) {
                let _ = handle.join();
            }
        }
    }
}

impl Drop for SchedulerHandle {
    fn drop(&mut self) {
        if Arc::strong_count(&self.inner) == 1 {
            self.stop_workers();
        }
    }
}

impl Default for SchedulerHandle {
    fn default() -> Self {
        Self::new(&VMConfig::default())
    }
}

#[derive(Debug)]
enum TaskStatus {
    Yielded,
    Finished,
}

fn run_task_slice(
    task: &mut Task,
    quantum: usize,
    _scheduler: &Arc<SchedulerInner>,
) -> Option<TaskStatus> {
    task.vm.ensure_race_actor();
    let _race_scope = task.vm.race_scope();

    if !task.task_locals_initialized {
        match task.vm.initialize_task_locals() {
            Ok(()) => task.task_locals_initialized = true,
            Err(err) => {
                eprintln!("async task error: {err}");
                return Some(TaskStatus::Finished);
            }
        }
    }

    let status = match &task.func {
        RuntimeValue::Function { name, captures } => {
            let Ok(func) = task.vm.resolve_function_by_name(name) else {
                return Some(TaskStatus::Finished);
            };

            let mut state = task.vm.take_task_state();
            let resolved_captures = captures.clone();

            let status = task.vm.run_function_with_budget(
                func.as_ref(),
                FunctionArgs::Values(&Vec::new()),
                resolved_captures,
                if quantum == usize::MAX {
                    None
                } else {
                    Some(quantum)
                },
                &mut state,
                true,
            );

            task.vm.store_task_state(state);

            match status {
                Ok(Some(value)) => {
                    if let Some(task_inner) = &task.task_inner {
                        task_inner.set_result(value);
                    }

                    TaskStatus::Finished
                }
                Ok(None) => TaskStatus::Yielded,
                Err(err) => {
                    eprintln!("async task error: {err}");
                    TaskStatus::Finished
                }
            }
        }
        RuntimeValue::NativeFunction(func) => {
            let _ = func.run(&mut task.vm, Vec::new());
            TaskStatus::Finished
        }
        #[cfg(not(target_arch = "wasm32"))]
        RuntimeValue::ExternFunction(func) => {
            let _ = func.call(&mut task.vm, &[]);
            TaskStatus::Finished
        }
        _ => TaskStatus::Finished,
    };

    Some(status)
}
