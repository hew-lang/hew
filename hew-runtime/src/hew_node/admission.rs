//! Bounded publication admission. The reader never invokes a Hew predicate.
//! Workers use the runtime pool so shutdown drains their captured Hew values.
//! A separate watchdog can settle the lookup even inside a foreign call.

use super::observation::NodeObservation;
use crate::node_identity::NodeId;
use crate::util::MutexExt;
use std::cell::Cell;
use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
use std::sync::{mpsc, Arc, Mutex, OnceLock};
use std::time::{Duration, Instant};

const WORKERS: usize = 4;

thread_local! {
    static DEADLINE: Cell<Option<Instant>> = const { Cell::new(None) };
}

/// Generated synchronous loops already have a normal fault cleanup edge.
pub(crate) fn expired() -> bool {
    DEADLINE.get().is_some_and(|end| Instant::now() >= end)
}

type Complete = Box<dyn FnOnce(bool) + Send>;
type Predicate = Box<dyn FnOnce(&dyn Fn() -> bool) -> Option<bool> + Send>;

struct Decision {
    end: Instant,
    settled: AtomicBool,
    complete: Mutex<Option<Complete>>,
    observer: Arc<NodeObservation>,
    peer: NodeId,
    name: String,
}

impl Decision {
    fn is_pending(&self) -> bool {
        !self.settled.load(Ordering::Acquire) && Instant::now() < self.end
    }

    fn settle(&self, result: Option<bool>) {
        let Some(complete) = self.complete.lock_or_recover().take() else {
            return;
        };
        self.settled.store(true, Ordering::Release);
        let overrun = Instant::now() >= self.end;
        if result.is_none() || overrun {
            self.observer.filter_failed(
                self.name.clone(),
                self.peer,
                if overrun { "budget" } else { "trap" },
            );
        }
        complete(!overrun && result == Some(true));
    }
}

struct Work {
    decision: Decision,
    budget: Duration,
    watch: mpsc::SyncSender<Arc<Decision>>,
    run: Predicate,
    active: Arc<AtomicUsize>,
}

unsafe extern "C" fn evaluate(context: *mut std::ffi::c_void) {
    // SAFETY: successful pool submission transfers this box to one worker.
    let Work {
        mut decision,
        watch,
        budget,
        run,
        active,
    } = *unsafe { Box::from_raw(context.cast::<Work>()) };
    // The budget measures evaluation, excluding queue and thread startup.
    decision.end = Instant::now() + budget;
    let decision = Arc::new(decision);
    let result = if watch.try_send(Arc::clone(&decision)).is_ok() {
        DEADLINE.set(Some(decision.end));
        let result = if decision.is_pending() {
            let pending = || decision.is_pending();
            run(&pending)
        } else {
            Some(false)
        };
        DEADLINE.set(None);
        result
    } else {
        Some(false)
    };
    active.fetch_sub(1, Ordering::Release);
    decision.settle(result);
}

fn watch(receiver: &mpsc::Receiver<Arc<Decision>>) {
    let mut waiting = Vec::<Arc<Decision>>::new();
    loop {
        waiting.retain(|decision| decision.complete.lock_or_recover().is_some());
        let next = waiting
            .iter()
            .enumerate()
            .min_by_key(|(_, decision)| decision.end);
        let incoming = if let Some((index, decision)) = next {
            match receiver.recv_timeout(decision.end.saturating_duration_since(Instant::now())) {
                Ok(decision) => decision,
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    waiting.swap_remove(index).settle(None);
                    continue;
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => return,
            }
        } else if let Ok(decision) = receiver.recv() {
            decision
        } else {
            return;
        };
        waiting.push(incoming);
    }
}

pub(super) struct Pool {
    budget: Duration,
    active: Arc<AtomicUsize>,
    watch: OnceLock<mpsc::SyncSender<Arc<Decision>>>,
}

impl Default for Pool {
    fn default() -> Self {
        Self {
            budget: Duration::from_millis(u64::from(
                super::node_env_u32("HEW_NODE_FILTER_BUDGET_MS").unwrap_or(50),
            )),
            active: Arc::default(),
            watch: OnceLock::new(),
        }
    }
}

impl Pool {
    pub(super) fn submit(
        &self,
        observer: Arc<NodeObservation>,
        peer: NodeId,
        name: String,
        run: Predicate,
        complete: Complete,
    ) {
        // Bound outstanding work, including abandoned evaluations. A saturated
        // admission pool cannot reveal whether this requester would pass.
        let Some(pool) = crate::blocking_pool::shared_blocking_pool_opt() else {
            return complete(false);
        };
        if self
            .active
            .fetch_update(Ordering::AcqRel, Ordering::Acquire, |count| {
                (count < WORKERS).then_some(count + 1)
            })
            .is_err()
        {
            return complete(false);
        }
        let watch = self.watch.get_or_init(|| {
            let (tx, rx) = mpsc::sync_channel(WORKERS);
            // If spawning fails, the disconnected channel denies admission.
            let _ = std::thread::Builder::new()
                .name("hew-filter-watch".into())
                .spawn(move || watch(&rx));
            tx
        });
        let job = Box::into_raw(Box::new(Work {
            decision: Decision {
                end: Instant::now(),
                settled: AtomicBool::new(false),
                complete: Mutex::new(Some(complete)),
                observer,
                peer,
                name,
            },
            budget: self.budget,
            watch: watch.clone(),
            run,
            active: Arc::clone(&self.active),
        }));
        // SAFETY: the runtime pool owns and drains this job on success.
        if unsafe { crate::blocking_pool::submit_on_worker(pool, evaluate, job.cast()) }.is_err() {
            // SAFETY: a refused submission leaves ownership with this call.
            let work = unsafe { Box::from_raw(job) };
            self.active.fetch_sub(1, Ordering::Release);
            if let Some(complete) = work
                .decision
                .complete
                .into_inner()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
            {
                complete(false);
            }
        }
    }
}
