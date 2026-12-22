//! Bounded publication admission. The reader never invokes a Hew predicate.
//! Workers use the runtime pool so shutdown drains their captured Hew values.
//! A separate watchdog can settle the lookup even inside a foreign call.

use super::observation::NodeObservation;
use crate::node_identity::NodeId;
use crate::util::MutexExt;
use std::cell::Cell;
use std::sync::atomic::{AtomicUsize, Ordering};
use std::sync::{mpsc, Arc, Mutex, OnceLock};
use std::time::{Duration, Instant};

const WORKERS: u32 = 4;

thread_local! {
    static DEADLINE: Cell<Option<Instant>> = const { Cell::new(None) };
}

/// Generated synchronous loops already have a normal fault cleanup edge.
pub(crate) fn expired() -> bool {
    DEADLINE.get().is_some_and(|end| Instant::now() >= end)
}

type Complete = Box<dyn FnOnce(bool) + Send>;
/// The predicate receives `begin`, which it calls immediately before invoking
/// the filter. `begin` starts the budget and reports whether the lookup is
/// still pending.
type Predicate = Box<dyn FnOnce(&dyn Fn() -> bool) -> Option<bool> + Send>;

/// Evaluations of one filter serialize on its lock, so a waiter can queue
/// behind every other worker's evaluation. Each of those is bounded by the
/// budget; a waiter behind an abandoned evaluation is denied after this many.
const WAIT_BUDGETS: u32 = WORKERS;

struct Pending {
    complete: Complete,
    end: Instant,
}

/// One admission. The worker and the watchdog race to take `pending`; the
/// first decides the verdict.
struct Decision {
    pending: Mutex<Option<Pending>>,
    budget: Duration,
    observer: Arc<NodeObservation>,
    peer: NodeId,
    name: String,
}

impl Decision {
    fn end(&self) -> Option<Instant> {
        self.pending
            .lock_or_recover()
            .as_ref()
            .map(|pending| pending.end)
    }

    /// Start the budget at the filter call. Waiting for the filter lock and
    /// any scheduling delay before this point are not charged to the filter.
    fn begin(&self) -> bool {
        let mut slot = self.pending.lock_or_recover();
        let Some(pending) = slot.as_mut() else {
            return false;
        };
        let now = Instant::now();
        if now >= pending.end {
            return false;
        }
        pending.end = now + self.budget;
        DEADLINE.set(Some(pending.end));
        true
    }

    /// The watchdog reached this decision's deadline. Returns whether the
    /// decision is settled; a deadline moved by `begin` keeps it waiting.
    fn expire(&self) -> bool {
        let mut slot = self.pending.lock_or_recover();
        if slot
            .as_ref()
            .is_some_and(|pending| Instant::now() < pending.end)
        {
            return false;
        }
        let Some(pending) = slot.take() else {
            return true;
        };
        drop(slot);
        self.settle(pending, None, true);
        true
    }

    /// The worker returned at `returned`. The verdict depends on that instant,
    /// not on when this thread next runs.
    fn finish(&self, result: Option<bool>, returned: Instant) {
        let Some(pending) = self.pending.lock_or_recover().take() else {
            return;
        };
        let overrun = returned >= pending.end;
        self.settle(pending, result, overrun);
    }

    fn settle(&self, pending: Pending, result: Option<bool>, overrun: bool) {
        if result.is_none() || overrun {
            self.observer.filter_failed(
                self.name.clone(),
                self.peer,
                if overrun { "budget" } else { "trap" },
            );
        }
        (pending.complete)(!overrun && result == Some(true));
    }
}

struct Work {
    decision: Decision,
    watch: mpsc::SyncSender<Arc<Decision>>,
    run: Predicate,
    active: Arc<AtomicUsize>,
}

unsafe extern "C" fn evaluate(context: *mut std::ffi::c_void) {
    // SAFETY: successful pool submission transfers this box to one worker.
    let Work {
        mut decision,
        watch,
        run,
        active,
    } = *unsafe { Box::from_raw(context.cast::<Work>()) };
    // Queue and thread startup are excluded; the wait for the filter lock is
    // bounded separately from the call itself.
    if let Some(pending) = decision
        .pending
        .get_mut()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
    {
        pending.end = Instant::now() + decision.budget * WAIT_BUDGETS;
    }
    let decision = Arc::new(decision);
    let (result, returned) = if watch.try_send(Arc::clone(&decision)).is_ok() {
        let begin = || {
            if !decision.begin() {
                return false;
            }
            // The call's deadline is earlier than the wait bound, so the
            // watchdog must see it. If the channel is full, the wait bound
            // still settles the lookup.
            let _ = watch.try_send(Arc::clone(&decision));
            true
        };
        let result = run(&begin);
        let returned = Instant::now();
        DEADLINE.set(None);
        (result, returned)
    } else {
        (Some(false), Instant::now())
    };
    active.fetch_sub(1, Ordering::Release);
    decision.finish(result, returned);
}

fn watch(receiver: &mpsc::Receiver<Arc<Decision>>) {
    let mut waiting = Vec::<Arc<Decision>>::new();
    loop {
        waiting.retain(|decision| decision.end().is_some());
        let next = waiting
            .iter()
            .enumerate()
            .filter_map(|(index, decision)| Some((index, decision.end()?)))
            .min_by_key(|(_, end)| *end);
        let incoming = if let Some((index, end)) = next {
            match receiver.recv_timeout(end.saturating_duration_since(Instant::now())) {
                Ok(decision) => decision,
                Err(mpsc::RecvTimeoutError::Timeout) => {
                    if waiting[index].expire() {
                        waiting.swap_remove(index);
                    }
                    continue;
                }
                Err(mpsc::RecvTimeoutError::Disconnected) => return,
            }
        } else if let Ok(decision) = receiver.recv() {
            decision
        } else {
            return;
        };
        if !waiting.iter().any(|held| Arc::ptr_eq(held, &incoming)) {
            waiting.push(incoming);
        }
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
                (count < WORKERS as usize).then_some(count + 1)
            })
            .is_err()
        {
            return complete(false);
        }
        let watch = self.watch.get_or_init(|| {
            // Each evaluation registers once and again when its call begins.
            let (tx, rx) = mpsc::sync_channel(2 * WORKERS as usize);
            // If spawning fails, the disconnected channel denies admission.
            let _ = std::thread::Builder::new()
                .name("hew-filter-watch".into())
                .spawn(move || watch(&rx));
            tx
        });
        let job = Box::into_raw(Box::new(Work {
            decision: Decision {
                pending: Mutex::new(Some(Pending {
                    complete,
                    end: Instant::now(),
                })),
                budget: self.budget,
                observer,
                peer,
                name,
            },
            watch: watch.clone(),
            run,
            active: Arc::clone(&self.active),
        }));
        // SAFETY: the runtime pool owns and drains this job on success.
        if unsafe { crate::blocking_pool::submit_on_worker(pool, evaluate, job.cast()) }.is_err() {
            // SAFETY: a refused submission leaves ownership with this call.
            let work = unsafe { Box::from_raw(job) };
            self.active.fetch_sub(1, Ordering::Release);
            if let Some(pending) = work
                .decision
                .pending
                .into_inner()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
            {
                (pending.complete)(false);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    const BUDGET: Duration = Duration::from_millis(40);

    fn admit(run: Predicate) -> (bool, Vec<&'static str>) {
        let _runtime = crate::runtime_test_guard();
        let pool = Pool {
            budget: BUDGET,
            active: Arc::default(),
            watch: OnceLock::new(),
        };
        let observer = Arc::new(NodeObservation::default());
        let (sender, verdict) = mpsc::channel();
        pool.submit(
            Arc::clone(&observer),
            NodeId::from_bytes([7; 16]),
            "filtered".into(),
            run,
            Box::new(move |admitted| sender.send(admitted).unwrap()),
        );
        let admitted = verdict.recv_timeout(Duration::from_secs(10)).unwrap();
        (admitted, observer.filter_reasons_for_test())
    }

    /// A worker descheduled before the call, as on a loaded host, is not
    /// charged for the delay. Counterfactual: the budget started at dispatch,
    /// the watchdog denied the lookup and recorded a `"budget"` event.
    #[test]
    fn delay_before_the_filter_call_is_not_charged() {
        let (admitted, events) = admit(Box::new(|begin| {
            std::thread::sleep(BUDGET * 2);
            begin().then_some(true)
        }));
        assert!(admitted);
        assert!(events.is_empty(), "{events:?}");
    }

    #[test]
    fn a_filter_call_past_its_budget_is_denied_as_budget() {
        let (admitted, events) = admit(Box::new(|begin| {
            assert!(begin());
            std::thread::sleep(BUDGET * 2);
            Some(true)
        }));
        assert!(!admitted);
        assert_eq!(events, ["budget"]);
    }

    #[test]
    fn a_prompt_trap_is_denied_as_trap() {
        let (admitted, events) = admit(Box::new(|begin| {
            assert!(begin());
            None
        }));
        assert!(!admitted);
        assert_eq!(events, ["trap"]);
    }

    /// A lookup queued behind an evaluation that never returns is still
    /// settled, once the wait bound passes.
    #[test]
    fn the_wait_before_the_call_stays_bounded() {
        let started = Instant::now();
        let (admitted, events) = admit(Box::new(|begin| {
            std::thread::sleep(BUDGET * (WAIT_BUDGETS + 1));
            begin().then_some(true)
        }));
        assert!(!admitted);
        assert_eq!(events, ["budget"]);
        assert!(started.elapsed() >= BUDGET * WAIT_BUDGETS);
    }
}
