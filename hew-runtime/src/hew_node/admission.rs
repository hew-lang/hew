//! Bounded publication admission. The reader never invokes a Hew predicate.
//! Workers use the runtime pool so shutdown drains their captured Hew values.
//!
//! The budget charges a predicate only for the CPU time its own thread spends
//! in the call, so a descheduled thread is never mistaken for a runaway
//! predicate. The worker reads that clock and decides every call that returns.
//! A watchdog settles the lookups that are still undecided after a much longer
//! wall-clock limit: a blocked predicate, or a wait behind one.

use super::observation::NodeObservation;
use crate::node_identity::NodeId;
use crate::util::{CondvarExt, MutexExt};
use std::cell::Cell;
use std::collections::{HashSet, VecDeque};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Condvar, Mutex};
use std::time::{Duration, Instant};

const WORKERS: usize = 4;

/// Lookups waiting for a worker. More than this are denied, so peers cannot
/// queue unbounded work behind a slow predicate.
const QUEUE_LIMIT: usize = 256;

/// How long a lookup may stay undecided beyond its predicate's CPU budget. A
/// loaded host can starve a runnable thread for seconds, so this is far longer
/// than any scheduling delay a working predicate should meet. It covers the
/// whole lookup: the queue, the wait for another evaluation of the same
/// predicate, and the call.
const UNDECIDED_LIMIT: Duration = Duration::from_secs(30);

/// Windows charges a thread's CPU time in whole scheduler ticks of 15.625 ms,
/// so a short call can be charged for a tick it barely used.
const CPU_CLOCK_TICK: Duration = Duration::from_millis(if cfg!(windows) { 16 } else { 0 });

/// CPU time the calling thread has consumed.
#[cfg(unix)]
fn thread_cpu_time() -> Duration {
    let mut time = libc::timespec {
        tv_sec: 0,
        tv_nsec: 0,
    };
    // SAFETY: `time` is writable. Every supported Unix has this clock.
    unsafe { libc::clock_gettime(libc::CLOCK_THREAD_CPUTIME_ID, &raw mut time) };
    Duration::new(
        u64::try_from(time.tv_sec).unwrap_or(0),
        u32::try_from(time.tv_nsec).unwrap_or(0),
    )
}

/// CPU time the calling thread has consumed.
#[cfg(windows)]
fn thread_cpu_time() -> Duration {
    use windows_sys::Win32::Foundation::FILETIME;
    use windows_sys::Win32::System::Threading::{GetCurrentThread, GetThreadTimes};

    let mut times = [FILETIME {
        dwLowDateTime: 0,
        dwHighDateTime: 0,
    }; 4];
    let [created, exited, kernel, user] = &mut times;
    // SAFETY: the pseudo handle is always valid and all four times are writable.
    unsafe { GetThreadTimes(GetCurrentThread(), created, exited, kernel, user) };
    let ticks =
        |time: &FILETIME| u64::from(time.dwHighDateTime) << 32 | u64::from(time.dwLowDateTime);
    // FILETIME counts units of 100 ns.
    Duration::from_nanos((ticks(kernel) + ticks(user)) * 100)
}

thread_local! {
    /// The thread CPU time at which the running predicate exhausts its budget.
    static CPU_END: Cell<Option<Duration>> = const { Cell::new(None) };
}

/// Whether the calling thread is running a predicate.
pub(crate) fn evaluating() -> bool {
    CPU_END.get().is_some()
}

/// Whether the predicate on this thread has used its budget. Generated loops
/// ask at their polls, which already have a normal fault cleanup edge.
pub(crate) fn expired() -> bool {
    CPU_END.get().is_some_and(|end| thread_cpu_time() >= end)
}

type Complete = Box<dyn FnOnce(bool) + Send>;
/// The predicate receives `begin`, which it calls immediately before invoking
/// the filter. `begin` starts the budget and reports whether the lookup is
/// still pending.
type Predicate = Box<dyn FnOnce(&dyn Fn() -> bool) -> Option<bool> + Send>;

/// One admission. The worker, the watchdog and the loss of the requesting
/// connection race to take `complete`; the first decides the verdict.
struct Decision {
    complete: Mutex<Option<Complete>>,
    arrived: Instant,
    /// Set when the requesting connection is removed.
    removed: Arc<AtomicBool>,
    observer: Arc<NodeObservation>,
    peer: NodeId,
    name: String,
}

impl Decision {
    fn is_pending(&self) -> bool {
        self.complete.lock_or_recover().is_some()
    }

    fn settle(&self, admitted: bool, failure: Option<&'static str>) {
        let Some(complete) = self.complete.lock_or_recover().take() else {
            return;
        };
        if let Some(reason) = failure {
            self.observer
                .filter_failed(self.name.clone(), self.peer, reason);
        }
        complete(admitted);
    }
}

struct Work {
    decision: Arc<Decision>,
    run: Predicate,
}

#[derive(Default)]
struct State {
    queue: VecDeque<Work>,
    /// Publications whose denial by a full queue is already recorded. It clears
    /// once the queue empties: a flood holds the queue at its limit, where every
    /// lookup a worker takes lets one more in and denies the next.
    refused: HashSet<String>,
    workers: usize,
    /// Undecided lookups in arrival order. Workers remove their own.
    watched: VecDeque<Arc<Decision>>,
    watching: bool,
    closed: bool,
    /// Wall-clock time a lookup may stay undecided.
    limit: Duration,
}

struct Shared {
    budget: Duration,
    state: Mutex<State>,
    changed: Condvar,
}

impl Shared {
    /// Take queued work, or retire the calling worker.
    fn next(&self) -> Option<Work> {
        let mut state = self.state.lock_or_recover();
        let work = state.queue.pop_front();
        if work.is_none() {
            state.workers -= 1;
        }
        if state.queue.is_empty() {
            state.refused.clear();
        }
        work
    }

    fn evaluate(&self, Work { decision, run }: Work) {
        if decision.is_pending() {
            let begin = || {
                let pending = decision.is_pending();
                if pending {
                    CPU_END.set(Some(thread_cpu_time() + self.budget + CPU_CLOCK_TICK));
                }
                pending
            };
            let result = run(&begin);
            let overrun = expired();
            CPU_END.set(None);
            let failure = if overrun {
                Some("budget")
            } else if result.is_none() {
                Some("trap")
            } else {
                None
            };
            decision.settle(!overrun && result == Some(true), failure);
        }
        self.forget(&decision);
    }

    fn forget(&self, decision: &Arc<Decision>) {
        self.state
            .lock_or_recover()
            .watched
            .retain(|held| !Arc::ptr_eq(held, decision));
    }

    fn watch(&self) {
        let mut state = self.state.lock_or_recover();
        loop {
            let Some(next) = state.watched.front() else {
                if state.closed {
                    return;
                }
                state = self.changed.wait_or_recover(state);
                continue;
            };
            let left = state.limit.saturating_sub(next.arrived.elapsed());
            if left.is_zero() {
                let expired = state.watched.pop_front();
                drop(state);
                if let Some(decision) = expired {
                    decision.settle(false, Some("budget"));
                }
                state = self.state.lock_or_recover();
            } else {
                state = self.changed.wait_timeout_or_recover(state, left).0;
            }
        }
    }
}

unsafe extern "C" fn work(context: *mut std::ffi::c_void) {
    // SAFETY: successful pool submission transfers this reference to one worker.
    let shared = unsafe { Arc::from_raw(context.cast::<Shared>()) };
    while let Some(work) = shared.next() {
        shared.evaluate(work);
    }
}

pub(super) struct Pool(Arc<Shared>);

impl Default for Pool {
    fn default() -> Self {
        let budget = Duration::from_millis(u64::from(
            super::node_env_u32("HEW_NODE_FILTER_BUDGET_MS").unwrap_or(50),
        ));
        Self::new(budget, budget + UNDECIDED_LIMIT)
    }
}

impl Drop for Pool {
    fn drop(&mut self) {
        self.0.state.lock_or_recover().closed = true;
        self.0.changed.notify_all();
    }
}

impl Pool {
    /// `budget` is CPU time in the predicate; `limit` is wall-clock time for
    /// the whole lookup.
    pub(super) fn new(budget: Duration, limit: Duration) -> Self {
        Self(Arc::new(Shared {
            budget,
            state: Mutex::new(State {
                limit,
                ..State::default()
            }),
            changed: Condvar::new(),
        }))
    }

    /// Deny the lookups of removed connections. Each holds a claim that the
    /// removal waits for, and a blocked predicate must not delay it. Callers
    /// set the connection's `removed` flag first.
    pub(super) fn withdraw(&self) {
        let removed: Vec<_> = self
            .0
            .state
            .lock_or_recover()
            .watched
            .iter()
            .filter(|decision| decision.removed.load(Ordering::Acquire))
            .cloned()
            .collect();
        for decision in removed {
            decision.settle(false, None);
        }
    }

    pub(super) fn submit(
        &self,
        observer: Arc<NodeObservation>,
        peer: NodeId,
        name: String,
        removed: Arc<AtomicBool>,
        run: Predicate,
        complete: Complete,
    ) {
        let Some(pool) = crate::blocking_pool::shared_blocking_pool_opt() else {
            return complete(false);
        };
        let shared = &self.0;
        let mut state = shared.state.lock_or_recover();
        if !state.watching {
            let watcher = Arc::clone(shared);
            state.watching = std::thread::Builder::new()
                .name("hew-filter-watch".into())
                .spawn(move || watcher.watch())
                .is_ok();
        }
        // Without a watchdog a blocked predicate would hold its lookup forever.
        // Neither denial reveals whether this requester would pass.
        if !state.watching {
            drop(state);
            return complete(false);
        }
        if state.queue.len() >= QUEUE_LIMIT {
            let first = !state.refused.contains(&name);
            if first {
                state.refused.insert(name.clone());
            }
            drop(state);
            if first {
                observer.filter_failed(name, peer, "queue_full");
            }
            return complete(false);
        }
        let decision = Arc::new(Decision {
            complete: Mutex::new(Some(complete)),
            arrived: Instant::now(),
            removed,
            observer,
            peer,
            name,
        });
        if state.watched.is_empty() {
            shared.changed.notify_all();
        }
        state.watched.push_back(Arc::clone(&decision));
        state.queue.push_back(Work {
            decision: Arc::clone(&decision),
            run,
        });
        let grow = state.workers < WORKERS;
        state.workers += usize::from(grow);
        drop(state);
        // A removal that ran before this lookup was watched could not see it.
        if decision.removed.load(Ordering::Acquire) {
            decision.settle(false, None);
        }
        if !grow {
            return;
        }
        let job = Arc::into_raw(Arc::clone(shared));
        // SAFETY: the runtime pool owns and drains this job on success.
        if unsafe { crate::blocking_pool::submit_on_worker(pool, work, job.cast_mut().cast()) }
            .is_err()
        {
            // SAFETY: a refused submission leaves the reference with this call.
            drop(unsafe { Arc::from_raw(job) });
            // No worker can start, so deny what this one would have run.
            while let Some(work) = shared.next() {
                work.decision.settle(false, None);
                shared.forget(&work.decision);
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::mpsc;

    const BUDGET: Duration = Duration::from_millis(40);
    /// Longer than any delay a loaded host adds. `pass_limit` ends it.
    const LIMIT: Duration = Duration::from_mins(10);

    struct Fixture {
        pool: Pool,
        observer: Arc<NodeObservation>,
        _runtime: crate::RuntimeTestGuard,
    }

    impl Fixture {
        fn new() -> Self {
            Self {
                _runtime: crate::runtime_test_guard(),
                pool: Pool::new(BUDGET, LIMIT),
                observer: Arc::new(NodeObservation::default()),
            }
        }

        fn submit(
            &self,
            removed: &Arc<AtomicBool>,
            run: impl FnOnce(&dyn Fn() -> bool) -> Option<bool> + Send + 'static,
        ) -> mpsc::Receiver<bool> {
            self.submit_to("filtered", removed, run)
        }

        fn submit_to(
            &self,
            name: &str,
            removed: &Arc<AtomicBool>,
            run: impl FnOnce(&dyn Fn() -> bool) -> Option<bool> + Send + 'static,
        ) -> mpsc::Receiver<bool> {
            let (sender, verdict) = mpsc::channel();
            self.pool.submit(
                Arc::clone(&self.observer),
                NodeId::from_bytes([7; 16]),
                name.into(),
                Arc::clone(removed),
                Box::new(run),
                Box::new(move |admitted| {
                    let _ = sender.send(admitted);
                }),
            );
            verdict
        }

        fn admit(
            &self,
            run: impl FnOnce(&dyn Fn() -> bool) -> Option<bool> + Send + 'static,
        ) -> bool {
            self.submit(&Arc::default(), run).recv().unwrap()
        }

        fn pass_limit(&self) {
            self.pool.0.state.lock_or_recover().limit = Duration::ZERO;
            self.pool.0.changed.notify_all();
        }

        fn events(&self) -> Vec<&'static str> {
            self.observer.filter_reasons_for_test()
        }
    }

    fn burn(time: Duration) {
        let end = thread_cpu_time() + time;
        while thread_cpu_time() < end {
            std::hint::spin_loop();
        }
    }

    #[test]
    fn delay_before_the_filter_call_is_not_charged() {
        let fixture = Fixture::new();
        assert!(fixture.admit(|begin| {
            burn(BUDGET * 2);
            std::thread::sleep(BUDGET * 2);
            begin().then_some(true)
        }));
        assert_eq!(fixture.events(), [""; 0]);
    }

    /// A call descheduled for longer than its budget, as on a loaded host, is
    /// charged only for the CPU time it used.
    #[test]
    fn a_slow_call_that_uses_little_cpu_is_admitted() {
        let fixture = Fixture::new();
        assert!(fixture.admit(|begin| {
            assert!(begin());
            std::thread::sleep(BUDGET * 3);
            Some(true)
        }));
        assert_eq!(fixture.events(), [""; 0]);
    }

    #[test]
    fn a_call_that_spins_past_its_cpu_budget_is_denied_as_budget() {
        let fixture = Fixture::new();
        // A generated loop observes `expired` and faults.
        assert!(!fixture.admit(|begin| {
            assert!(begin());
            while !expired() {
                std::hint::spin_loop();
            }
            None
        }));
        // Foreign code observes nothing. The verdict still charges it.
        assert!(!fixture.admit(|begin| {
            assert!(begin());
            burn(BUDGET + CPU_CLOCK_TICK * 2);
            Some(true)
        }));
        assert_eq!(fixture.events(), ["budget", "budget"]);
    }

    #[test]
    fn a_prompt_trap_is_denied_as_trap() {
        let fixture = Fixture::new();
        assert!(!fixture.admit(|begin| {
            assert!(begin());
            None
        }));
        assert_eq!(fixture.events(), ["trap"]);
    }

    /// A blocked call, and a lookup waiting behind it, are denied at the
    /// wall-clock limit. The waiter never reaches its predicate.
    #[test]
    fn a_blocked_call_and_its_waiter_are_denied_at_the_limit() {
        let fixture = Fixture::new();
        let filter = Arc::new(Mutex::new(()));
        let (release, blocked) = mpsc::channel::<()>();
        let (entered, running) = mpsc::channel();
        let held = Arc::clone(&filter);
        let first = fixture.submit(&Arc::default(), move |begin| {
            let _held = held.lock_or_recover();
            assert!(begin());
            entered.send(()).unwrap();
            let _ = blocked.recv();
            Some(true)
        });
        running.recv().unwrap();
        let (reached, began) = mpsc::channel();
        let second = fixture.submit(&Arc::default(), move |begin| {
            let _held = filter.lock_or_recover();
            reached.send(begin()).unwrap();
            Some(true)
        });
        fixture.pass_limit();
        assert!(!first.recv().unwrap());
        assert!(!second.recv().unwrap());
        assert_eq!(fixture.events(), ["budget", "budget"]);
        drop(release);
        // A waiter still queued at its expiry is dropped without running.
        assert_ne!(began.recv(), Ok(true));
    }

    /// The watchdog thread is descheduled too. Counterfactual: every call was
    /// registered on a channel that only the watchdog drained, and the fifth
    /// lookup in a row was denied with no event.
    #[test]
    fn a_starved_watchdog_denies_no_one() {
        let fixture = Fixture::new();
        fixture.pool.0.state.lock_or_recover().watching = true;
        for _ in 0..WORKERS * 4 {
            assert!(fixture.admit(|begin| begin().then_some(true)));
        }
        assert_eq!(fixture.events(), [""; 0]);
    }

    /// More simultaneous lookups than workers wait for a worker.
    #[test]
    fn lookups_beyond_the_workers_wait_their_turn() {
        let fixture = Fixture::new();
        let gate = Arc::new(Mutex::new(()));
        let held = gate.lock_or_recover();
        let verdicts: Vec<_> = (0..WORKERS * 3)
            .map(|_| {
                let gate = Arc::clone(&gate);
                fixture.submit(&Arc::default(), move |begin| {
                    drop(gate.lock_or_recover());
                    begin().then_some(true)
                })
            })
            .collect();
        drop(held);
        for verdict in verdicts {
            assert!(verdict.recv().unwrap());
        }
        assert_eq!(fixture.events(), [""; 0]);
    }

    /// A flood on one publication leaves one event, however many lookups it
    /// denies, until the queue empties.
    #[test]
    fn a_full_queue_records_one_event_for_each_publication() {
        let fixture = Fixture::new();
        for round in 1..=2 {
            let (release, tokens) = mpsc::channel::<()>();
            let tokens = Arc::new(Mutex::new(tokens));
            let (entered, running) = mpsc::channel();
            let submit = |name| {
                let tokens = Arc::clone(&tokens);
                let entered = entered.clone();
                fixture.submit_to(name, &Arc::default(), move |begin| {
                    let _ = entered.send(());
                    let _ = tokens.lock_or_recover().recv();
                    begin().then_some(true)
                })
            };
            let mut admitted: Vec<_> = (0..WORKERS).map(|_| submit("filtered")).collect();
            for _ in 0..WORKERS {
                running.recv().unwrap();
            }
            admitted.extend((0..QUEUE_LIMIT).map(|_| submit("filtered")));
            for _ in 0..100 {
                assert!(!submit("filtered").recv().unwrap());
            }
            assert!(!submit("other").recv().unwrap());
            // A worker takes one lookup and another replaces it, so the queue
            // is full again without having emptied.
            release.send(()).unwrap();
            running.recv().unwrap();
            admitted.push(submit("filtered"));
            assert!(!submit("filtered").recv().unwrap());
            assert_eq!(fixture.events(), vec!["queue_full"; 2 * round]);
            drop(release);
            for verdict in admitted {
                assert!(verdict.recv().unwrap());
            }
        }
        assert_eq!(fixture.events().len(), 4);
    }

    /// Removing a connection waits for its lookups' claims, so it settles them
    /// without waiting for a blocked predicate or recording a filter failure.
    #[test]
    fn a_removed_connection_settles_its_blocked_lookup() {
        let fixture = Fixture::new();
        let (release, blocked) = mpsc::channel::<()>();
        let (entered, running) = mpsc::channel();
        let removed = Arc::default();
        let verdict = fixture.submit(&removed, move |begin| {
            assert!(begin());
            entered.send(()).unwrap();
            let _ = blocked.recv();
            Some(true)
        });
        running.recv().unwrap();
        removed.store(true, Ordering::Release);
        fixture.pool.withdraw();
        assert!(!verdict.recv().unwrap());
        // A lookup submitted after the withdrawal is settled at once.
        assert!(!fixture
            .submit(&removed, |begin| begin().then_some(true))
            .recv()
            .unwrap());
        assert_eq!(fixture.events(), [""; 0]);
        drop(release);
    }
}
