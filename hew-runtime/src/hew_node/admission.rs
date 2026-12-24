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
    /// Publications and reasons whose refusal is already recorded. It clears
    /// once the queue empties: a flood holds the queue at its limit, where every
    /// lookup a worker takes lets one more in and denies the next.
    refused: HashSet<(String, &'static str)>,
    workers: usize,
    /// Undecided lookups in arrival order, waiting or running. Whatever decides
    /// a lookup removes it here, and from the queue.
    watched: VecDeque<Arc<Decision>>,
    watching: bool,
    closed: bool,
    /// Wall-clock time a lookup may stay undecided.
    limit: Duration,
    #[cfg(test)]
    fail_watchdog: bool,
}

/// Lookups that will not run, or whose verdict no longer matters. Their
/// completions and closures may take other locks, so settle and drop them
/// after releasing the state.
struct Taken {
    decisions: VecDeque<Arc<Decision>>,
    _work: VecDeque<Work>,
}

impl Taken {
    fn deny(self, failure: Option<&'static str>) {
        for decision in &self.decisions {
            decision.settle(false, failure);
        }
    }
}

impl State {
    /// Take the undecided lookups that match, freeing their queue slots. Every
    /// queued lookup is also watched, so `matches` runs once for each and a
    /// flag that flips meanwhile cannot take a lookup from one list only.
    fn take(&mut self, matches: impl Fn(&Decision) -> bool) -> Taken {
        let (decisions, watched): (VecDeque<_>, _) = std::mem::take(&mut self.watched)
            .into_iter()
            .partition(|decision| matches(decision));
        self.watched = watched;
        let taken: std::collections::HashSet<*const Decision> =
            decisions.iter().map(Arc::as_ptr).collect();
        let (work, queue): (VecDeque<_>, _) = std::mem::take(&mut self.queue)
            .into_iter()
            .partition(|work| taken.contains(&Arc::as_ptr(&work.decision)));
        self.queue = queue;
        if !work.is_empty() {
            self.record_drained();
        }
        Taken {
            decisions,
            _work: work,
        }
    }

    fn record_drained(&mut self) {
        if self.queue.is_empty() {
            self.refused.clear();
        }
    }

    /// The reason to record for a refusal, once for each publication.
    fn refusal(&mut self, name: &str, reason: &'static str) -> Option<&'static str> {
        self.refused.insert((name.into(), reason)).then_some(reason)
    }

    fn start_watchdog(&mut self, shared: &Arc<Shared>) -> bool {
        #[cfg(test)]
        if self.fail_watchdog {
            return false;
        }
        if !self.watching {
            let watcher = Arc::clone(shared);
            self.watching = std::thread::Builder::new()
                .name("hew-filter-watch".into())
                .spawn(move || watcher.watch())
                .is_ok();
        }
        self.watching
    }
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
        if work.is_some() {
            state.record_drained();
        } else {
            state.workers -= 1;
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

    /// A worker could not start. Any other worker drains the queue; without one
    /// every waiting lookup is denied.
    fn worker_failed(&self) {
        let mut state = self.state.lock_or_recover();
        state.workers -= 1;
        if state.workers > 0 {
            return;
        }
        // Only a worker that empties the queue ends the outage, so keep the
        // record of refusals that `take` would clear.
        let refused = std::mem::take(&mut state.refused);
        let undecided = state.take(|_| true);
        state.refused = refused;
        let denied: Vec<_> = undecided
            .decisions
            .iter()
            .map(|decision| state.refusal(&decision.name, "no_worker"))
            .collect();
        drop(state);
        for (decision, failure) in undecided.decisions.iter().zip(denied) {
            decision.settle(false, failure);
        }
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
            let now = Instant::now();
            let limit = state.limit;
            let left = limit.saturating_sub(now.duration_since(next.arrived));
            if left.is_zero() {
                let expired = state.take(|held| now.duration_since(held.arrived) >= limit);
                drop(state);
                expired.deny(Some("budget"));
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
        self.close();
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
        let removed = self
            .0
            .state
            .lock_or_recover()
            .take(|decision| decision.removed.load(Ordering::Acquire));
        removed.deny(None);
    }

    /// Deny every lookup, local ones included, and refuse later ones. A
    /// stopping node must not wait for a blocked predicate.
    pub(super) fn close(&self) {
        let mut state = self.0.state.lock_or_recover();
        state.closed = true;
        let undecided = state.take(|_| true);
        drop(state);
        self.0.changed.notify_all();
        undecided.deny(None);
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
        let shared = &self.0;
        let decision = Arc::new(Decision {
            complete: Mutex::new(Some(complete)),
            arrived: Instant::now(),
            removed,
            observer,
            peer,
            name,
        });
        let mut state = shared.state.lock_or_recover();
        // `withdraw` and `close` see every lookup queued before they lock.
        if state.closed || decision.removed.load(Ordering::Acquire) {
            drop(state);
            return decision.settle(false, None);
        }
        // Without a watchdog a blocked predicate would hold its lookup forever.
        // No refusal reveals whether this requester would pass.
        let pool = crate::blocking_pool::shared_blocking_pool_opt();
        let refused = if pool.is_none() || !state.start_watchdog(shared) {
            Some("no_worker")
        } else if state.queue.len() >= QUEUE_LIMIT {
            Some("queue_full")
        } else {
            None
        };
        let (Some(pool), None) = (pool, refused) else {
            let failure = refused.and_then(|reason| state.refusal(&decision.name, reason));
            drop(state);
            return decision.settle(false, failure);
        };
        if state.watched.is_empty() {
            shared.changed.notify_all();
        }
        state.watched.push_back(Arc::clone(&decision));
        state.queue.push_back(Work { decision, run });
        let grow = state.workers < WORKERS;
        state.workers += usize::from(grow);
        drop(state);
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
            shared.worker_failed();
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

    /// Occupy every worker, then fill the queue, on one connection. Dropping
    /// the sender unblocks the workers.
    fn fill(
        fixture: &Fixture,
        removed: &Arc<AtomicBool>,
    ) -> (mpsc::Sender<()>, Vec<mpsc::Receiver<bool>>) {
        let (release, blocked) = mpsc::channel::<()>();
        let blocked = Arc::new(Mutex::new(blocked));
        let (entered, running) = mpsc::channel();
        let submit = || {
            let blocked = Arc::clone(&blocked);
            let entered = entered.clone();
            fixture.submit(removed, move |begin| {
                let _ = entered.send(());
                let _ = blocked.lock_or_recover().recv();
                begin().then_some(true)
            })
        };
        let mut verdicts: Vec<_> = (0..WORKERS).map(|_| submit()).collect();
        for _ in 0..WORKERS {
            running.recv().unwrap();
        }
        verdicts.extend((0..QUEUE_LIMIT).map(|_| submit()));
        (release, verdicts)
    }

    /// The workers stay blocked while the queue empties and fills again.
    /// Counterfactual: settled lookups kept their slots, so the next was denied.
    fn assert_queue_is_free(fixture: &Fixture, release: mpsc::Sender<()>) {
        let prior = fixture.events();
        let waiting: Vec<_> = (0..QUEUE_LIMIT)
            .map(|_| fixture.submit(&Arc::default(), |begin| begin().then_some(true)))
            .collect();
        assert_eq!(fixture.events(), prior);
        // Emptying the queue also ended the last run of refusals.
        assert!(!fixture.admit(|_| Some(true)));
        assert_eq!(fixture.events()[prior.len().min(63)..], ["queue_full"]);
        drop(release);
        for verdict in waiting {
            assert!(verdict.recv().unwrap());
        }
    }

    #[test]
    fn withdrawn_lookups_free_the_queue() {
        let fixture = Fixture::new();
        let removed = Arc::default();
        let (release, verdicts) = fill(&fixture, &removed);
        assert!(!fixture.admit(|_| Some(true)));
        assert_eq!(fixture.events(), ["queue_full"]);
        removed.store(true, Ordering::Release);
        fixture.pool.withdraw();
        for verdict in verdicts {
            assert!(!verdict.recv().unwrap());
        }
        assert_queue_is_free(&fixture, release);
    }

    #[test]
    fn expired_lookups_free_the_queue() {
        let fixture = Fixture::new();
        let (release, verdicts) = fill(&fixture, &Arc::default());
        assert!(!fixture.admit(|_| Some(true)));
        fixture.pass_limit();
        for verdict in verdicts {
            assert!(!verdict.recv().unwrap());
        }
        fixture.pool.0.state.lock_or_recover().limit = LIMIT;
        assert_queue_is_free(&fixture, release);
    }

    /// Without a watchdog or a worker nothing can run a predicate. Each
    /// publication records that once until a worker serves the queue again.
    #[test]
    fn a_lookup_no_thread_can_serve_is_denied_as_no_worker() {
        let fixture = Fixture::new();
        let pool = crate::blocking_pool::shared_blocking_pool_opt().unwrap();
        // SAFETY: the fixture's runtime owns the pool.
        let fail = |fail| unsafe { &*pool }.fail_thread_starts_for_test(fail);
        let admit = || fixture.admit(|begin| begin().then_some(true));
        fail(true);
        assert!(!admit());
        assert!(!admit());
        assert_eq!(fixture.events(), ["no_worker"]);
        fail(false);
        assert!(admit());
        // The verdict arrives before its worker empties the queue, which is
        // what ends the outage.
        while fixture.pool.0.state.lock_or_recover().workers > 0 {
            std::thread::yield_now();
        }
        fixture.pool.0.state.lock_or_recover().fail_watchdog = true;
        assert!(!admit());
        assert!(!admit());
        assert_eq!(fixture.events(), ["no_worker", "no_worker"]);
    }

    /// Closing the pool settles running and queued lookups at once.
    #[test]
    fn a_closed_pool_denies_every_lookup() {
        let fixture = Fixture::new();
        let (release, verdicts) = fill(&fixture, &Arc::default());
        fixture.pool.close();
        for verdict in verdicts {
            assert!(!verdict.recv().unwrap());
        }
        assert!(!fixture.admit(|begin| begin().then_some(true)));
        assert_eq!(fixture.events(), [""; 0]);
        drop(release);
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
