//! Runs the production worker wake handshake (`scheduler_wake.rs`). This host
//! supplies only the queues and the parker. It publishes work with a release
//! store and probes it with an acquire load, the weakest pair the scheduler
//! uses, so the handshake's own fences must exclude every lost wake. No
//! elapsed-time or latency assertions.
use crate::models::{model, run};
use crate::scheduler_wake as wake;
use loom::sync::atomic::{fence, AtomicBool, AtomicU64, Ordering};
use loom::sync::{Arc, Condvar, Mutex};

/// One queued item, published as `crossbeam_deque::Worker::push` publishes:
/// a release fence, then a relaxed store.
struct Item(AtomicBool);

impl Item {
    fn new(queued: bool) -> Self {
        Self(AtomicBool::new(queued))
    }
    fn push(&self) {
        fence(Ordering::Release);
        self.0.store(true, Ordering::Relaxed);
    }
    fn visible(&self) -> bool {
        self.0.load(Ordering::Acquire)
    }
}

#[derive(Default)]
struct ParkerState {
    parked: bool,
    woken: bool,
    publishers_done: usize,
}

#[derive(Default)]
struct Shared {
    spinning: AtomicU64,
    parked: AtomicU64,
    parker: Mutex<ParkerState>,
    changed: Condvar,
}

impl Shared {
    /// `wake_one_worker`, called after a publication.
    fn wake_one(&self) {
        if wake::needs_wake(&self.spinning, &self.parked) {
            let mut state = self.parker.lock().unwrap();
            if state.parked {
                state.parked = false;
                state.woken = true;
                self.changed.notify_all();
            }
        }
    }

    fn publisher_done(&self) {
        self.parker.lock().unwrap().publishers_done += 1;
        self.changed.notify_all();
    }

    /// `park_worker`: count the park under the parker lock, probe once more,
    /// then wait. Whether the worker saw `item` or was woken for it.
    fn park(&self, item: &Item, publishers: usize) -> bool {
        let mut state = self.parker.lock().unwrap();
        state.parked = true;
        wake::enter_parked(&self.parked);
        if item.visible() {
            state.parked = false;
            drop(state);
            wake::leave_parked(&self.parked);
            return true;
        }
        // Test coordination, not a wake Hew has: it lets a broken protocol
        // finish so the caller reports the lost wake.
        while state.parked && state.publishers_done < publishers {
            state = self.changed.wait(state).unwrap();
        }
        let woken = state.woken;
        state.parked = false;
        drop(state);
        wake::leave_parked(&self.parked);
        woken
    }

    /// One spin round as `spin_for_work`, then the search after it. Whether
    /// the spinner saw `item`; `None` if it could not join the spinning set.
    fn spin(&self, item: &Item) -> Option<bool> {
        if !wake::enter_spinning(&self.spinning, 1) {
            return None;
        }
        let spun = item.visible();
        wake::leave_spinning(&self.spinning);
        Some(spun || item.visible())
    }
}

/// What a worker did before it parks.
#[derive(Clone, Copy, PartialEq)]
enum Before {
    Nothing,
    /// It spun.
    Spun,
    /// Another worker already spun, so the spinning set refused it.
    RefusedSpin,
    /// Another worker parks and finds work in its final probe.
    AnotherLeft,
}

/// One worker runs out of work while one item is published.
fn park_race(before: Before) {
    let shared = Arc::new(Shared::default());
    if before == Before::RefusedSpin {
        assert!(wake::enter_spinning(&shared.spinning, 1));
        assert!(
            !wake::enter_spinning(&shared.spinning, 1),
            "worker wake: the spinning set ignored its limit"
        );
        wake::leave_spinning(&shared.spinning);
    }
    let item = Arc::new(Item::new(false));
    let publisher = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            if before == Before::AnotherLeft {
                wake::enter_parked(&shared.parked);
                wake::leave_parked(&shared.parked);
            }
            item.push();
            shared.wake_one();
            shared.publisher_done();
        })
    };
    let spun = before == Before::Spun && shared.spin(&item) == Some(true);
    let found = spun || shared.park(&item, 1);
    publisher.join().unwrap();
    assert!(
        found,
        "worker wake: a parked worker missed work published while it parked"
    );
}

/// A spinner leaves the set with work it then runs, while another item is
/// published and a second worker parks. The publisher may skip its wake for
/// the spinner, so the spinner must pass the wake on (`leaving_idle` in
/// `worker_loop`) rather than leave the item behind its own turn.
fn pass_on_race() {
    let shared = Arc::new(Shared::default());
    let item = Arc::new(Item::new(false));
    let publisher = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            item.push();
            shared.wake_one();
            shared.publisher_done();
        })
    };
    let spinner = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            // The spinner saw its own work, which it now takes; before it
            // runs it, it passes on a wake for any work left behind.
            assert!(
                wake::enter_spinning(&shared.spinning, 1),
                "worker wake: the spinner joins the spinning set"
            );
            wake::leave_spinning(&shared.spinning);
            if item.visible() {
                shared.wake_one();
            }
            shared.publisher_done();
        })
    };
    let found = shared.park(&item, 2);
    publisher.join().unwrap();
    spinner.join().unwrap();
    assert!(
        found,
        "worker wake: work published while a spinner left the set waited behind its turn"
    );
}

pub fn verify(selection: Option<&str>) {
    // Two workers and a publisher need a preemption bound; every lost wake
    // here needs at most one preemption.
    let checks: [(_, Option<usize>, fn()); 5] = [
        ("park", None, || park_race(Before::Nothing)),
        ("spin", None, || park_race(Before::Spun)),
        ("refused_spin", None, || park_race(Before::RefusedSpin)),
        ("another_left", None, || park_race(Before::AnotherLeft)),
        ("pass_on", Some(4), pass_on_race),
    ];
    let models = checks.map(|(name, bound, check)| {
        model(name, move || {
            let mut builder = loom::model::Builder::new();
            builder.preemption_bound = bound;
            builder.check(check);
        })
    });
    run("worker wake", selection, models.into());
}
