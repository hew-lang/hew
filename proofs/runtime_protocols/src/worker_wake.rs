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
    /// `wake_one_worker`, called after a publication of `item`.
    fn wake_one(&self, item: &Item) {
        while wake::claim_wake(&self.spinning, &self.parked) {
            let mut state = self.parker.lock().unwrap();
            if state.parked {
                state.parked = false;
                state.woken = true;
                self.changed.notify_all();
                return;
            }
            drop(state);
            let asleep = || self.parker.lock().unwrap().parked;
            if !wake::abandon_wake(&self.spinning, || item.visible(), asleep) {
                return;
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
        if woken {
            wake::leave_spinning(&self.spinning);
        }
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
            shared.wake_one(&item);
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
    assert!(
        wake::enter_spinning(&shared.spinning, 1),
        "worker wake: the spinner joins the spinning set"
    );
    let item = Arc::new(Item::new(false));
    let publisher = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            item.push();
            shared.wake_one(&item);
            shared.publisher_done();
        })
    };
    let spinner = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            // The spinner saw its own work, which it now takes; before it
            // runs it, it passes on a wake for any work left behind.
            wake::leave_spinning(&shared.spinning);
            if item.visible() {
                shared.wake_one(&item);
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

/// A publisher claims a wake on the count of a worker that is already up, and
/// finds none asleep. Another publisher skips its wake for that claim while a
/// third worker parks.
fn abandoned_race() {
    let shared = Arc::new(Shared::default());
    let item = Arc::new(Item::new(false));
    let claimant = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            wake::enter_parked(&shared.parked);
            shared.wake_one(&item);
            wake::leave_parked(&shared.parked);
            shared.publisher_done();
        })
    };
    let publisher = {
        let (shared, item) = (shared.clone(), item.clone());
        loom::thread::spawn(move || {
            item.push();
            shared.wake_one(&item);
            shared.publisher_done();
        })
    };
    let found = shared.park(&item, 2);
    claimant.join().unwrap();
    publisher.join().unwrap();
    assert!(
        found,
        "worker wake: work whose wake was left to an abandoned claim stayed queued"
    );
}

/// Two sleeping workers, and the threads that are still awake.
struct Pool {
    asleep: [bool; 2],
    awake: usize,
}

struct Burst {
    spinning: AtomicU64,
    parked: AtomicU64,
    pool: Mutex<Pool>,
    changed: Condvar,
    queued: [Item; 2],
    taken: [AtomicBool; 2],
}

impl Burst {
    fn remains(&self) -> bool {
        (0..2).any(|i| self.queued[i].visible() && !self.taken[i].load(Ordering::Acquire))
    }

    fn wake_one(&self) {
        while wake::claim_wake(&self.spinning, &self.parked) {
            let mut pool = self.pool.lock().unwrap();
            if let Some(id) = pool.asleep.iter().position(|asleep| *asleep) {
                pool.asleep[id] = false;
                pool.awake += 1;
                self.changed.notify_all();
                return;
            }
            drop(pool);
            let asleep = || self.pool.lock().unwrap().asleep.contains(&true);
            if !wake::abandon_wake(&self.spinning, || self.remains(), asleep) {
                return;
            }
        }
    }

    fn done(&self) {
        self.pool.lock().unwrap().awake -= 1;
        self.changed.notify_all();
    }

    /// A parked worker: once woken it takes one item, passes on a wake for
    /// what is left, and runs the item.
    fn worker(&self, id: usize) {
        let mut pool = self.pool.lock().unwrap();
        // Test coordination: nobody awake can wake this worker any more.
        while pool.asleep[id] && pool.awake != 0 {
            pool = self.changed.wait(pool).unwrap();
        }
        let woken = !pool.asleep[id];
        drop(pool);
        if !woken {
            return;
        }
        wake::leave_parked(&self.parked);
        for (queued, taken) in self.queued.iter().zip(&self.taken) {
            if queued.visible() && !taken.swap(true, Ordering::AcqRel) {
                break;
            }
        }
        wake::leave_spinning(&self.spinning);
        if self.remains() {
            self.wake_one();
        }
        self.done();
    }
}

/// Two publishers each queue an item for two sleeping workers. Either may skip
/// its wake for the worker the other one woke, which must pass it on.
fn burst_race() {
    let burst = Arc::new(Burst {
        spinning: AtomicU64::new(0),
        parked: AtomicU64::new(2),
        pool: Mutex::new(Pool {
            asleep: [true; 2],
            awake: 2,
        }),
        changed: Condvar::new(),
        queued: [Item::new(false), Item::new(false)],
        taken: [AtomicBool::new(false), AtomicBool::new(false)],
    });
    let publisher = {
        let burst = burst.clone();
        loom::thread::spawn(move || {
            burst.queued[1].push();
            burst.wake_one();
            burst.done();
        })
    };
    let workers = [0, 1].map(|id| {
        let burst = burst.clone();
        loom::thread::spawn(move || burst.worker(id))
    });
    burst.queued[0].push();
    burst.wake_one();
    burst.done();
    publisher.join().unwrap();
    for worker in workers {
        worker.join().unwrap();
    }
    assert!(
        burst
            .taken
            .iter()
            .all(|taken| taken.load(Ordering::Acquire)),
        "worker wake: an item of a burst stayed queued while a worker slept"
    );
    assert_eq!(
        burst.spinning.load(Ordering::SeqCst),
        0,
        "worker wake: a woken worker stayed in the spinning set"
    );
}

pub fn verify(selection: Option<&str>) {
    // Two workers and a publisher need a preemption bound; every lost wake
    // here needs at most one preemption.
    let checks: [(_, Option<usize>, fn()); 7] = [
        ("park", None, || park_race(Before::Nothing)),
        ("spin", None, || park_race(Before::Spun)),
        ("refused_spin", None, || park_race(Before::RefusedSpin)),
        ("another_left", None, || park_race(Before::AnotherLeft)),
        ("pass_on", Some(4), pass_on_race),
        ("abandoned", Some(4), abandoned_race),
        ("burst", Some(2), burst_race),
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
